# What one call has read, so that it reads each sitemap once (#150).
#
# A call can come to one sitemap in several ways: robots.txt names it, a usual
# address leads to it, an index lists it, or a redirect does. All of them look
# here first. The candidates of a site and all indexes below it share one
# register. An index that is read by itself has one of its own, and so has each
# of several sources (expand_index()).
#
# It keeps these apart:
#   steps   by address, the way from there to the document: `to`, the name of
#           the document, and `rest`, the addresses that follow. An address in
#           the middle of a chain of redirects has steps too, so that the
#           redirect limit counts the same for whoever comes that way.
#   docs    by its own address, what became of a document: a doc_new()
#   the count  `total_sitemaps` asked for, the `total_urls` that they gave, and
#           `stopped`, the kind of the outcome of the limit that was reached
#           first ("sitemap-budget" or "url-budget"), NULL before: no sitemap is
#           asked for after it. `urls_full` says that the one on URLs was
#           reached, and then nothing that is here already is read either
#   queue   the indexes whose children were not dealt with yet
#           (explore_indexes()), and `total_listed`, how many children all
#           indexes had together
#   waiting the answers that were fetched ahead (fetch_batch_into_cache())
#
# Addresses are compared by index_loc_key(), and kept as the names of
# environments: an index can list 50,000 sitemaps, and searching a vector for
# each of them takes the square of that (#117).
#
# A caller's own headers and login go to one site only, the home of the request.
# A chain of redirects that left it goes on without them (ADR-013 §6), and a
# site can answer the two requests in different ways. What an index lists has
# the home of that index, so where two homes led to one index, as below a file,
# it leads to different requests. With such headers a sitemap is therefore known
# by three things: its address, its home, and whether the headers went along
# (own_keys()).
register_new <- function() {
  register <- new.env(parent = emptyenv())
  for (part in c("keys", "steps", "docs", "waiting")) {
    assign(part, new.env(parent = emptyenv()), envir = register)
  }
  register$queue <- new_entries()
  register$total_listed <- 0
  register$n <- 0
  register$total_sitemaps <- 0
  register$total_urls <- 0
  register$stopped <- NULL
  register$urls_full <- FALSE
  register
}

# What became of one document. `kind` is
#   "leaf"    a sitemap whose URLs were read
#   "failed"  nothing was read. `outcome` says why, in the terms of an index
#             that lists it: list(kind, final, detail) (R/index-outcomes.R)
#   "index"   its children were read, or wait for that
#   "unused"  a text that is no sitemap as an answer from a usual address, but
#             is one for an index that lists it. `rec` is its fetch record, with
#             the body, so that nobody asks for it again
# A candidate of the site that gave nothing has the `row` that says so
# (known_candidate()). Its `number` says which place it has among those that the
# register got.
doc_new <- function(kind, ...) {
  list(kind = kind, ...)
}

# index_loc_key() of one address, worked out once.
register_key <- function(url, register) {
  name <- env_name(url)
  key <- register$keys[[name]]
  if (is.null(key)) {
    key <- index_loc_key(url)
    assign(name, key, envir = register$keys)
  }
  key
}

# Whether the caller gave headers or a login that only its own site gets.
policy_has_own <- function(policy) {
  everywhere <- c("user-agent", ascii_lower(policy$carry))
  !is.null(policy$auth) ||
    !all(ascii_lower(names(policy$headers)) %in% everywhere)
}

# `keys` as the register has them, for requests with the home `site`
# (site_text()). `own` says which ones took along what only that site gets.
own_keys <- function(keys, site, own) {
  marked <- paste0(site, ifelse(own, " + ", " - "), keys)
  ifelse(is.na(keys), NA_character_, marked)
}

# The keys of the addresses `urls` that an index lists, whose own are `keys`.
# Each is its own home where `policy` has none (child_home()).
listed_keys <- function(keys, urls, policy) {
  if (length(urls) == 0L || !policy_has_own(policy)) {
    return(keys)
  }
  site <- site_text(urls)
  if (is.null(policy$origin_url)) {
    return(own_keys(keys, site, TRUE))
  }
  home <- site_text(policy$origin_url)
  own_keys(keys, home, site %in% home)
}

# The keys of the addresses `way`, each of which led to the next one, under
# `policy`. An address can be there twice: a chain can come back without what it
# lost on the way, and that is another request.
way_keys <- function(register, way, policy) {
  keys <- vapply(way, register_key, "", register, USE.NAMES = FALSE)
  if (!policy_has_own(policy)) {
    return(keys)
  }
  home <- if (is.null(policy$origin_url)) way[[1L]] else policy$origin_url
  own_keys(keys, site_text(home), way_carries(way, home))
}

# Which addresses of the redirect chain `way` got what only the site of `home`
# gets, by the rules of the two that decide it. The first one does if it is on
# that site (fetch_request_plan()). Each later one does if the one before it did
# and is on the same site for ssrfr, which takes a host name with a dot at its
# end for the same name.
way_carries <- function(way, home) {
  site <- site_text(way)
  bare <- sub("[.](:[0-9]+)?$", "\\1", site)
  kept <- c(site[[1L]] == site_text(home), bare[-1L] == bare[-length(bare)])
  cumsum(!kept) == 0L
}

# The steps of the address with the key `key`, NULL for one that is not known.
register_step <- function(register, key) {
  if (!is.na(key)) register$steps[[env_name(key)]]
}

# Which of `keys` are known.
register_knows <- function(register, keys) {
  known <- !is.na(keys)
  known[known] <- vapply(
    env_name(keys[known]),
    exists,
    logical(1L),
    envir = register$steps,
    inherits = FALSE,
    USE.NAMES = FALSE
  )
  known
}

# Whether `step` leads to a document of the kind "unused".
register_has_unused <- function(register, step) {
  identical(register$docs[[step$to]]$kind, "unused")
}

# Take such a document out of the register, for an index that reads it now.
# Returns its fetch record, NULL where `step` leads to another kind.
register_unused <- function(register, step) {
  if (!register_has_unused(register, step)) {
    return(NULL)
  }
  rec <- register$docs[[step$to]]$rec
  rm(list = step$to, envir = register$docs)
  rec
}

# Put `doc` into the register, at the end of `way`, the addresses that led to it
# under `policy`. The first that comes stays. Returns its name, NA for an
# address without a host, which nothing can lead to.
register_doc <- function(register, way, doc, policy) {
  keys <- way_keys(register, way, policy)
  key <- keys[[length(keys)]]
  if (is.na(key)) {
    return(NA_character_)
  }
  name <- env_name(key)
  if (is.null(register$docs[[name]])) {
    register$n <- register$n + 1
    doc$number <- register$n
    assign(name, doc, envir = register$docs)
  }
  register_way(register, way, keys, name)
  name
}

# The step of a request with the record `rec` that a redirect led to a known
# document (led_to_known()). What is on the way there leads to it too.
register_led <- function(register, rec, policy) {
  way <- fetch_way(rec)
  keys <- way_keys(register, way, policy)
  step <- register_step(register, keys[[length(keys)]])
  register_way(register, way, keys, step$to)
  step
}

# The number of the document `name`, NA for one without a name.
register_number <- function(register, name) {
  if (is.na(name)) NA_real_ else register$docs[[name]]$number
}

# Note that the addresses `way`, with the keys `keys`, lead to the document
# `name`.
register_way <- function(register, way, keys, name) {
  for (i in seq_along(way)) {
    if (!is.na(keys[[i]]) && is.null(register_step(register, keys[[i]]))) {
      step <- list(to = name, rest = way[-seq_len(i)])
      assign(env_name(keys[[i]]), step, envir = register$steps)
    }
  }
}

# `policy` for the requests of a call with this register: a redirect to a known
# address ends there (known_rest()).
register_policy <- function(policy, register) {
  policy$known <- function(way, policy) {
    keys <- way_keys(register, way, policy)
    register_step(register, keys[[length(keys)]])$rest
  }
  policy
}

# Whether one more sitemap can be asked for. If not, that limit is reached.
register_has_slot <- function(register, limits) {
  if (
    is.null(register$stopped) &&
      register$total_sitemaps >= limits$max_total_sitemaps
  ) {
    register$stopped <- "sitemap-budget"
  }
  is.null(register$stopped)
}

# A request counts, whatever comes of it (#151).
register_take_slot <- function(register) {
  register$total_sitemaps <- register$total_sitemaps + 1
}

# Whether the `n` rows of a sitemap fit under the limit, and if so, count them.
# If not, that limit is reached: a sitemap is left out as a whole.
register_take_rows <- function(register, n, limits) {
  if (register$total_urls + n > limits$max_total_urls) {
    register$urls_full <- TRUE
    if (is.null(register$stopped)) {
      register$stopped <- "url-budget"
    }
    return(FALSE)
  }
  register$total_urls <- register$total_urls + n
  TRUE
}

# Whether the `n` children of one more index may wait in the queue, and if so,
# count them. A child that is known takes no slot, so the limit on sitemaps
# alone would let a hostile site list 50,000 known ones in each of 50,000
# indexes.
register_take_listed <- function(register, n, limits) {
  all <- register$total_listed + n
  if (all > most_listed(limits)) {
    return(FALSE)
  }
  register$total_listed <- all
  TRUE
}

# The most that the indexes of a call may list together: ten times the limit on
# sitemaps, so that several can list the same ones, never less than for its
# default, and enough for one index that is as long as the caller allows. A
# limit of `Inf` lifts this one too.
most_listed <- function(limits) {
  max(500000, 10 * limits$max_total_sitemaps, limits$max_children)
}
