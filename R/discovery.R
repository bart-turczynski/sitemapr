# Sitemap discovery from a site root (Discovery slice; docs/sitemap-spec.md §9).
#
# Builds the ordered, deduplicated set of candidate sitemap URLs to try against
# a site root from the enabled discovery sources: robots.txt `Sitemap:`
# directives (R/robots.R; ADR-006) and the guessed-path catalog
# (R/discovery-catalog.R), each toggled by `use_robots` / `use_known_paths`.
# robots directives take precedence over catalog guesses on dedup. This file
# owns candidate-URL assembly, full-URL deduplication, the loop that reads one
# candidate after the other, and their classification into accepted/rejected
# rows.
#
# Reused internals (do NOT reimplement here):
#   create_source_records()  R/input.R      root -> normalized origin
#   index_loc_key()          R/index-expansion.R  identity keys for dedup
#   discovery_catalog()      R/discovery-catalog.R  ordered guess catalog
#   register_new()           R/site-register.R  what the call has read so far

#' Build the ordered, deduplicated candidate set for a site root
#'
#' Joins each guessed-path catalog entry to the normalized origin of `root`,
#' producing absolute candidate URLs in catalog order (every generic guess
#' first, then CMS guesses). Candidates are deduplicated on the full-URL
#' identity key — keeping the first (catalog-order) occurrence — so a CMS entry
#' whose URL equals a generic one (Shopify's `/sitemap.xml`) yields a single
#' candidate and a single request.
#'
#' The root is normalized through the shared site-entrypoint policy
#' (`create_source_records(as = "site")`): a schemeless root gets `https://`,
#' the host is IDNA/lower-cased, and any path/query/fragment is dropped to the
#' bare `scheme://host[:port]` origin before the catalog paths are appended.
#'
#' @param root A single site-root URL (character). A bare host is accepted.
#' @param catalog The guess catalog, as from `discovery_catalog()`.
#' @return A tibble with columns `candidate_url`, `catalog_path`, `kind`,
#'   `source`, and `loc_key`, ordered by catalog precedence and deduplicated on
#'   `loc_key`. A root that cannot be parsed raises the underlying
#'   `create_source_records()` classed error.
#' @keywords internal
#' @noRd
discovery_candidates <- function(root, catalog = discovery_catalog()) {
  if (
    !is.character(root) || length(root) != 1L || is.na(root) || !nzchar(root)
  ) {
    abort(
      "`root` must be a single non-empty site-root URL.",
      class = "sitemapr_bad_input"
    )
  }

  root_rec <- create_source_records(root, as = "site")
  origin <- root_rec$normalized_url[[1L]]

  # Build the fetch URLs from the normalized origin + catalog paths. The origin
  # retains any explicit port; `rurl::clean_url` would drop a non-default port,
  # so the fetch key, which keeps the port, drives dedup.
  candidate_url <- paste0(origin, catalog$path)
  cand <- tibble::tibble(
    candidate_url = candidate_url,
    catalog_path = catalog$path,
    kind = catalog$kind,
    source = catalog$source,
    loc_key = index_loc_key(candidate_url)
  )
  # Keep the first (catalog-order) hit.
  cand[!duplicated(cand$loc_key), , drop = FALSE]
}

# Classify one candidate's fetch outcome into (status, reason, http_status).
# Accepted on a 2xx; otherwise rejected with a reason that distinguishes a
# missing guess (`not-found`) from other HTTP and transport outcomes. A 404 is
# an ordinary rejected candidate, NEVER a finding (docs/sitemap-spec.md §9). The
# accepted reason records how the candidate was discovered: `robots` for a
# robots.txt `Sitemap:` directive, else the catalog basis.
classify_candidate <- function(kind, source, rec, provenance = "guessed-path") {
  ok_reason <- if (identical(provenance, "robots")) {
    "robots"
  } else if (identical(kind, "cms")) {
    paste0("catalog-", source)
  } else {
    "catalog-generic"
  }

  if (is.na(rec$error_class)) {
    return(list(
      status = "accepted",
      reason = ok_reason,
      http_status = as.integer(rec$status)
    ))
  }

  status <- as.integer(rec$status)
  reason <- if (!is.na(status) && status == 404L) {
    "not-found"
  } else if (!is.na(status)) {
    paste0("http-", status)
  } else {
    "unreachable"
  }
  list(status = "rejected", reason = reason, http_status = status)
}

# One fetch of discovery's, without the warning on a non-2xx status: a missing
# guessed path or robots.txt is normal. `url` is a URL or a source record.
# Returns the fetch record, or the condition of the fetch that failed.
try_discovery_fetch <- function(url, ...) {
  catch_source_failure(with_phase(
    "fetch",
    if (is.data.frame(url)) url$normalized_url[[1L]] else url,
    withCallingHandlers(
      fetch_source(url, ...),
      sitemapr_http_warning = function(w) invokeRestart("muffleWarning")
    )
  ))
}

# The word for an address that a fetch ending in the condition `cnd` got
# nothing from.
unread_reason <- function(cnd) {
  if (fetch_policy_refusal(cnd)) {
    "blocked"
  } else if (inherits(cnd, "sitemapr_content_coding")) {
    "undecodable"
  } else {
    "unreachable"
  }
}

# What became of one candidate: its columns of the result, with
#   rec    the fetch record with the body of an answer, NULL without one
#   cnd    the condition that ended the fetch (a timeout, a refusal), or NULL
#   led    the fetch record of one that led to a known document
#   first  the first address that answered (first_answered())
candidate_outcome <- function(
  status,
  reason,
  rec = NULL,
  cnd = NULL,
  http_status = NA_integer_,
  final_url = NA_character_,
  led = NULL,
  first = NULL
) {
  list(
    status = status,
    reason = reason,
    reason_code = fetch_reason_code(cnd),
    http_status = http_status,
    final_url = final_url,
    rec = rec,
    cnd = cnd,
    led = led,
    first = first
  )
}

# The first address that gave an answer, of the fetch with the record or the
# condition `rec`: the start of its chain, whatever came after. NULL if nothing
# answered.
first_answered <- function(rec) {
  if (!inherits(rec, "condition")) {
    return(unlist(rec$redirect_chain)[[1L]])
  }
  if (failure_answered(rec)) rec$way[[1L]]
}

# Fetch one candidate, and turn a transport/SSRF/timeout ABORT into a rejected
# outcome instead of letting it fail the whole discovery. One that redirects to
# a known document has what became of that (known_candidate()).
fetch_candidate <- function(
  candidate_url,
  kind,
  source,
  user_agent,
  limits,
  policy = request_policy(),
  provenance = "guessed-path",
  throttle_state = NULL,
  scheme_inferred = FALSE,
  register = register_new()
) {
  rec <- try_discovery_fetch(
    candidate_url,
    scheme_inferred = scheme_inferred,
    user_agent = user_agent,
    limits = limits,
    policy = policy,
    throttle_state = throttle_state
  )
  if (inherits(rec, "condition")) {
    return(candidate_outcome(
      "rejected",
      unread_reason(rec),
      cnd = rec,
      http_status = fetch_condition_status(rec),
      first = first_answered(rec)
    ))
  }
  final_url <- as.character(rec$final_url)
  if (led_to_known(rec)) {
    step <- register_led(register, rec, policy)
    return(known_candidate(register$docs[[step$to]], rec))
  }
  cls <- classify_candidate(kind, source, rec, provenance = provenance)
  candidate_outcome(
    cls$status,
    cls$reason,
    rec = rec,
    http_status = cls$http_status,
    final_url = final_url,
    first = first_answered(rec)
  )
}

# The outcome of a candidate that needs no document of its own, as `doc` is
# known. `led` is the fetch record of one that a redirect led there.
known_candidate <- function(doc, led = NULL) {
  row <- doc$row
  got <- if (is.null(row)) {
    candidate_outcome("accepted", "already-read")
  } else {
    candidate_outcome("rejected", row$reason, NULL, row$cnd, row$http_status)
  }
  if (!is.null(led)) {
    got$led <- led
    got$final_url <- led$final_url
    # A failure that is known is no answer of the site.
    way <- fetch_way(led)
    answered <- length(way) > 1L || is.null(row) || !is.na(row$http_status)
    got$first <- if (answered) way[[1L]]
  }
  got
}

# Put a candidate that gave no document into the register.
register_unread_candidate <- function(register, one, got, policy) {
  answer <- if (is.null(got$cnd)) got$rec else got$cnd
  way <- failed_way(answer, one$candidate_url)
  row <- got[c("reason", "cnd", "http_status")]
  doc <- doc_new("failed", outcome = fetch_outcome(answer), row = row)
  register_doc(register, way, doc, policy)
}

# The candidates that robots.txt names, in the same column shape as
# guessed_path_candidates(). NULL when it names none.
robots_candidates <- function(origin, ...) {
  urls <- discover_robots_sitemaps(origin, ...)
  if (length(urls) == 0L) {
    return(NULL)
  }
  # The robots.txt the directives were read from, after any redirect (NA for
  # supplied text): a root audit names it and compares hosts against it.
  robots_url <- attr(urls, "robots_url", exact = TRUE)
  if (is.null(robots_url)) {
    robots_url <- NA_character_
  }
  urls <- as.character(urls)
  data.frame(
    candidate_url = urls,
    catalog_path = NA_character_,
    kind = "robots",
    source = NA_character_,
    provenance = "robots",
    robots_url = robots_url,
    loc_key = index_loc_key(urls)
  )
}

# The usual addresses at `origin`.
guessed_path_candidates <- function(origin, catalog) {
  g <- discovery_candidates(origin, catalog = catalog)
  data.frame(
    candidate_url = g$candidate_url,
    catalog_path = g$catalog_path,
    kind = g$kind,
    source = g$source,
    provenance = "guessed-path",
    robots_url = NA_character_,
    loc_key = g$loc_key
  )
}

empty_discovery_candidates <- function() {
  data.frame(
    candidate_url = character(0),
    catalog_path = character(0),
    kind = character(0),
    source = character(0),
    provenance = character(0),
    robots_url = character(0),
    loc_key = character(0)
  )
}

# Assemble the ordered, deduplicated candidate set for the source record `site`
# from the enabled discovery sources: robots.txt `Sitemap:` directives first
# (authoritative), then the guessed-path catalog. Deduplication on the full-URL
# identity key keeps the first (robots-then-catalog order) occurrence, so a URL
# listed in both robots.txt and the catalog is a single `robots` candidate.
# robots.txt may name any number of sitemaps: index_limits() bounds how many are
# read. What it says of the site goes on the environment `evidence`
# (discover_robots_sitemaps()).
assemble_candidates <- function(
  site,
  catalog,
  use_known_paths,
  use_robots,
  robots_txt,
  evidence,
  ...
) {
  parts <- list(empty_discovery_candidates())
  evidence$origin <- site$normalized_url[[1L]]
  if (use_robots) {
    parts$robots <- robots_candidates(
      evidence$origin,
      scheme_inferred = isTRUE(site$scheme_inferred[[1L]]),
      robots_txt = robots_txt,
      evidence = evidence,
      ...
    )
  }
  if (use_known_paths) {
    parts$guessed <- guessed_path_candidates(evidence$origin, catalog)
  }
  cand <- do.call(rbind, unname(parts))
  cand[!duplicated(cand$loc_key), , drop = FALSE]
}

# The address where a site answered, of `origin`, or of http where its scheme
# was inferred and `first`, the first address that answered, shows that only
# http did (fetch_connection_failure()).
answered_origin <- function(origin, first) {
  if (is.null(first) || !startsWith(first, "http://")) {
    return(origin)
  }
  sub("^https://", "http://", origin)
}

#' Evaluate discovery candidates against a site root
#'
#' Assembles the candidate set for `root` from the enabled discovery sources
#' (`assemble_candidates()`) and takes one after the other: it is fetched,
#' classified and handed to `read`, and its body let go of before the next one.
#' A candidate is `accepted` (a 2xx response) or `rejected` (a 404 becomes
#' reason `not-found`; other
#' non-2xx become `http-<status>`; a refused request becomes `blocked`;
#' an answer whose body cannot be decoded becomes `undecodable`; a timeout,
#' another transport failure or an address that cannot be read becomes
#' `unreachable`). `http_status` is the status that the server sent, also for a
#' body that is over the limit or cannot be decoded. A missing guess is a
#' rejected candidate, never a finding, and one unreachable guess never fails
#' discovery.
#'
#' One that leads to a document that the call has read is `accepted` as
#' `already-read`, or `rejected` as that was, and not fetched again. Those that
#' a limit leaves out are `rejected` with the limit as the reason. The usual
#' addresses do not count towards the limit on sitemaps.
#'
#' Two sources feed the candidate set: robots.txt `Sitemap:` directives
#' (provenance `robots`) and the guessed-path catalog (provenance
#' `guessed-path`), each toggled by `use_robots` / `use_known_paths`. robots.txt
#' is fetched only
#' for its `Sitemap:` directives, and not at all when `robots_txt` supplies its
#' text; robots rules (`Disallow`/`Allow`) are never
#' applied (ADR-006).
#'
#' @param root A single site-root URL (character). A bare host is accepted. One
#'   that only answers over http is read there, as [read_sitemap()] does.
#' @param catalog The guess catalog, as from `discovery_catalog()`.
#' @param net_limits,index_limits As from `fetch_limits()` and `index_limits()`.
#' @inheritParams discover_sitemaps
#' @param evidence Optional environment for audit coverage evidence.
#' @param register What the call has read, as from `register_new()`.
#' @param read A function of one candidate, a list of its columns with `rec` and
#'   `cnd` (`candidate_outcome()`), called for each in order, also for one that
#'   was not fetched. It reads the document and puts it into the register
#'   (`open_candidate()`). It returns a list, whose `status`, `reason`,
#'   `page_count` and `gzip`, if it has them, go into the row.
#' @return A tibble with one row per candidate and columns
#'   `candidate_url`, `catalog_path`, `kind`, `source`, `provenance`, `status`,
#'   `reason`, `reason_code`, `http_status`, `final_url`, `robots_url` (the
#'   robots.txt a `robots` candidate was read from, after redirects; NA
#'   otherwise), `page_count`, `gzip` and `loc_key`. The
#'   `records` attribute holds the parallel list of fetch records without their
#'   bodies, the `conditions` attribute the aborting condition of each, or NULL,
#'   the `read` attribute what `read` returned, and the `origin` attribute the
#'   site's address, with the scheme it answered at.
#' @keywords internal
#' @noRd
discover_candidates <- function(
  root,
  catalog = discovery_catalog(),
  user_agent = default_user_agent(),
  net_limits = fetch_limits(),
  index_limits = NULL,
  policy = request_policy(),
  use_known_paths = TRUE,
  use_robots = TRUE,
  throttle_state = NULL,
  robots_txt = NULL,
  evidence = new.env(parent = emptyenv()),
  register = register_new(),
  read = function(candidate) list()
) {
  limits <- resolve_index_limits(index_limits)
  site <- create_source_records(root, as = "site")
  # Entry points pin first; this is the backstop for one that forgets.
  policy <- request_policy_pin(policy, site)
  # One per-host throttle state shared across robots + every candidate fetch of
  # this discovery pass. A NULL policy throttle yields a NULL state (no pacing).
  if (is.null(throttle_state)) {
    throttle_state <- throttle_state_new(policy$throttle)
  }
  cand <- assemble_candidates(
    site,
    catalog,
    use_known_paths,
    use_robots,
    robots_txt,
    evidence,
    user_agent = user_agent,
    net_limits = net_limits,
    policy = policy,
    throttle_state = throttle_state
  )
  # Not before robots.txt, which is no sitemap.
  policy <- register_policy(policy, register)
  origin <- evidence$origin
  # Whether nothing has answered yet at a site whose scheme the caller did not
  # write. Until then each usual address is asked for over http too.
  open_scheme <- isTRUE(site$scheme_inferred[[1L]]) &&
    !isTRUE(evidence$answered)

  outcomes <- list()
  i <- 0L
  while (i < nrow(cand)) {
    i <- i + 1L
    one <- as.list(cand[i, ])
    try_http <- open_scheme && !identical(one$provenance, "robots")
    got <- take_candidate(
      one,
      register,
      index_limits = limits,
      user_agent = user_agent,
      limits = net_limits,
      policy = policy,
      throttle_state = throttle_state,
      scheme_inferred = try_http
    )
    # One that robots.txt names can show that the site answers over https. If it
    # is an http address, https is still open.
    named_at <- if (open_scheme && !try_http) got$first
    if (!is.null(named_at) && fetch_same_origin(named_at, origin)) {
      open_scheme <- FALSE
    }
    if (try_http && !is.null(got$first)) {
      open_scheme <- FALSE
      at <- answered_origin(origin, got$first)
      if (at != origin) {
        origin <- at
        before <- cand[seq_len(i - 1L), ]
        cand <- move_candidates(before, one$catalog_path, origin, catalog)
        if (!identical(cand$catalog_path[i], one$catalog_path)) {
          # robots.txt names it over http, and it has had its turn.
          i <- i - 1L
          next
        }
        one <- as.list(cand[i, ])
      }
    }
    if (identical(got$status, "rejected") && !is.null(c(got$rec, got$cnd))) {
      register_unread_candidate(register, one, got, policy)
    }
    out <- read(c(one, got))
    got$rec <- if (!is.null(got$rec)) drop_body(got$rec)
    outcomes[[i]] <- c(got, list(read = out))
  }
  structure(
    candidate_rows(cand, outcomes),
    records = lapply(outcomes, `[[`, "rec"),
    conditions = lapply(outcomes, `[[`, "cnd"),
    read = lapply(outcomes, `[[`, "read"),
    origin = origin
  )
}

# What becomes of the candidate `one` when it is its turn. `...` is for its
# fetch.
take_candidate <- function(one, register, index_limits, policy, ...) {
  key <- way_keys(register, one$candidate_url, policy)
  step <- register_step(register, key)
  if (!is.null(step)) {
    return(known_candidate(register$docs[[step$to]]))
  }
  if (identical(one$provenance, "robots")) {
    if (!register_has_slot(register, index_limits)) {
      return(candidate_outcome("rejected", register$stopped))
    }
    register_take_slot(register)
  } else if (register$urls_full) {
    return(candidate_outcome("rejected", "url-budget"))
  }
  fetch_candidate(
    one$candidate_url,
    one$kind,
    one$source,
    provenance = one$provenance,
    register = register,
    policy = policy,
    ...
  )
}

# The candidates once the usual address at `path` has shown that the site
# answers at `origin`, over http: those that went `before`, that address, and
# the others that had no turn yet. One of them can have been left out at first,
# as robots.txt names it with https.
move_candidates <- function(before, path, origin, catalog) {
  moved <- guessed_path_candidates(origin, catalog)
  moved <- moved[!moved$catalog_path %in% before$catalog_path, ]
  moved <- moved[order(moved$catalog_path != path), ]
  cand <- rbind(before, moved)
  cand[!duplicated(cand$loc_key), , drop = FALSE]
}

candidate_rows <- function(cand, outcomes) {
  # What reading the document showed goes before what its fetch did.
  field <- function(name, type) {
    vapply(
      outcomes,
      function(x) {
        if (!is.null(x$read[[name]])) {
          x$read[[name]]
        } else if (!is.null(x[[name]])) {
          x[[name]]
        } else {
          type
        }
      },
      type
    )
  }
  tibble::tibble(
    candidate_url = cand$candidate_url,
    catalog_path = cand$catalog_path,
    kind = cand$kind,
    source = cand$source,
    provenance = cand$provenance,
    status = field("status", NA_character_),
    reason = field("reason", NA_character_),
    reason_code = field("reason_code", NA_character_),
    http_status = field("http_status", NA_integer_),
    final_url = field("final_url", NA_character_),
    robots_url = cand$robots_url,
    page_count = field("page_count", NA_integer_),
    gzip = field("gzip", NA),
    loc_key = cand$loc_key
  )
}

# ---- what the entry points make of it ----------------------------------------

# Does a guessed-only candidate's body look like a sitemap? Recognition, not
# validity: a corrupt gzip stream or a malformed urlset still qualifies, so a
# broken sitemap at a guessed path is reported rather than silently dropped. A
# text body qualifies only when one of its `lines` is an absolute http(s) URL,
# so a plain "Not found" page does not become a text sitemap. `format` is what
# the body sniffs as.
audit_guess_qualifies <- function(format, lines) {
  if (format %in% c("gzip", "xml-urlset", "xml-sitemapindex", "feed")) {
    return(TRUE)
  }
  identical(format, "text") &&
    any(grepl("^\\s*https?://\\S+\\s*$", lines, perl = TRUE))
}

# Read the document of the candidate `candidate`, with the settings `run`
# (source_run()), and put it into the register of the call. Returns
#   status, reason,   its row of the tree, where they differ from what its fetch
#   page_count, gzip  gave
#   source, src       the opened document, where there is something to say of it
#   held              TRUE for an index. What it lists waits in the queue until
#                     all candidates were opened (expand_held()): else an index
#                     could lead to a document whose fate is not known yet. One
#                     for which the queue has no room is let go of now.
open_candidate <- function(candidate, run) {
  rec <- candidate$rec
  source <- create_source_records(candidate$candidate_url, as = "sitemap")
  src <- open_source(source, run, rec)
  gzip <- identical(as.character(rec$format), "gzip")
  row <- list(page_count = source_page_count(src), gzip = gzip)
  reject <- function(reason, outcome, way) {
    kept <- list(reason = reason, http_status = candidate$http_status)
    doc <- doc_new("failed", outcome = outcome, row = kept)
    register_doc(run$register, way, doc, run$policy)
    c(row, list(status = "rejected", reason = reason))
  }
  named <- identical(candidate$provenance, "robots")
  if (named || audit_guess_qualifies(rec$format, src$decoded$lines)) {
    opened <- list(source = source, src = src)
  } else {
    opened <- NULL
  }
  failure <- source_failure(src)
  if (!is.null(failure)) {
    failed <- unread_outcome(failure, rec$final_url, gzip)
    way <- failed_way(rec, candidate$candidate_url)
    return(c(reject("unparseable", failed, way), opened))
  }
  if (is.null(opened)) {
    # An index that lists such a text would still read it as a sitemap.
    kept <- list(reason = "unparseable", http_status = candidate$http_status)
    doc <- doc_new("unused", rec = rec, row = kept)
    register_doc(run$register, fetch_way(rec), doc, run$policy)
    return(c(row, list(status = "rejected", reason = "unparseable")))
  }
  if (is_index_source(src)) {
    doc <- doc_new("index")
    register_doc(run$register, fetch_way(rec), doc, run$policy)
    opened$src <- with_phase("expand", src$base, begin_source(src, run))
    return(c(row, opened, list(held = !is.null(opened$src$begun))))
  }
  if (!register_take_rows(run$register, row$page_count, run$index_limits)) {
    detail <- c(
      row,
      list(
        gathered = run$register$total_urls,
        max_total_urls = run$index_limits$max_total_urls
      )
    )
    failed <- list(kind = "url-budget", final = rec$final_url, detail = detail)
    return(reject("url-budget", failed, fetch_way(rec)))
  }
  register_doc(run$register, fetch_way(rec), doc_new("leaf"), run$policy)
  c(row, opened)
}

# Why an opened source has no sitemap, as child_failure() has it, or NULL.
source_failure <- function(src) {
  if (is.null(src$failure)) {
    return(child_failure(src$decoded))
  }
  if (inherits(src$failure, "sitemapr_decompression_limit")) {
    return(list(kind = "inflated-too-big", cause = src$failure))
  }
  list(kind = "unparseable")
}

is_index_source <- function(src) {
  identical(src$decoded$kind, "sitemapindex")
}

# How many pages a resolved source lists, NA for one that cannot be read.
source_page_count <- function(src) {
  decoded <- src$decoded
  if (is.null(decoded$kind) || !is.null(decoded$failure)) {
    return(NA_integer_)
  }
  as.integer(count_pages(decoded))
}

# Read what the indexes among the candidates list, all of them together
# (expand_sources()). `read` is what open_candidate() gave for each. Returns it
# with their expanded `src`.
expand_held <- function(read, run) {
  held <- which(vapply(read, function(x) isTRUE(x$held), NA))
  sources <- lapply(read[held], `[[`, "source")
  srcs <- expand_or_fail(sources, lapply(read[held], `[[`, "src"), run)
  for (k in seq_along(held)) {
    read[[held[[k]]]]$src <- srcs[[k]]
  }
  read
}

# The tree of a site: the rows of the candidates `disc`, and those of the
# indexes among them, `below`, a list of trees.
site_tree <- function(disc, below) {
  base <- sitemap_tree_rows(
    depth = 0L,
    parent_sitemap = NA_character_,
    sitemap_url = candidate_refs(disc),
    page_count = disc$page_count,
    gzip = disc$gzip,
    status = disc$status,
    reason = disc$reason,
    reason_code = disc$reason_code,
    provenance = disc$provenance
  )
  do.call(rbind, c(list(base), below))
}

# The candidates that a limit left out, where that is a gap: those that
# robots.txt names, and one that was read and has too many rows.
left_out <- function(disc) {
  disc$reason %in%
    c("sitemap-budget", "url-budget") &
    (disc$provenance == "robots" | !is.na(disc$http_status))
}

# What to say of them, a message for each limit that left some out, by its name
# in `reason`. Empty if there are none.
left_out_messages <- function(disc, limits) {
  left <- left_out(disc)
  declared <- disc$provenance == "robots"
  names <- c(
    "sitemap-budget" = "max_total_sitemaps",
    "url-budget" = "max_total_urls"
  )
  say <- function(reason) {
    own <- left & disc$reason %in% reason
    what <- if (any(own & declared)) {
      sprintf(
        "%d of the %d sitemaps that robots.txt names were left out",
        sum(own & declared),
        sum(declared)
      )
    } else {
      url <- refused_source_ref(disc$candidate_url[own][[1L]])
      sprintf("The sitemap %s was left out", url)
    }
    sprintf(
      "%s, as the limit was reached (%s = %s). To read more, raise it with %s.",
      what,
      names[[reason]],
      limit_text(limits[[names[[reason]]]]),
      "index_limits()"
    )
  }
  vapply(unique(disc$reason[left]), say, "")
}

# Note them for call_problems().
log_left_out <- function(policy, disc, limits) {
  for (message in left_out_messages(disc, limits)) {
    origin <- attr(disc, "origin")
    note_call_problem(
      policy,
      parse_problems("warning", "index-expansion", origin, message)
    )
  }
  invisible(NULL)
}
