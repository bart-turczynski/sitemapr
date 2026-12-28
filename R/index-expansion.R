# Bounded sitemapindex expansion (Index-expansion slice; architecture.md §4,
# docs/findings-contract.md INDEX_* codes).
#
# A top-level `sitemapindex` is expanded by fetching each child sitemap, parsing
# it, and attributing its rows to the child URL. The indexes among them wait in
# one queue, first in, first out (explore_indexes()). So the first way that
# leads to a sitemap is a shortest one, and none is read or looked through twice
# (R/site-register.R). A maximum depth, a cap on the children of an index and
# the limits on the whole call keep that finite.
#
# Layering (architecture.md §3). This engine runs inside the parse API
# (`read_sitemap()` / `discover_sitemaps()`), so what happens to each child is
# recorded as an outcome that names no finding (R/index-outcomes.R). The
# `problems` and tree rows are derived from the outcomes here, and
# `validate_sitemap()` (Layer F) derives the findings (R/index-findings.R).
#
# Reused internals (do NOT reimplement here):
#   fetch_source()          R/fetch.R          child fetch + metadata record
#   decode_document()       R/decode.R         body bytes -> decoded document
#   build_fetch_key()       R/url.R            full-URL fetch identity
#   parse_url_adapter()     R/url.R            canonical URL component parse
#   parse_problems()        R/problems.R       problems companion constructor

#' Default limits for sitemapindex expansion
#'
#' Returns the configurable bounds the index-expansion engine applies while
#' recursively expanding a `sitemapindex`. Both are safety bounds, not protocol
#' rules: they keep a hostile or accidentally huge index tree from triggering an
#' unbounded burst of requests or unbounded recursion.
#'
#' `max_depth` counts levels below the root index: the root index is depth 0,
#' its children are depth 1, and an index whose children would land beyond
#' `max_depth` is not descended (an `INDEX_DEPTH_EXCEEDED` event).
#' `max_children` caps how many child entries one index contributes after dedup;
#' entries beyond the cap are dropped (an `INDEX_CHILD_COUNT_EXCEEDED` event).
#' `max_total_sitemaps` and `max_total_urls` hold for all that a source leads
#' to, and with `from = "root"` for the whole site: the first is how many
#' sitemaps are requested (an `INDEX_TOTAL_SITEMAPS_EXCEEDED` event), the second
#' how many URLs are gathered (an `INDEX_TOTAL_URLS_EXCEEDED` event). A request
#' that fails counts too. The source itself does not count, nor do robots.txt
#' and the few usual addresses of a site. The sitemaps that robots.txt names
#' come before those that an index lists. At a limit, what was read so far is
#' returned, and [sitemap_problems()] and the findings say how many known
#' sitemaps were left out. The defaults, 50,000 sitemaps and 25,000,000 URLs,
#' are finite so that no site can keep a call busy without end. `Inf` lifts a
#' limit.
#'
#' The sitemaps that an index lists are read before those of the indexes among
#' them, so a limit leaves out the deepest ones first. A sitemap that was read
#' already does not count again. An index is not followed where it would bring
#' what all indexes list together above the highest of ten times
#' `max_total_sitemaps`, `max_children` and 500,000.
#'
#' @param max_depth Maximum recursion depth below the root index (integer).
#'   Resolves from the argument, then `getOption("sitemapr.max_index_depth")`,
#'   then the default of 3.
#' @param max_children Maximum number of distinct child entries expanded per
#'   index (integer). Resolves from the argument, then
#'   `getOption("sitemapr.max_index_children")`, then the default of 50 000 (the
#'   sitemap-protocol per-index entry limit).
#' @param max_total_sitemaps Maximum number of sitemaps requested in total
#'   (numeric). Resolves from the argument, then
#'   `getOption("sitemapr.max_total_sitemaps")`, then the default of 50 000 (the
#'   sitemap-protocol per-index entry limit, reused as the traversal-wide
#'   ceiling). Kept numeric so `Inf` is representable.
#' @param max_total_urls Maximum number of URL rows gathered in total
#'   (numeric). Resolves from the argument, then
#'   `getOption("sitemapr.max_total_urls")`, then the default of 25 000 000.
#'   Kept numeric so `Inf` is representable.
#' @return A named list of limits with coerced types.
#' @seealso [fetch_limits()] for the limits of one request, and [read_sitemap()]
#'   which accepts `index_limits`.
#' @export
#' @examples
#' index_limits()
#' index_limits(max_depth = 2, max_children = 1000)
#' index_limits(max_total_sitemaps = 500, max_total_urls = 1e6)
index_limits <- function(
  max_depth = getOption("sitemapr.max_index_depth", 3L),
  max_children = getOption("sitemapr.max_index_children", 50000L),
  max_total_sitemaps = getOption("sitemapr.max_total_sitemaps", 50000L),
  max_total_urls = getOption("sitemapr.max_total_urls", 25e6)
) {
  check_limit(max_total_sitemaps, "max_total_sitemaps", allow_inf = TRUE)
  check_limit(max_total_urls, "max_total_urls", allow_inf = TRUE)
  list(
    max_depth = count_limit(max_depth, "max_depth"),
    max_children = count_limit(max_children, "max_children"),
    max_total_sitemaps = as.numeric(max_total_sitemaps),
    max_total_urls = as.numeric(max_total_urls)
  )
}

# An entry point's `index_limits`, where NULL means the defaults.
resolve_index_limits <- function(limits) {
  if (is.null(limits)) {
    return(index_limits())
  }
  check_limits_arg(limits, "index_limits", index_limits)
}

# Use discovery's canonical URL identity for cycle detection. A hostless
# location has no resource to visit, even when two indexes list the same text.
# Its key is NA. All addresses are parsed in one call: an index can list 50,000,
# and one call for each takes minutes (#136).
index_loc_key <- function(urls) {
  parsed <- parse_url_adapter(urls)
  keys <- rep(NA_character_, length(urls))
  hosted <- !is.na(parsed$host) & nzchar(parsed$host)
  keys[hosted] <- build_fetch_key(parsed[hosted, , drop = FALSE])
  keys
}

# (b) sitemap-index -> child scope predicate (sitemap-spec §12.2b): which
# advertised child sitemaps fall outside the index's child scope? baseline /
# bing / yandex require the child on the SAME SITE (same authority) as the
# index, no directory restriction; google additionally requires the child in
# the same-or-lower directory as the index, and takes a child on another site
# that a cross-site submission covers (index_child_cross_submitted()).
# Non-absolute / host-less child locs are not evaluable and are treated as
# in-scope here. Returns a per-child logical vector aligned with `child_locs`.
index_child_out_of_scope <- function(index_url, child_locs, ruleset) {
  self <- parse_url_adapter(index_url)
  self_auth <- url_origin(self)
  self_dir <- loc_directory_prefix(self$path)
  parsed <- parse_url_adapter(child_locs)
  host <- as.character(parsed$host)
  path <- as.character(parsed$path)
  # The parser can infer a host from a relative path such as "child.xml".
  absolute <- loc_absoluteness(child_locs) != "relative"
  applies <- absolute & !is.na(host) & nzchar(host)
  same_site <- url_origin(parsed) == self_auth
  in_scope <- if (identical(ruleset$ruleset, "google")) {
    crossed <- index_child_cross_submitted(index_url, child_locs, ruleset)
    (same_site | crossed) & startsWith(path, self_dir)
  } else {
    same_site
  }
  applies & !(!is.na(in_scope) & in_scope)
}

# Which children are on another site than the index, one that the call's
# context covers? For those Google waives the same-site part, "if you set up
# cross-site submission" (§12.9). It states no waiver of the directory part.
index_child_cross_submitted <- function(index_url, child_locs, ruleset) {
  if (!identical(ruleset$ruleset, "google")) {
    return(rep(FALSE, length(child_locs)))
  }
  parsed <- parse_url_adapter(child_locs)
  own <- url_origin(parse_url_adapter(index_url))
  url_origin(parsed) != own & loc_authority_covers(ruleset, parsed, own)
}

# (b) index-child scope finding producer (sitemap-spec §12.2b), the SEPARATE
# index-child scope axis - never collapsed with the (a) page-scope axis (§12.2).
# Emitted ONLY under an engine overlay: with `ruleset = NULL` (baseline) it
# returns empty, keeping the baseline path byte-identical. One
# INDEX_CHILD_OUT_OF_SCOPE per out-of-scope child.
index_scope_folder <- "same-or-lower directory"

index_child_scope_findings <- function(index_url, child_locs, base, ruleset) {
  if (is.null(ruleset) || length(child_locs) == 0L) {
    return(empty_findings())
  }
  if (length(index_url) == 0L || is.na(index_url) || !nzchar(index_url)) {
    return(empty_findings())
  }
  oos <- index_child_out_of_scope(index_url, child_locs, ruleset)
  hits <- which(oos)
  if (length(hits) == 0L) {
    return(empty_findings())
  }
  urls <- child_locs[hits]
  same_dir <- identical(ruleset$ruleset, "google")
  scope <- c("same site", if (same_dir) index_scope_folder)
  scope <- rep(paste(scope, collapse = " + "), length(hits))
  crossed <- index_child_cross_submitted(index_url, urls, ruleset)
  scope[crossed] <- index_scope_folder
  build_findings(
    layer = "index-expansion",
    code = "INDEX_CHILD_OUT_OF_SCOPE",
    severity = "warning",
    subject_type = "index-child",
    subject_ref = index_child_subject_ref(base, hits, urls),
    message = sprintf(
      "Child sitemap %s is outside the index's child scope (%s; spec 12.2b).",
      urls,
      scope
    ),
    excerpt = urls
  )
}

# The traversal's shared state is one environment, `acc`: the policies every
# fetch uses, the register of what the call has read (R/site-register.R), and
# the lists that expand_index() returns. Each event is recorded once, as an
# outcome (record_outcome(), R/index-outcomes.R).

# The different sitemaps among `locs`, in order: list(locs, keys), the keys by
# their full-URL identity.
distinct_children <- function(locs) {
  keys <- index_loc_key(locs)
  keep <- !duplicated(keys)
  # Within this index only, deduplicate hostless entries by their text.
  # Blank and absent locations still share one missing-location report.
  hostless <- is.na(keys)
  if (any(hostless)) {
    text <- locs[hostless]
    text[!nzchar(trim_space(text))] <- NA_character_
    keep[hostless] <- !duplicated(text)
  }
  list(locs = locs[keep], keys = keys[keep])
}

# Deduplicate an index's children (distinct_children()) and apply the per-index
# child-count cap. The same child listed twice is fetched and expanded exactly
# once; overflow beyond the cap is dropped with one recorded outcome. An index
# with more entries than the protocol allows gets one too where the cap doesn't
# say so already: it let all through, or the caller lowered it (#154). Returns
# `list(locs, keys)` of the survivors.
dedup_and_cap_children <- function(locs, parent_url, child_depth, acc) {
  entries <- length(locs)
  listed <- distinct_children(locs)
  locs <- listed$locs
  keys <- listed$keys

  cap <- acc$limits$max_children
  allowed <- protocol_limits()$max_url_count
  if (entries > allowed && (length(locs) <= cap || cap < allowed)) {
    record_outcome(
      acc,
      "too-many-entries",
      index_child(NA_character_, parent_url, child_depth),
      listed = entries,
      limit = allowed
    )
  }
  if (length(locs) > cap) {
    record_outcome(
      acc,
      "child-cap",
      index_child(NA_character_, parent_url, child_depth),
      listed = length(locs),
      max_children = cap
    )
    locs <- locs[seq_len(cap)]
    keys <- keys[seq_len(cap)]
  }

  list(locs = locs, keys = keys)
}

# An entry with an empty or missing loc. The schema check of the index that it
# is in reports it.
index_missing_loc_child <- function(parent_url, child_depth, acc) {
  child <- index_child(NA_character_, parent_url, child_depth)
  record_outcome(acc, "missing-loc", child)
}

# Keep the entries of one read document that have no usable loc
# (R/missing-loc.R): expand_index() returns them, and their problems.
note_missing_locs <- function(acc, url, entries) {
  if (NROW(entries) > 0L) {
    acc$missing_locs[[length(acc$missing_locs) + 1L]] <- list(
      url = url,
      entries = entries
    )
  }
  invisible(NULL)
}

# ---- children fetched ahead of their turn (ADR-008) --------------------------
#
# Concurrency is a matter of WHEN a child is fetched, and never of the output
# (ADR-008 §0). The loop of explore_children() deals with one child after the
# other, and is the only authority for counting, budgets, findings and order.
# With `max_active` above 1 it has the next children fetched side by side
# (R/fetch-rounds.R), and takes each finished chain when it is that child's
# turn. A child that it never comes to, after a limit stopped it or because an
# earlier one redirects there, leaves nothing behind (§5). An index among them
# waits in the queue, so none of its children can take the slot of another that
# was fetched ahead.

# How many children are fetched ahead, as a multiple of `max_active`. More keep
# the connections busier while a slow child holds one, and more sitemaps wait in
# memory for their turn.
children_ahead <- 4L

# Fetch the children from position `i` on that are due next into
# `acc$fetch_cache`, and return the last position that is covered: the last of
# all when each child is fetched at its turn, and the last one fetched when the
# sitemap budget has no slots for the rest.
fetch_ahead <- function(i, locs, keys, child_depth, home, acc) {
  if (acc$max_active <= 1L) {
    return(length(locs))
  }
  last <- min(length(locs), i - 1L + children_ahead * acc$max_active)
  policy <- acc$policy
  policy$origin_url <- home
  covered <- prefetch_index_children(
    locs[i:last],
    keys[i:last],
    child_depth,
    acc$user_agent,
    acc$limits,
    acc$net_limits,
    policy,
    acc = acc
  )
  i - 1L + covered
}

# What fetch_child_source() returns for a child: from its chain, if it was
# fetched ahead, and from a fetch now if not. The entry is removed, so that a
# body is used once and then let go.
child_fetch_cached <- function(child_url, user_agent, net_limits, policy, acc) {
  entry <- waiting_child(child_url, policy, acc)
  drop_waiting(child_url, acc)
  fetch_child_source(
    child_url,
    net_limits,
    user_agent,
    policy,
    acc$throttle_state,
    chain = entry$chain
  )
}

drop_waiting <- function(child_url, acc) {
  name <- env_name(child_url)
  if (!is.null(acc$fetch_cache[[name]])) {
    rm(list = name, envir = acc$fetch_cache)
  }
}

# The cache entry of a child that was fetched ahead and waits for its turn, or
# NULL. A sitemap that a file lists, and an index in that file too, may have
# been fetched ahead with the credentials that only the file's own entry gets:
# that answer is not the index's, unless both are on one site (answer_home()).
waiting_child <- function(child_url, policy, acc) {
  entry <- acc$fetch_cache[[env_name(child_url)]]
  if (is.null(entry)) {
    return(NULL)
  }
  home <- answer_home(policy, child_url)
  if (is.null(home) || fetch_same_origin(entry$home, home)) entry
}

# The URL whose origin got the caller's headers and credentials when `child_url`
# was asked for (child_home()), or NULL when no site gets more than another, and
# the request is the same whoever lists the child.
answer_home <- function(policy, child_url) {
  if (!policy_has_own(policy)) {
    return(NULL)
  }
  child_home(policy$origin_url, child_url)
}

# Fetch `urls` side by side and keep their finished chains in `acc$fetch_cache`,
# under names that depend on the URLs alone.
fetch_batch_into_cache <- function(
  urls,
  max_active,
  user_agent,
  net_limits,
  policy,
  acc
) {
  chains <- fetch_rounds(
    urls,
    net_limits,
    user_agent,
    policy = policy,
    throttle_state = acc$throttle_state,
    max_active = max_active
  )
  names <- env_name(urls)
  for (k in seq_along(urls)) {
    acc$fetch_cache[[names[[k]]]] <- list(
      chain = chains[[k]],
      home = answer_home(policy, urls[[k]])
    )
  }
  invisible()
}

# The names under which an environment keeps `urls`. R translates binding names
# to the native encoding before applying its 10,000-byte limit. Even a short IRI
# can exceed it when characters expand to <U+XXXX> in the C locale. Keep only
# short ASCII URLs as literal names.
env_name <- function(urls) {
  hashed <- nchar(urls, type = "bytes") > 4096L |
    grepl("[\\x80-\\xff]", urls, perl = TRUE, useBytes = TRUE)
  urls[hashed] <- paste0(
    rep("\001oversize:", sum(hashed)),
    vapply(enc2utf8(urls[hashed]), rlang::hash, "", USE.NAMES = FALSE)
  )
  urls
}

# Fetch ahead those of an index's next children, `locs`, that will be read as
# far as one can tell: not the ones that are known or lie too deep, and no
# more than the sitemap budget has slots left (§3). A child that an outer index
# fetched ahead keeps its answer, and takes one of the slots. What a child holds
# is not known before it is parsed, so the loop can still stop at the limit on
# URLs. Returns how many of `locs` that covers.
prefetch_index_children <- function(
  locs,
  keys,
  child_depth,
  user_agent,
  limits,
  net_limits,
  policy,
  acc
) {
  if (child_depth > limits$max_depth) {
    return(length(locs))
  }
  # A blank or NA loc has no URL to fetch; the commit loop reports it.
  readable <- !is.na(locs) &
    nzchar(trim_space(locs)) &
    !register_knows(acc$register, keys)
  asked <- acc$register$total_sitemaps
  slots <- max(0, ceiling(limits$max_total_sitemaps - asked))
  due <- which(readable)
  covered <- if (length(due) > slots) c(0L, due)[[slots + 1]] else length(locs)
  dispatch <- locs[due[due <= covered]]
  waiting <- vapply(
    dispatch,
    function(url) !is.null(waiting_child(url, policy, acc)),
    logical(1L)
  )
  fetch_batch_into_cache(
    dispatch[!waiting],
    acc$max_active,
    user_agent,
    net_limits,
    policy,
    acc
  )
  covered
}

# What happened to a child whose fetch ended with the condition `cnd`. A URL
# ssrfr could not read is a `sitemapr_ssrf_blocked` condition too, but not a
# refusal: it could not be fetched (fetch_policy_refusal()).
fetch_failure_kind <- function(cnd) {
  if (fetch_policy_refusal(cnd)) {
    "refused"
  } else if (inherits(cnd, "sitemapr_timeout")) {
    "timeout"
  } else if (inherits(cnd, too_large_failures)) {
    "too-large"
  } else if (inherits(cnd, "sitemapr_redirect_limit")) {
    "redirect-limit"
  } else {
    "fetch-failed"
  }
}

drop_body <- function(rec) {
  attr(rec, "body") <- NULL
  rec
}

# Fetch one child sitemap and keep its source metadata. Returns its fetch
# record, or NULL when it gave no document, with that outcome recorded. The
# record of one that led to a known document says so (led_to_known()).
fetch_index_child <- function(child, acc) {
  policy <- child_policy(child, acc)
  crec <- child_fetch_cached(
    child$listed,
    acc$user_agent,
    acc$net_limits,
    policy,
    acc
  )
  if (!inherits(crec, "condition")) {
    # Without its body: the records are kept until the whole index is read.
    kept <- if (led_to_known(crec)) acc$moved else acc$sources
    add_entry(kept, drop_body(crec))
  } else if (!is_source_failure(crec)) {
    stop(crec)
  }
  failed <- fetch_outcome(crec)
  if (is.null(failed)) {
    return(crec)
  }
  record_failure(acc, child, failed_way(crec, child$listed), failed)
  NULL
}

# The request policy for `child`, whose `home` gets the caller's own headers.
child_policy <- function(child, acc) {
  policy <- acc$policy
  policy$origin_url <- child$home
  policy
}

# The addresses that led to the document of a fetch record, with its own last.
# This and failed_way() give the chain as it was fetched, with nothing added or
# left out: the register works out from it what each request carried and how
# many redirects there were (way_keys()). For a bare host that answers over http
# alone, it starts at the http address.
fetch_way <- function(rec) {
  as.character(unlist(rec$redirect_chain))
}

# The addresses that the fetch of `url` showed to give nothing. `rec` is its
# record or its condition. Those are the whole chain, if its last address would
# fail alike for whoever comes to it. A timeout, the redirect limit and a
# refused redirect come from the way there, and then it is only the start. The
# time limit is one for the whole chain. A request that was refused before it
# began has no chain, only `url`.
failed_way <- function(rec, url) {
  if (!inherits(rec, "condition")) {
    return(fetch_way(rec))
  }
  way <- if (is.null(rec$way)) url else rec$way
  last <- c(
    "sitemapr_transport_error",
    "sitemapr_content_coding",
    too_large_failures
  )
  if (inherits(rec, "sitemapr_timeout") || !inherits(rec, last)) {
    return(way[[1L]])
  }
  way
}

# Why a fetch gave no document, as list(kind, final, detail) of an outcome, NULL
# where it gave one. `rec` is a fetch record or the condition of a fetch.
fetch_outcome <- function(rec) {
  if (inherits(rec, "condition")) {
    code <- fetch_reason_code(rec)
    undecoded <- inherits(rec, "sitemapr_content_coding")
    detail <- list(
      reason_code = if (!is.na(code)) code,
      refusal = if (!is.na(code)) fetch_refusal_text(rec),
      undecoded = if (undecoded) undecoded_text(rec$status),
      max_redirects = rec$max_redirects,
      chain = rec$redirect_chain
    )
    # As for an HTTP error: the address that sent the answer.
    final <- if (undecoded) rec$url else NA_character_
    return(list(kind = fetch_failure_kind(rec), final = final, detail = detail))
  }
  if (is.na(rec$error_class)) {
    return(NULL)
  }
  detail <- list(http_status = rec$status)
  list(kind = "http-error", final = rec$final_url, detail = detail)
}

# Record that `child` gave nothing, for the reason `failed`, as fetch_outcome()
# has it, and keep it for whoever comes to one of the addresses `way` later.
record_failure <- function(acc, child, way, failed) {
  record_as(acc, child, failed)
  register_read(acc, child, way, doc_new("failed", outcome = failed))
}

# Put into the register what became of the document `child` led to by `way`.
register_read <- function(acc, child, way, doc) {
  register_doc(acc$register, way, doc, child_policy(child, acc))
}

# Record for `child` what happened to a document, as list(kind, final, detail).
record_as <- function(acc, child, outcome) {
  rlang::inject(record_outcome(
    acc,
    outcome$kind,
    child,
    outcome$final,
    !!!outcome$detail
  ))
}

# Why a fetched child is not a sitemap: the outcome's `kind`, and its `cause`,
# which the finding needs: the root name, the message of the gzip or XML parser,
# or the condition that ended the read. A child is never skipped without a
# finding (#64). NULL for a child that was read.
child_failure <- function(decoded) {
  kind <- decoded$failure
  if (is.null(kind)) {
    return(NULL)
  }
  if (identical(kind, "other-format")) {
    return(child_refused_format(decoded))
  }
  cause <- switch(
    kind,
    "malformed-gzip" = conditionMessage(decoded$cause),
    "not-well-formed" = xml_parse_detail(decoded$cause),
    "undecodable-text" = decoded$cause,
    "unsupported-root" = decoded$root
  )
  list(kind = kind, cause = cause)
}

# A body of a format no sitemap has (empty, binary, a tar over the network),
# with refuse_format()'s reason.
child_refused_format <- function(decoded) {
  tryCatch(
    refuse_format(decoded),
    sitemapr_xml_parse_error = function(e) {
      list(kind = "other-format", cause = xml_parse_detail(e))
    }
  )
}

# Decode a fetched child: list(decoded, failure, findings, schema), `failure` as
# child_failure() has it. `findings` are those on its bytes and its XML tree,
# which are not kept (decode_release()), and `schema` is what the schema check
# did (schema_outcome()); both NULL when nobody asked. A child that passes the
# decompression ceiling, or whose content R cannot hold, is an outcome like any
# other.
decode_index_child <- function(crec, acc) {
  tryCatch(
    with_phase("decode", crec$final_url, {
      decoded <- decode_document(attr(crec, "body"), crec$final_url, crec)
      if (decoded$format %in% xml_sitemap_formats) {
        audit_record_locations(acc$evidence, decoded, crec$final_url)
      }
      failure <- child_failure(decoded)
      # What is wrong with the bytes of such a text is that failure already.
      unread <- identical(failure$kind, "undecodable-text")
      if (!acc$checks || unread) {
        return(list(decoded = decoded, failure = failure))
      }
      base <- sitemap_subject_ref(crec$final_url)
      schema <- if (is.null(failure)) child_schema_findings(decoded, base)
      list(
        decoded = decoded,
        failure = failure,
        findings = bind_findings(list(
          encoding_findings(decoded, crec, base),
          schema
        )),
        schema = schema_outcome(schema)
      )
    }),
    sitemapr_decompression_limit = function(e) {
      list(failure = list(kind = "inflated-too-big", cause = e))
    },
    sitemapr_xml_content_error = function(e) {
      list(failure = list(kind = "unparseable"))
    }
  )
}

# The schema findings of a sitemap or an index that was read. NULL for a text or
# a feed, which have no schema.
child_schema_findings <- function(decoded, base) {
  if (decoded$format %in% xml_sitemap_formats && !is.null(decoded$doc)) {
    validate_schema(decoded$doc, base)
  }
}

# A nested index gets its outcome now, and its children wait until those of the
# indexes before it were read.
add_nested_index_child <- function(child, crec, decoded, gzip, acc) {
  name <- register_read(acc, child, fetch_way(crec), doc_new("index"))
  child$link <- c(child$index, register_number(acc$register, name))
  record_outcome(
    acc,
    "nested",
    child,
    crec$final_url,
    page_count = nrow(decoded$children),
    size = decoded$size,
    gzip = gzip,
    cut = isTRUE(crec$status == 206L),
    schema = child$schema
  )
  note_missing_locs(acc, crec$final_url, decoded$missing_locs)
  queue_index(
    acc,
    crec$final_url,
    name,
    followed_children(decoded),
    child$depth + 1L,
    child$home
  )
}

# Put an index at the end of the queue: `url`, its name in the register, and the
# `children` it lists, which are at `child_depth`. `home` is as in child_home().
# Returns whether it is there: not one that would make the queue too long
# (register_take_listed()).
queue_index <- function(acc, url, name, children, child_depth, home) {
  listed <- listed_children(url, children, child_depth, acc)
  n <- length(listed$locs)
  if (!register_take_listed(acc$register, n, acc$limits)) {
    record_outcome(
      acc,
      "listing-budget",
      index_child(NA_character_, url, child_depth),
      left = n,
      most_listed = most_listed(acc$limits)
    )
    return(FALSE)
  }
  policy <- acc$policy
  policy["origin_url"] <- list(home)
  index <- list(
    acc = acc,
    url = url,
    number = register_number(acc$register, name),
    depth = child_depth,
    home = home,
    locs = listed$locs,
    keys = listed_keys(listed$keys, listed$locs, policy)
  )
  add_entry(acc$register$queue, index)
  TRUE
}

is_missing_loc <- function(locs) {
  is.na(locs) | !nzchar(trim_space(locs))
}

# A "row sink" consumes one completed leaf sitemap: it receives that leaf's tidy
# URL rows, its fetch record (a `source_metadata` row) and what `leaves` says
# about it (expand_index()) each time the expander admits a leaf under the
# aggregate URL budget. The DEFAULT sink keeps the rows in the
# accumulator, so `expand_index()` returns one combined tibble exactly as it
# always has (the "default collection is byte-identical" bar), and notes which
# leaf they are. A caller-supplied sink instead consumes each leaf as it lands
# (e.g. streaming it out) and retains nothing, bounding peak retained-row memory
# to a single leaf. The sink is invoked for its side effect only; its return
# value is ignored.
default_row_sink <- function(acc) {
  function(rows, source, leaf) {
    add_entry(acc$rows, rows)
    add_entry(acc$leaves, leaf)
  }
}

# The leaf's identity for a callback-error message: its redirect-resolved final
# URL, or NA when the record is absent.
stream_leaf_ref <- function(source) {
  if (is.null(source) || !("final_url" %in% names(source))) {
    return(NA_character_)
  }
  as.character(source$final_url[[1L]])
}

# Hand one completed leaf's rows to a caller streaming callback, translating any
# error the callback throws into a classed `sitemapr_stream_callback_error` that
# names the leaf sitemap whose callback failed. This aborts the traversal
# cleanly and attributably instead of leaking the raw callback error or a
# half-updated accumulator.
stream_emit_leaf <- function(on_urls, rows, source) {
  catch_error(
    on_urls(rows, source),
    function(cnd) {
      leaf <- stream_leaf_ref(source)
      abort(
        sprintf(
          "Streaming callback failed for leaf %s: %s",
          leaf,
          conditionMessage(cnd)
        ),
        lines = TRUE,
        class = "sitemapr_stream_callback_error",
        leaf = leaf,
        parent = cnd
      )
    }
  )
  invisible(NULL)
}

add_leaf_index_child <- function(child, crec, decoded, gzip, acc) {
  n <- nrow(decoded$rows)
  # Format is a property of the parsed source, even for an empty feed or
  # one whose rows exceed the budget. The fetch record may say only "gzip".
  variant <- if (identical(decoded$kind, "feed")) decoded$variant
  if (!is.null(variant)) {
    feed <- list(url = crec$final_url, variant = variant)
    acc$feeds[[length(acc$feeds) + 1L]] <- feed
  }
  # Stop before emitting rows that would breach the aggregate URL budget: the
  # leaf is left out whole (never partially), so the partial result stays
  # internally consistent, and the leaf is recorded as a rejected tree node.
  if (!register_take_rows(acc$register, n, acc$limits)) {
    detail <- list(
      page_count = n,
      gzip = gzip,
      cut = isTRUE(crec$status == 206L),
      schema = child$schema,
      gathered = acc$register$total_urls,
      max_total_urls = acc$limits$max_total_urls
    )
    failed <- list(
      kind = "url-budget",
      final = crec$final_url,
      detail = detail
    )
    return(record_failure(acc, child, fetch_way(crec), failed))
  }
  note_missing_locs(acc, crec$final_url, decoded$missing_locs)
  # Hand the leaf to the row sink (default: retain in `acc`; streaming: consume
  # and drop). A failure there ends the call, before the outcome is recorded.
  leaf <- list(
    url = stream_leaf_ref(crec),
    n = n,
    variant = variant,
    home = child$home,
    unread = unread_parts(decoded$missing_locs)
  )
  acc$sink(decoded$rows, crec, leaf)
  register_read(acc, child, fetch_way(crec), doc_new("leaf"))
  record_outcome(
    acc,
    "accepted",
    child,
    crec$final_url,
    page_count = n,
    size = decoded$size,
    gzip = gzip,
    cut = isTRUE(crec$status == 206L),
    schema = child$schema,
    document = decoded$kind,
    lines_lost = identical(decoded$kind, "text") && NROW(decoded$problems) > 0L
  )
}

# Fetch and decode one child that no one read before. `step` leads to its
# document where the call has it already and made nothing of it
# (register_unused()).
expand_index_child <- function(child, acc, step = NULL) {
  if (is.null(step)) {
    crec <- fetch_index_child(child, acc)
    if (is.null(crec)) {
      return(invisible(NULL))
    }
    if (led_to_known(crec)) {
      step <- register_led(acc$register, crec, child_policy(child, acc))
    }
  }
  if (!is.null(step)) {
    crec <- register_unused(acc$register, step)
    if (is.null(crec)) {
      return(meet_again(child, step, acc))
    }
    add_entry(acc$sources, drop_body(crec))
  }
  read <- decode_index_child(crec, acc)
  if (NROW(read$findings) > 0L) {
    acc$findings[[length(acc$findings) + 1L]] <- read$findings
  }
  child$schema <- read$schema
  gzip <- identical(as.character(crec$format), "gzip")
  if (!is.null(read$failure)) {
    failed <- unread_outcome(read$failure, crec$final_url, gzip)
    way <- failed_way(crec, child$listed)
    return(record_failure(acc, child, way, failed))
  }
  add <- add_leaf_index_child
  if (identical(read$decoded$kind, "sitemapindex")) {
    add <- add_nested_index_child
    crec <- drop_body(crec)
  }
  # Released before the rows are handed on, or the children wait in the queue.
  read <- decode_release(read$decoded)
  add(child, crec, read, gzip, acc)
}

# The outcome of a document that was fetched and is no sitemap. `failure` is a
# child_failure().
unread_outcome <- function(failure, final_url, gzip) {
  detail <- list(cause = failure$cause, compressed = gzip)
  list(kind = failure$kind, final = final_url, detail = detail)
}

# `child` leads to a document that the call has read, by the step `step`. It
# gets an outcome, but no request.
meet_again <- function(child, step, acc) {
  doc <- acc$register$docs[[step$to]]
  if (identical(doc$kind, "index")) {
    child$link <- c(child$index, doc$number)
  }
  record_as(acc, child, known_outcome(doc))
}

# What an index that lists a known document says of it. A failure is told as it
# was at first, and what else was read has its rows where it was read. Whether
# an index leads back to the one that lists it shows in the end (name_cycles()).
known_outcome <- function(doc) {
  if (identical(doc$kind, "failed")) {
    outcome <- doc$outcome
    outcome$detail$known <- TRUE
    return(outcome)
  }
  if (identical(doc$kind, "index")) {
    # Each index that lists another one breaks the protocol.
    detail <- list(known = TRUE)
    return(list(
      kind = "nested-elsewhere",
      final = NA_character_,
      detail = detail
    ))
  }
  list(kind = "repeat", final = NA_character_)
}

# The URL whose origin gets the policy's credentials when the child listed at
# `loc` is read, and all that the child leads to (ADR-003 §2). For everything
# below an index from the web that is `home`, the URL the caller passed. An
# index in a file has none, NULL: each address the file names is one of its own,
# as for a policy without an origin (fetch_request_plan()). Only `from_file` of
# expand_index() leads there.
child_home <- function(home, loc) {
  if (is.null(home)) loc else home
}

# What an index has to read: list(locs, keys) (dedup_and_cap_children()). What
# the entries of an XML entity and the limits on one index left out is recorded.
listed_children <- function(parent_url, children, child_depth, acc) {
  locs <- children$loc
  if (any(children[["hidden"]])) {
    # Once for all of them, as for entries without a loc.
    child <- index_child(NA_character_, parent_url, child_depth)
    record_outcome(acc, "hidden-loc", child)
    locs <- locs[!children$hidden]
  }
  dedup_and_cap_children(locs, parent_url, child_depth, acc)
}

# Deal with what the indexes in the queue list, one index after the other. Each
# index that this leads to goes to the end, so the depth of what is dealt with
# never decreases: a sitemap is first met on a shortest way to it.
#
# A source that fails (catch_source_failure()) fails for its own root only.
explore_indexes <- function(queue) {
  at <- 0L
  while (at < queue$n) {
    at <- at + 1L
    index <- queue[[as.character(at)]]
    rm(list = as.character(at), envir = queue)
    if (is.null(index$acc$failed)) {
      index$acc$failed <- catch_source_failure(
        with_phase("expand", index$acc$root_url, {
          explore_index(index)
          NULL
        })
      )
    }
  }
}

# Read the children of one `index` of the queue into its accumulator. One that
# is known, or that no limit has room for, gets no request, and the loop goes
# on.
explore_index <- function(index) {
  acc <- index$acc
  locs <- index$locs
  keys <- index$keys
  register <- acc$register
  too_deep <- index$depth > acc$limits$max_depth
  # A blank or NA loc is a missing one (SITE-brphivwe). It never reaches the
  # fetch-cache lookup, which cannot take an empty name.
  missing <- is_missing_loc(locs)
  covered <- 0L
  for (i in seq_along(locs)) {
    if (missing[[i]]) {
      index_missing_loc_child(index$url, index$depth, acc)
      next
    }
    child <- index_child(
      locs[[i]],
      index$url,
      index$depth,
      child_home(index$home, locs[[i]]),
      index$number
    )
    step <- register_step(register, keys[[i]])
    unused <- !is.null(step) && register_has_unused(register, step)
    if (!is.null(step) && !unused) {
      # It may have been fetched ahead.
      drop_waiting(child$listed, acc)
      meet_again(child, step, acc)
    } else if (too_deep) {
      limit <- acc$limits$max_depth
      record_outcome(acc, "depth-exceeded", child, max_depth = limit)
    } else if (unused && !register$urls_full) {
      # It is here already, so it takes no slot.
      expand_index_child(child, acc, step)
    } else if (register_has_slot(register, acc$limits)) {
      if (i > covered) {
        covered <- fetch_ahead(i, locs, keys, index$depth, index$home, acc)
      }
      register_take_slot(register)
      expand_index_child(child, acc)
    } else {
      # By its name: two indexes can list the same one.
      name <- if (is.na(keys[[i]])) locs[[i]] else keys[[i]]
      assign(env_name(name), TRUE, envir = acc$left)
    }
  }
}

# Expand a root sitemapindex's children, and theirs, into a bounded result.
#
# `root_url` is the index being expanded (already fetched and parsed by the
# caller); `root_children` is its `parse_sitemapindex()` child table. The root
# sits at `depth`, so its children land at `depth + 1`. `redirects` is the chain
# of its fetch, whose addresses all lead to it (#116). `register` is what the
# call has read so far (R/site-register.R).
#
# Returns `list(rows, sources, moved, problems, tree, outcomes, limits, feeds,
# leaves, missing_locs, findings, no_loc_indexes)`:
#   rows        tidy URL rows from every reachable leaf (urlset/text/feed), with
#               per-child `source_sitemap` provenance.
#   sources     fetch-metadata records for every fetched child (not the root).
#   moved       the same for the addresses that led to a sitemap read elsewhere.
#   problems    index-expansion / fetch / classification events (warnings),
#               then the entries with no loc that none of them reports.
#   tree        one `discover_sitemaps` row per visited child node (depth >=
#               depth + 1).
#   outcomes    what happened to each child, in order (R/index-outcomes.R).
#               `problems`, `tree` and `no_loc_indexes` are derived from it, and
#               so are the findings (index_outcome_findings()).
#   limits      the limits the expansion ran under.
#   feeds       final URL and parsed dialect of each recognized feed child.
#   leaves      which leaf each part of `rows` is from, in order: its final
#               `url`, its `n` rows, its feed `variant`, NULL unless it is one,
#               its `home` (child_home()) and what its rows may have that was
#               not read (`unread`, unread_parts()).
#   missing_locs `list(url, entries)` for each document below the root with
#               entries that have no usable loc (R/missing-loc.R).
#   findings    the findings on the bytes and the schema of each child that has
#               some, in order. Collected only when `checks` is TRUE.
#   no_loc_indexes the indexes with a problem for a child with no loc.
#
# `from_file` says that the root is a file, so what it lists gets all of
# `policy` (child_home()). A caller that forgets it sends no credentials.
expand_index <- function(...) {
  ex <- finish_expansions(list(begin_expansion(...)))[[1L]]
  if (inherits(ex, "condition")) stop(ex) else ex
}

# The expansion of one root, as an environment: its settings, the register of
# the call, and the lists that index_expansion_result() makes the result from.
# The root is in the queue then, if `queued`. The arguments are those of
# expand_index().
begin_expansion <- function(
  root_url,
  root_children,
  depth = 0L,
  user_agent = default_user_agent(),
  limits = index_limits(),
  net_limits = fetch_limits(),
  policy = request_policy(),
  redirects = NULL,
  sink = NULL,
  throttle_state = NULL,
  max_active = policy_max_active(policy),
  evidence = NULL,
  checks = FALSE,
  from_file = FALSE,
  register = register_new()
) {
  # Entry points pin first; this is the backstop for one that forgets.
  policy <- request_policy_pin(policy, root_url)
  acc <- new.env(parent = emptyenv())
  acc$user_agent <- user_agent
  acc$limits <- limits
  acc$net_limits <- net_limits
  acc$policy <- register_policy(policy, register)
  acc$register <- register
  acc$evidence <- evidence
  acc$checks <- checks
  acc$findings <- list()
  acc$rows <- new_entries()
  acc$leaves <- new_entries()
  acc$sources <- new_entries()
  acc$moved <- new_entries()
  acc$outcomes <- new_entries()
  acc$feeds <- list()
  acc$missing_locs <- list()
  acc$root_url <- root_url
  acc$root_depth <- depth
  # The known sitemaps that a limit left unread, by their names.
  acc$left <- new.env(parent = emptyenv())
  # How many fetches may run at once, 1 by default (ADR-008), and the children
  # that were fetched ahead of their turn: none with 1.
  acc$max_active <- min(max_active, max_active_limit)
  acc$fetch_cache <- register$waiting
  # One per-host throttle state shared by every child fetch across the whole
  # recursion (rides on `acc`, so the recursive helpers need no new parameter).
  # A NULL policy throttle yields a NULL state -> no pacing (byte-identical).
  acc$throttle_state <- if (is.null(throttle_state)) {
    throttle_state_new(policy$throttle)
  } else {
    throttle_state
  }
  # `sink` receives each completed leaf's rows; NULL selects the in-memory
  # collector, keeping the default return byte-identical to the historical one.
  acc$sink <- if (is.null(sink)) default_row_sink(acc) else sink

  # The path of a file can look like an address (`example.com/sitemap.xml`), but
  # the copy on the web is another document (ADR-015).
  name <- NA_character_
  if (!from_file) {
    # An address can be in it twice (way_keys()).
    way <- redirects
    if (!identical(way[length(way)], root_url)) {
      way <- c(way, root_url)
    }
    name <- register_doc(register, way, doc_new("index"), policy)
  }
  home <- if (!from_file) policy$origin_url
  acc$queued <- queue_index(
    acc,
    root_url,
    name,
    root_children,
    depth + 1L,
    home
  )
  acc
}

# Read all that the expansions `begun` lead to, which share one register, and
# return the result of each, or the condition that ended it.
finish_expansions <- function(begun) {
  if (length(begun) == 0L) {
    return(list())
  }
  explore_indexes(begun[[1L]]$register$queue)
  for (acc in begun) {
    if (length(acc$left) > 0L) {
      index <- index_child(NA_character_, acc$root_url, acc$root_depth + 1L)
      record_children_left(acc, index)
    }
  }
  outcomes <- name_cycles(lapply(begun, function(acc) entry_list(acc$outcomes)))
  Map(
    function(acc, outcomes) {
      if (is.null(acc$failed)) {
        index_expansion_result(acc, outcomes)
      } else {
        acc$failed
      }
    },
    begun,
    outcomes
  )
}

# Record once, for the index `index`, that a limit left out sitemaps that are
# known, and how many.
record_children_left <- function(acc, index) {
  limit <- acc$register$stopped
  kind <- if (identical(limit, "url-budget")) "urls-left" else limit
  record_outcome(
    acc,
    kind,
    index,
    left = length(acc$left),
    fetched = acc$register$total_sitemaps,
    max_total_sitemaps = acc$limits$max_total_sitemaps,
    max_total_urls = acc$limits$max_total_urls
  )
}

# The outcomes of several roots, a list for each, with a "cycle" for each link
# of a loop that leads back to an index with a lower number, or to itself. Every
# loop has such a link, and a first visit never is one, as it gives the index
# its number.
name_cycles <- function(outcomes) {
  all <- unlist(outcomes, recursive = FALSE)
  linked <- which(vapply(all, function(x) !is.null(x$link), NA))
  from <- vapply(all[linked], function(x) x$link[[1L]], 0)
  to <- vapply(all[linked], function(x) x$link[[2L]], 0)
  # Nothing leads to an index in a file, which has no number.
  back <- !is.na(from) & to <= from
  if (any(back)) {
    for (i in linked[back & in_loop(from, to)]) {
      all[[i]]$kind <- "cycle"
    }
  }
  unname(split(all, rep(factor(seq_along(outcomes)), lengths(outcomes))))
}

# Which of the links `from` -> `to` are part of a loop.
in_loop <- function(from, to) {
  nodes <- unique(c(from, to))
  from <- match(from, nodes)
  to <- match(to, nodes)
  group <- loop_groups(split(to, factor(from, seq_along(nodes))))
  group[from] == group[to]
}

# One number for all nodes that lead to each other. `leads` has the nodes that
# each node leads to. This is Tarjan's algorithm for strongly connected
# components, without recursion: an adversary can chain 50,000 indexes.
loop_groups <- function(leads) {
  n <- length(leads)
  number <- low <- group <- turn <- way <- open <- integer(n)
  met <- deep <- waiting <- 0L
  for (start in seq_len(n)) {
    if (number[[start]] == 0L) {
      deep <- 1L
      way[[1L]] <- start
    }
    while (deep > 0L) {
      node <- way[[deep]]
      if (number[[node]] == 0L) {
        met <- met + 1L
        number[[node]] <- low[[node]] <- met
        waiting <- waiting + 1L
        open[[waiting]] <- node
      }
      if (turn[[node]] < length(leads[[node]])) {
        turn[[node]] <- turn[[node]] + 1L
        to <- leads[[node]][[turn[[node]]]]
        if (number[[to]] == 0L) {
          deep <- deep + 1L
          way[[deep]] <- to
        } else if (group[[to]] == 0L) {
          low[[node]] <- min(low[[node]], number[[to]])
        }
        next
      }
      deep <- deep - 1L
      if (deep > 0L) {
        above <- way[[deep]]
        low[[above]] <- min(low[[above]], low[[node]])
      }
      if (low[[node]] == number[[node]]) {
        repeat {
          member <- open[[waiting]]
          waiting <- waiting - 1L
          group[[member]] <- node
          if (member == node) break
        }
      }
    }
  }
  group
}

# What expand_index() returns, from the finished expansion.
index_expansion_result <- function(acc, outcomes) {
  no_loc_indexes <- outcome_field(
    outcomes_of_kind(outcomes, "missing-loc"),
    "parent"
  )
  # Last, whatever document they are in.
  no_loc <- lapply(acc$missing_locs, function(d) {
    expanded_missing_loc_problems(d$entries, d$url, no_loc_indexes)
  })
  rows <- if (acc$rows$n > 0L) {
    do.call(rbind, entry_list(acc$rows))
  } else {
    empty_sitemap_rows()
  }
  list(
    rows = rows,
    sources = do.call(rbind, entry_list(acc$sources)),
    moved = do.call(rbind, entry_list(acc$moved)),
    problems = combine_problems(
      c(list(index_outcome_problems(outcomes)), no_loc)
    ),
    tree = index_outcome_tree(outcomes),
    outcomes = outcomes,
    limits = acc$limits,
    feeds = acc$feeds,
    leaves = entry_list(acc$leaves),
    missing_locs = acc$missing_locs,
    findings = acc$findings,
    no_loc_indexes = no_loc_indexes
  )
}

# Note what the limits left out of the expansion `ex`, for the problems of its
# tree (call_problems()): only some of that has a row there.
log_left_children <- function(policy, ex) {
  no_row <- is.na(outcome_kind_rows(ex$outcomes)$status)
  kinds <- outcome_field(ex$outcomes, "kind")
  left <- no_row | kinds %in% c("depth-exceeded", "url-budget")
  if (any(left)) {
    note_call_problem(policy, index_outcome_problems(ex$outcomes[left]))
  }
}
