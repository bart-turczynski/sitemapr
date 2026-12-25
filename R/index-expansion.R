# Bounded sitemapindex expansion (Index-expansion slice; architecture.md §4,
# docs/findings-contract.md INDEX_* codes).
#
# A top-level `sitemapindex` is expanded by fetching each child sitemap, parsing
# it, and attributing its rows to the child URL. Expansion is RECURSIVE but
# strictly bounded: a maximum depth, a per-index child-count cap, and cycle
# detection on the full-URL identity key together guarantee the traversal
# terminates and never materializes an unbounded global tree.
#
# Layering (architecture.md §3). This engine runs inside the parse API
# (`read_sitemap()` / `sitemap_tree()`), so what happens to each child is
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
#' `max_total_sitemaps` and `max_total_urls` are TRAVERSAL-WIDE aggregate
#' budgets spanning the whole recursive expansion: the first caps how many child
#' sitemaps are fetched in total (an `INDEX_TOTAL_SITEMAPS_EXCEEDED` event), the
#' second caps how many URL rows are gathered in total (an
#' `INDEX_TOTAL_URLS_EXCEEDED` event). Both are FINITE by default — 50 000 child
#' sitemaps and 25 000 000 URL rows, the ceilings a traversal of protocol-legal
#' sitemaps cannot exceed in practice — so an embedding caller is never exposed
#' to an unbounded traversal over a pathological index graph. Pass `Inf`
#' explicitly to opt back out. When a budget is reached the traversal stops and
#' returns the accumulated PARTIAL result.
#'
#' @param max_depth Maximum recursion depth below the root index (integer).
#'   Resolves from the argument, then `getOption("sitemapr.max_index_depth")`,
#'   then the default of 3.
#' @param max_children Maximum number of distinct child entries expanded per
#'   index (integer). Resolves from the argument, then
#'   `getOption("sitemapr.max_index_children")`, then the default of 50 000 (the
#'   sitemap-protocol per-index entry limit).
#' @param max_total_sitemaps Maximum number of child sitemaps fetched across the
#'   entire traversal (numeric). Resolves from the argument, then
#'   `getOption("sitemapr.max_total_sitemaps")`, then the default of 50 000 (the
#'   sitemap-protocol per-index entry limit, reused as the traversal-wide
#'   ceiling). Kept numeric so `Inf` is representable.
#' @param max_total_urls Maximum number of URL rows gathered across the entire
#'   traversal (numeric). Resolves from the argument, then
#'   `getOption("sitemapr.max_total_urls")`, then the default of 25 000 000.
#'   Kept numeric so `Inf` is representable.
#' @return A named list of limits with coerced types.
#' @seealso [fetch_limits()] and [discovery_limits()] for the other bound
#'   constructors, and [read_sitemap()] which accepts `index_limits`.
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
index_loc_key <- function(url, hostless = NA_character_) {
  parsed <- parse_url_adapter(url)
  if (is.na(parsed$host) || !nzchar(parsed$host)) {
    return(hostless)
  }
  build_fetch_key(parsed)
}

# The keys of the addresses of a root index.
root_index_keys <- function(urls) {
  keys <- lapply(unique(urls), index_loc_key, hostless = character(0))
  as.character(unlist(keys))
}

# (b) sitemap-index -> child scope predicate (sitemap-spec §12.2b): which
# advertised child sitemaps fall outside the index's child scope? baseline /
# bing / yandex require the child on the SAME SITE (same authority) as the
# index, no directory restriction; google additionally requires the child in
# the same-or-lower directory as the index. Non-absolute / host-less child locs
# are not evaluable and are treated as in-scope here. Returns a per-child
# logical vector aligned with `child_locs`.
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
    same_site & startsWith(path, self_dir)
  } else {
    same_site
  }
  applies & !(!is.na(in_scope) & in_scope)
}

# (b) index-child scope finding producer (sitemap-spec §12.2b), the SEPARATE
# index-child scope axis - never collapsed with the (a) page-scope axis (§12.2).
# There is NO (c) authority suppression, although Google waives the same-site
# part for a cross-site submission (#120). Emitted ONLY under an engine overlay:
# with `ruleset = NULL` (baseline) it returns empty, keeping the baseline path
# byte-identical. One INDEX_CHILD_OUT_OF_SCOPE per out-of-scope child.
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
  scope <- if (same_dir) "same site + same-or-lower directory" else "same site"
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
# fetch uses, the running counts, the visited keys, and the lists that
# expand_index() returns. Each event is recorded once, as an outcome
# (record_outcome(), R/index-outcomes.R).

# Traversal-wide aggregate-budget gate, evaluated at the top of every child
# loop (so it spans nested recursion via the shared accumulator). Returns TRUE
# once a budget stops the traversal, recording a single outcome the first time.
# The sitemap-count budget is enforced here (before fetching one more child);
# the URL-row budget is enforced in `add_leaf_index_child()`, which knows a
# leaf's row count and sets `acc$stopped` for this gate to honor.
index_budget_stop <- function(parent_url, child_depth, acc) {
  if (isTRUE(acc$stopped)) {
    acc$children_left <- acc$stop_code
    return(TRUE)
  }
  if (acc$total_sitemaps < acc$limits$max_total_sitemaps) {
    return(FALSE)
  }
  record_outcome(
    acc,
    "sitemap-budget",
    index_child(NA_character_, parent_url, child_depth),
    fetched = acc$total_sitemaps,
    max_total_sitemaps = acc$limits$max_total_sitemaps
  )
  acc$stopped <- TRUE
  acc$stop_code <- "INDEX_TOTAL_SITEMAPS_EXCEEDED"
  TRUE
}

# The different sitemaps among `locs`, in order: list(locs, keys), the keys by
# their full-URL identity.
distinct_children <- function(locs) {
  keys <- vapply(locs, index_loc_key, character(1L))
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
# once; overflow beyond the cap is dropped with one recorded outcome. Returns
# `list(locs, keys)` of the survivors.
dedup_and_cap_children <- function(locs, parent_url, child_depth, acc) {
  listed <- distinct_children(locs)
  locs <- listed$locs
  keys <- listed$keys

  cap <- acc$limits$max_children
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

# The addresses read so far, by index_loc_key(), are the names of an
# environment: an index can list 50,000 children, and searching a vector for
# each of them takes the square of that (#117).
visit <- function(keys, acc) {
  for (name in env_name(keys[!is.na(keys)])) {
    assign(name, TRUE, envir = acc$visited)
  }
}

# Which of `keys` were visited. NA, the key of a loc without a host, never is.
is_visited <- function(keys, acc) {
  known <- !is.na(keys)
  known[known] <- vapply(
    env_name(keys[known]),
    exists,
    logical(1L),
    envir = acc$visited,
    inherits = FALSE,
    USE.NAMES = FALSE
  )
  known
}

# Pre-fetch reject gates for one child, evaluated in order. Returns TRUE, with
# the outcome recorded, when the child must not be fetched. Cycle detection runs
# first and before any fetch, so a self-reference or A -> B -> A loop never
# recurses.
index_child_rejected <- function(child, key, acc) {
  if (is_visited(key, acc)) {
    record_outcome(acc, "cycle", child)
    return(TRUE)
  }
  if (child$depth > acc$limits$max_depth) {
    record_outcome(
      acc,
      "depth-exceeded",
      child,
      max_depth = acc$limits$max_depth
    )
    return(TRUE)
  }
  FALSE
}

# An entry with an empty or missing loc. The root's own entries are left to the
# root's XSD check. In a nested index the entry is reported as that index's own
# XSD check reports it: the first such entry carries the index's two documents
# (index_note_missing_locs()), which index_missing_loc_schema_findings()
# validates once for all of them (SITE-dmpiqaum).
index_missing_loc_child <- function(parent_url, child_depth, acc) {
  docs <- NULL
  if (isTRUE(child_depth > acc$root_depth + 1L)) {
    docs <- acc$missing_loc_docs[[parent_url]]
    # Released once taken: the index's later no-loc entries carry nothing, so
    # its rows are built once, and the documents are not held further.
    acc$missing_loc_docs[[parent_url]] <- NULL
  }
  child <- index_child(NA_character_, parent_url, child_depth)
  record_outcome(acc, "missing-loc", child, docs = docs)
}

# A nested index's entries with a blank or missing loc, for their schema
# finding (SITE-dmpiqaum): the index document as read, `full`, and once more as
# `stripped`, without those `<sitemap>` entries, matched as
# parse_sitemapindex() matches them. index_missing_loc_schema_findings()
# (R/index-findings.R) keeps what the XSD check gives `full` and not
# `stripped`. Kept on `acc` by index URL until its entries are reported;
# nothing is kept for an index with none.
index_note_missing_locs <- function(acc, final_url, decoded) {
  if (length(no_loc_entries(decoded)) == 0L) {
    return(invisible(NULL))
  }
  acc$missing_loc_docs[[final_url]] <- index_missing_loc_docs(decoded)
  invisible(NULL)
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

# The `full` and `stripped` documents of index_note_missing_locs(). A tree
# cannot be copied, so the bytes are parsed again for the one that is changed.
# The first parse gave the parser's warnings.
index_missing_loc_docs <- function(decoded) {
  stripped <- suppressWarnings(read_sitemap_xml(decoded$bytes))
  entries <- xml2::xml_find_all(
    xml2::xml_root(stripped),
    xpath_child_core("sitemap")
  )
  xml2::xml_remove(entries[no_loc_entries(decoded)])
  list(full = decoded$doc, stripped = stripped)
}

# ---- bounded-concurrency scheduler (ADR-008) ---------------------------------
#
# Concurrency is a SCHEDULING optimization only: the observable output stays
# byte-identical to sequential mode (ADR-008 §0). The deterministic commit loop
# (`expand_index_node`) is unchanged and remains the single authority for
# counting, budgets, findings, and row/tree/source ORDER; the scheduler only
# WARMS a per-node body cache concurrently, in catalog order, under the global
# `max_active` worker cap layered on the shared per-host throttle. The loop then
# consumes cached bodies in catalog order, so completion order never affects
# output. A warmed body the loop never reaches (a later budget stop, §3/§5, or a
# redirect-induced cycle) is left in the cache and discarded -- canceled,
# contributing nothing. With `max_active <= 1` the scheduler is inert and the
# path is bit-for-bit the sequential default.

# The order in which a batch of `n` prefetch fetches COMPLETE. Production uses
# request order (identity); the `permute_completion_order()` test seam sets
# `sitemapr.completion_order` to force a permutation, so a test can prove the
# committed output is byte-identical regardless of completion order (§0).
# Positions outside `1:n` are dropped and any omitted positions are appended in
# ascending order, so every dispatched child is fetched exactly once.
completion_order <- function(n) {
  perm <- getOption("sitemapr.completion_order", NULL)
  if (is.null(perm)) {
    return(seq_len(n))
  }
  perm <- as.integer(perm)
  perm <- perm[!is.na(perm) & perm >= 1L & perm <= n]
  perm <- perm[!duplicated(perm)]
  c(perm, setdiff(seq_len(n), perm))
}

# Report a dispatch width to an active in-flight probe (the
# `local_inflight_probe()` test seam), recording the running peak so a test can
# assert the global worker cap is never exceeded. A no-op when no probe is set.
#
# `n` is the number of requests in flight at once. Until ssrfr fetches
# concurrently, `fetch_batch_follow()` runs one child at a time and reports 1
# (ADR-013 §5). This is an upper bound the scheduler asserts, NOT an
# observation made from outside the process -- it cannot by itself prove that
# requests overlap (SITE-hxzmvlkn).
inflight_probe_note <- function(n) {
  probe <- getOption("sitemapr.inflight_probe", NULL)
  if (is.null(probe)) {
    return(invisible())
  }
  cur <- if (is.null(probe$peak)) 0L else probe$peak
  probe$peak <- max(cur, as.integer(n))
  invisible()
}

# Fetch one child body, preferring a warmed cache entry from the concurrent
# prefetch. A cache hit is consumed (removed) so a body is used once; a miss
# falls back to an inline fetch -- exactly the sequential path, so the default
# (`max_active <= 1`, empty cache) is byte-identical. Returns what
# fetch_child_source() returns: the fetch record, or the condition that
# aborted the fetch.
child_fetch_cached <- function(child_url, user_agent, net_limits, policy, acc) {
  entry <- waiting_child(child_url, policy, acc)
  if (!is.null(entry)) {
    rm(list = env_name(child_url), envir = acc$fetch_cache)
    add_held_back_sites(policy, attr(entry$crec, "held_back"))
    attr(entry$crec, "held_back") <- NULL
    return(entry$crec)
  }
  fetch_child_source(
    child_url,
    net_limits,
    user_agent,
    policy,
    acc$throttle_state
  )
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
# was asked for (child_home()), or NULL when the caller added none, and the
# request is the same whoever lists the child.
answer_home <- function(policy, child_url) {
  if (is.null(policy$headers) && is.null(policy$auth)) {
    return(NULL)
  }
  child_home(policy$origin_url, child_url)
}

# Fetch a batch of child URLs into `acc$fetch_cache`, bounded by the worker cap.
# The batch is handed to `fetch_batch_follow()`, which fetches the children one
# at a time through ssrfr until ssrfr fetches concurrently (ADR-013 §5). Each
# hop rides the shared throttle and the ssrfr guard; a child that aborts is
# cached as the sequential path's caught abort is: the condition that aborted
# it.
#
# `urls` is reordered by the completion-order seam before dispatch, so a test
# can force children to be requested (and therefore to complete) in a permuted
# order and prove the committed output is unchanged. Cache keys are derived
# from the URLs alone (env_name()), so the cache the commit loop reads
# is order-independent.
fetch_batch_into_cache <- function(
  urls,
  max_active,
  user_agent,
  net_limits,
  policy,
  acc
) {
  n <- length(urls)
  if (n == 0L) {
    return(invisible())
  }
  ordered <- urls[completion_order(n)]
  records <- fetch_batch_follow(
    urls = ordered,
    limits = net_limits,
    user_agent = user_agent,
    policy = policy,
    throttle_state = acc$throttle_state,
    max_active = max_active
  )
  for (k in seq_along(ordered)) {
    acc$fetch_cache[[env_name(ordered[[k]])]] <- list(
      crec = records[[k]],
      home = answer_home(policy, ordered[[k]])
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

# Warm the concurrent fetch cache for one index node's children. Dispatches
# children in CATALOG order that pass the pre-fetch cycle/depth gate and fall
# within the remaining aggregate sitemap-count budget (reserve-before-dispatch,
# §3), so it never dispatches a child without a count slot. The URL-row budget
# is data-dependent (known only after a leaf parses); the commit loop enforces
# it and leaves any over-warmed body unconsumed (canceled, §5). A child that an
# outer index fetched ahead keeps its answer, and takes one of the slots. Keys
# are the requested URLs, matched by `child_fetch_cached()`.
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
    return(invisible())
  }
  # A blank or NA loc has no URL to fetch; the commit loop reports it.
  readable <- !is.na(locs) & nzchar(trim_space(locs)) & !is_visited(keys, acc)
  slots <- max(0, ceiling(limits$max_total_sitemaps - acc$total_sitemaps))
  dispatch <- locs[readable]
  dispatch <- dispatch[seq_len(min(length(dispatch), slots))]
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
}

# What happened to a child whose fetch ended with the condition `cnd`. A URL
# ssrfr could not read is a `sitemapr_ssrf_blocked` condition too, but not a
# refusal: it could not be fetched (fetch_policy_refusal()).
fetch_failure_kind <- function(cnd) {
  if (fetch_policy_refusal(cnd)) {
    "refused"
  } else if (inherits(cnd, "sitemapr_timeout")) {
    "timeout"
  } else if (inherits(cnd, "sitemapr_body_ceiling")) {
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
# caller records the requested URL as visited when it has a host. Record the
# final URL too, for later cycle checks.
fetch_index_child <- function(child, acc) {
  policy <- acc$policy
  policy$origin_url <- child$home
  crec <- child_fetch_cached(
    child$listed,
    acc$user_agent,
    acc$net_limits,
    policy,
    acc
  )
  if (inherits(crec, "condition")) {
    if (!is_source_failure(crec)) {
      stop(crec)
    }
    record_outcome(
      acc,
      fetch_failure_kind(crec),
      child,
      reason = crec$reason,
      max_redirects = crec$max_redirects,
      chain = crec$redirect_chain
    )
    return(NULL)
  }
  # Without its body: the records are kept until the whole index is read.
  acc$sources[[length(acc$sources) + 1L]] <- drop_body(crec)
  acc$total_sitemaps <- acc$total_sitemaps + 1L
  final_key <- index_loc_key(crec$final_url, hostless = character(0))
  visit(final_key, acc)

  if (!is.na(crec$error_class)) {
    record_outcome(
      acc,
      "http-error",
      child,
      crec$final_url,
      http_status = crec$status
    )
    return(NULL)
  }
  crec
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
    refuse_format(decoded$bytes, decoded$format),
    sitemapr_xml_parse_error = function(e) {
      list(kind = "other-format", cause = xml_parse_detail(e))
    }
  )
}

# Decode a fetched child: list(decoded, failure, encoding), `failure` as
# child_failure() has it. `encoding` has the findings on its bytes, which are
# not kept (decode_release()); NULL when nobody asked. A child that passes the
# decompression ceiling, or whose content R cannot hold, is an outcome like any
# other.
decode_index_child <- function(crec, acc) {
  tryCatch(
    with_phase("decode", crec$final_url, {
      decoded <- decode_document(attr(crec, "body"), crec$final_url)
      if (decoded$format %in% xml_sitemap_formats) {
        audit_record_locations(acc$evidence, decoded, crec$final_url)
      }
      failure <- child_failure(decoded)
      # What is wrong with the bytes of such a text is that failure already.
      unread <- identical(failure$kind, "undecodable-text")
      list(
        decoded = decoded,
        failure = failure,
        encoding = if (acc$wants_encoding && !unread) {
          base <- sitemap_subject_ref(crec$final_url)
          encoding_findings(decoded, crec, base)
        }
      )
    }),
    sitemapr_body_ceiling = function(e) {
      list(failure = list(kind = "inflated-too-big", cause = e))
    },
    sitemapr_xml_content_error = function(e) {
      list(failure = list(kind = "unparseable"))
    }
  )
}

add_nested_index_child <- function(child, crec, decoded, gzip, acc) {
  record_outcome(
    acc,
    "nested",
    child,
    crec$final_url,
    page_count = nrow(decoded$children),
    size = decoded$size,
    gzip = gzip,
    cut = isTRUE(crec$status == 206L)
  )
  note_missing_locs(acc, crec$final_url, decoded$missing_locs)
  children <- followed_children(decoded)
  expand_index_node(crec$final_url, children, child$depth, acc, child$home)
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
    at <- length(acc$rows) + 1L
    acc$rows[[at]] <- rows
    acc$leaves[[at]] <- leaf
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
  tryCatch(
    on_urls(rows, source),
    error = function(cnd) {
      leaf <- stream_leaf_ref(source)
      rlang::abort(
        sprintf(
          "Streaming callback failed for leaf %s: %s",
          leaf,
          conditionMessage(cnd)
        ),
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
  if (acc$total_urls + n > acc$limits$max_total_urls) {
    record_outcome(
      acc,
      "url-budget",
      child,
      crec$final_url,
      page_count = n,
      gzip = gzip,
      cut = isTRUE(crec$status == 206L),
      gathered = acc$total_urls,
      max_total_urls = acc$limits$max_total_urls
    )
    acc$stopped <- TRUE
    acc$stop_code <- "INDEX_TOTAL_URLS_EXCEEDED"
    return(invisible(NULL))
  }
  note_missing_locs(acc, crec$final_url, decoded$missing_locs)
  # Hand the leaf to the row sink (default: retain in `acc`; streaming: consume
  # and drop). Sink failures propagate BEFORE the budget and outcome updates
  # below, so the accumulator is never left half-updated for this leaf.
  leaf <- list(
    url = stream_leaf_ref(crec),
    n = n,
    variant = variant,
    home = child$home,
    unread = unread_parts(decoded$missing_locs)
  )
  acc$sink(decoded$rows, crec, leaf)
  acc$total_urls <- acc$total_urls + n
  record_outcome(
    acc,
    "accepted",
    child,
    crec$final_url,
    page_count = n,
    size = decoded$size,
    gzip = gzip,
    cut = isTRUE(crec$status == 206L),
    document = decoded$kind,
    lines_lost = identical(decoded$kind, "text") && NROW(decoded$problems) > 0L
  )
}

# Fetch, decode and expand one child that passed the gates.
expand_index_child <- function(child, acc) {
  crec <- fetch_index_child(child, acc)
  if (is.null(crec)) {
    return(invisible(NULL))
  }
  read <- decode_index_child(crec, acc)
  if (NROW(read$encoding) > 0L) {
    acc$encoding[[length(acc$encoding) + 1L]] <- read$encoding
  }
  gzip <- identical(as.character(crec$format), "gzip")
  if (!is.null(read$failure)) {
    record_outcome(
      acc,
      read$failure$kind,
      child,
      crec$final_url,
      cause = read$failure$cause,
      compressed = gzip
    )
    return(invisible(NULL))
  }
  add <- add_leaf_index_child
  if (identical(read$decoded$kind, "sitemapindex")) {
    add <- add_nested_index_child
    crec <- drop_body(crec)
    index_note_missing_locs(acc, crec$final_url, read$decoded)
  }
  # Released before the rows are handed on and before its own children are read.
  read <- decode_release(read$decoded)
  add(child, crec, read, gzip, acc)
  invisible(NULL)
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

# Expand one already-parsed sitemapindex node's children into the accumulator,
# recursing into nested indexes. `parent_url` is the index that listed these
# children; `parent_depth` is that index's depth (its children land at
# `parent_depth + 1`). `home` is as in child_home().
expand_index_node <- function(parent_url, children, parent_depth, acc, home) {
  child_depth <- parent_depth + 1L
  listed <- children$loc
  if (any(children[["hidden"]])) {
    # Once for all of them, as for entries without a loc.
    child <- index_child(NA_character_, parent_url, child_depth)
    record_outcome(acc, "hidden-loc", child)
    listed <- listed[!children$hidden]
  }
  capped <- dedup_and_cap_children(listed, parent_url, child_depth, acc)
  locs <- capped$locs
  keys <- capped$keys

  # Opt-in bounded concurrency: warm this node's child bodies concurrently
  # (§2/§3) before the deterministic commit loop below consumes them in catalog
  # order. Inert (byte-identical to sequential) when `max_active <= 1`.
  if (acc$max_active > 1L) {
    policy <- acc$policy
    policy$origin_url <- home
    prefetch_index_children(
      locs,
      keys,
      child_depth,
      acc$user_agent,
      acc$limits,
      acc$net_limits,
      policy,
      acc
    )
  }

  for (i in seq_along(locs)) {
    if (index_budget_stop(parent_url, child_depth, acc)) {
      break
    }
    # A blank or NA loc is a missing one (SITE-brphivwe). It is reported before
    # the cycle and depth gates, and never reaches the fetch-cache lookup, which
    # cannot take an empty name.
    if (is.na(locs[[i]]) || !nzchar(trim_space(locs[[i]]))) {
      index_missing_loc_child(parent_url, child_depth, acc)
      next
    }
    child <- index_child(
      locs[[i]],
      parent_url,
      child_depth,
      child_home(home, locs[[i]])
    )
    if (index_child_rejected(child, keys[[i]], acc)) {
      next
    }
    visit(keys[[i]], acc)
    expand_index_child(child, acc)
  }

  invisible(NULL)
}

# Recursively expand a root sitemapindex's children into a bounded result.
#
# `root_url` is the index being expanded (already fetched and parsed by the
# caller); `root_children` is its `parse_sitemapindex()` child table. The root
# sits at `depth` (0 from `read_sitemap()`; the discovery candidate's depth from
# `sitemap_tree()`), so its children land at `depth + 1`. The root's own
# identity key seeds the visited set, so a child pointing back at the root is a
# cycle. So do the addresses in `redirects`, the chain of its fetch, which all
# lead to it (#116).
#
# Returns `list(rows, sources, problems, tree, outcomes, limits, children_left,
# feeds, leaves, missing_locs, encoding, no_loc_indexes)`:
#   rows        tidy URL rows from every reachable leaf (urlset/text/feed), with
#               per-child `source_sitemap` provenance.
#   sources     fetch-metadata records for every fetched child (not the root).
#   problems    index-expansion / fetch / classification events (warnings),
#               then the entries with no loc that none of them reports.
#   tree        one `sitemap_tree` row per visited child node (depth >=
#               depth + 1).
#   outcomes    what happened to each child, in order (R/index-outcomes.R).
#               `problems`, `tree` and `no_loc_indexes` are derived from it, and
#               so are the findings (index_outcome_findings()).
#   limits      the limits the expansion ran under.
#   children_left the code of the limit that stopped it before it came to every
#                 child, NULL if none did.
#   feeds       final URL and parsed dialect of each recognized feed child.
#   leaves      which leaf each part of `rows` is from, in order: its final
#               `url`, its `n` rows, its feed `variant`, NULL unless it is one,
#               its `home` (child_home()) and what its rows may have that was
#               not read (`unread`, unread_parts()). Two leaves can share a URL.
#   missing_locs `list(url, entries)` for each document below the root with
#               entries that have no usable loc (R/missing-loc.R).
#   encoding    the encoding findings of each child that has some, in order.
#               Collected only when `encoding` is TRUE.
#   no_loc_indexes the indexes with a problem for a child with no loc.
#
# `from_file` says that the root is a file, so what it lists gets all of
# `policy` (child_home()). A caller that forgets it sends no credentials.
expand_index <- function(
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
  encoding = FALSE,
  from_file = FALSE
) {
  # Entry points pin first; this is the backstop for one that forgets.
  policy <- request_policy_pin(policy, root_url)
  acc <- new.env(parent = emptyenv())
  acc$user_agent <- user_agent
  acc$limits <- limits
  acc$net_limits <- net_limits
  acc$policy <- policy
  acc$evidence <- evidence
  acc$wants_encoding <- encoding
  acc$encoding <- list()
  acc$rows <- list()
  acc$leaves <- list()
  acc$sources <- list()
  acc$outcomes <- list()
  acc$feeds <- list()
  acc$missing_loc_docs <- list()
  acc$missing_locs <- list()
  acc$root_depth <- depth
  # The path of a file can look like an address (`example.com/sitemap.xml`), but
  # the copy on the web is another document (ADR-015).
  acc$visited <- new.env(parent = emptyenv())
  if (!from_file) {
    visit(root_index_keys(c(root_url, redirects)), acc)
  }
  # Traversal-wide aggregate-budget accounting (spans the whole recursion).
  acc$total_sitemaps <- 0L
  acc$total_urls <- 0L
  acc$stopped <- FALSE
  # Global worker cap for the opt-in bounded-concurrency scheduler (ADR-008).
  # `1L` (default) keeps expansion sequential and byte-identical to today. The
  # per-node fetch cache the scheduler warms; empty at `max_active <= 1`.
  acc$max_active <- max(1L, as.integer(max_active))
  acc$fetch_cache <- new.env(parent = emptyenv())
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

  home <- if (!from_file) policy$origin_url
  expand_index_node(root_url, root_children, depth, acc, home)
  index_expansion_result(acc)
}

# What expand_index() returns, from the finished traversal.
index_expansion_result <- function(acc) {
  no_loc_indexes <- outcome_field(
    outcomes_of_kind(acc$outcomes, "missing-loc"),
    "parent"
  )
  # Last, whatever document they are in.
  no_loc <- lapply(acc$missing_locs, function(d) {
    expanded_missing_loc_problems(d$entries, d$url, no_loc_indexes)
  })
  rows <- if (length(acc$rows) > 0L) {
    do.call(rbind, acc$rows)
  } else {
    empty_sitemap_rows()
  }
  list(
    rows = rows,
    sources = do.call(rbind, acc$sources),
    problems = combine_problems(
      c(list(index_outcome_problems(acc$outcomes)), no_loc)
    ),
    tree = index_outcome_tree(acc$outcomes),
    outcomes = acc$outcomes,
    limits = acc$limits,
    children_left = acc$children_left,
    feeds = acc$feeds,
    leaves = acc$leaves,
    missing_locs = acc$missing_locs,
    encoding = acc$encoding,
    no_loc_indexes = no_loc_indexes
  )
}
