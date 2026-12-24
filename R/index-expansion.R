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
# (`read_sitemap()` / `sitemap_tree()`), so the bounded-traversal events it
# detects are recorded as `problems` (the code-free parse companion), never as
# findings. The stable INDEX_* finding codes (INDEX_CYCLE_DETECTED,
# INDEX_DEPTH_EXCEEDED, INDEX_CHILD_COUNT_EXCEEDED, SITEMAP_INDEX_NESTED) are
# emitted later by `validate_sitemap()` (Layer F), which maps these problems to
# the findings contract.
#
# Reused internals (do NOT reimplement here):
#   fetch_source()          R/fetch.R          child fetch + metadata record
#   parse_dispatch()        R/read-sitemap.R   body bytes -> list(kind, rows...)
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
  check_limit(max_depth, "max_depth")
  check_limit(max_children, "max_children")
  check_limit(max_total_sitemaps, "max_total_sitemaps", allow_inf = TRUE)
  check_limit(max_total_urls, "max_total_urls", allow_inf = TRUE)
  list(
    max_depth = as.integer(max_depth),
    max_children = as.integer(max_children),
    max_total_sitemaps = as.numeric(max_total_sitemaps),
    max_total_urls = as.numeric(max_total_urls)
  )
}

resolve_index_limits <- function(limits) {
  if (is.null(limits)) {
    return(index_limits())
  }
  limits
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

# (b) sitemap-index -> child scope predicate (sitemap-spec §12.2b): which
# advertised child sitemaps fall outside the index's child scope? baseline /
# bing / yandex require the child on the SAME SITE (same authority) as the
# index, no directory restriction; google additionally requires the child in
# the same-or-lower directory as the index. Non-absolute / host-less child locs
# are not evaluable and are treated as in-scope here. Returns a per-child
# logical vector aligned with `child_locs`.
index_child_out_of_scope <- function(index_url, child_locs, ruleset) {
  self <- parse_url_adapter(index_url)
  self_auth <- loc_authority(self)
  self_dir <- loc_directory_prefix(self$path)
  parsed <- parse_url_adapter(child_locs)
  host <- as.character(parsed$host)
  path <- as.character(parsed$path)
  # The parser can infer a host from a relative path such as "child.xml".
  absolute <- loc_absoluteness(child_locs) != "relative"
  applies <- absolute & !is.na(host) & nzchar(host)
  same_site <- loc_authority(parsed) == self_auth
  in_scope <- if (identical(ruleset$ruleset, "google")) {
    same_site & startsWith(path, self_dir)
  } else {
    same_site
  }
  applies & !(!is.na(in_scope) & in_scope)
}

# (b) index-child scope finding producer (sitemap-spec §12.2b), the SEPARATE
# index-child scope axis - never collapsed with the (a) page-scope axis (§12.2).
# Per-source: a child inherits nothing implicitly and a submitted/verified
# parent index confers no authority on a cross-site child (§12.1), so there is
# NO (c) authority suppression. Emitted ONLY under an engine overlay: with
# `ruleset = NULL` (baseline) it returns empty, keeping the baseline path
# byte-identical. One INDEX_CHILD_OUT_OF_SCOPE per out-of-scope child.
index_child_scope_findings <- function(index_url, child_locs, base, ruleset) {
  if (is.null(ruleset) || length(child_locs) == 0L) {
    return(empty_index_findings())
  }
  if (length(index_url) == 0L || is.na(index_url) || !nzchar(index_url)) {
    return(empty_index_findings())
  }
  oos <- index_child_out_of_scope(index_url, child_locs, ruleset)
  hits <- which(oos)
  if (length(hits) == 0L) {
    return(empty_index_findings())
  }
  urls <- child_locs[hits]
  same_dir <- identical(ruleset$ruleset, "google")
  scope <- if (same_dir) "same site + same-or-lower directory" else "same site"
  index_findings(
    code = rep("INDEX_CHILD_OUT_OF_SCOPE", length(hits)),
    severity = rep("warning", length(hits)),
    subject_type = rep("index-child", length(hits)),
    subject_ref = index_child_subject_ref(base, hits, urls),
    message = sprintf(
      "Child sitemap %s is outside the index's child scope (%s; spec 12.2b).",
      urls,
      scope
    ),
    evidence = lapply(urls, function(u) finding_evidence(excerpt = u)),
    is_strict_only = rep(FALSE, length(hits))
  )
}

# Record one index-expansion tree row into the accumulator. `provenance` is
# "child-of-index" for every node reached by expansion (the parent is the index
# that listed it); `page_count`/`gzip` are NA for nodes never fetched.
add_tree_row <- function(
  acc,
  depth,
  parent_sitemap,
  sitemap_url,
  page_count = NA_integer_,
  gzip = NA,
  status,
  reason = NA_character_
) {
  acc$tree[[length(acc$tree) + 1L]] <- sitemap_tree_rows(
    depth = depth,
    parent_sitemap = parent_sitemap,
    sitemap_url = sitemap_url,
    page_count = page_count,
    gzip = gzip,
    status = status,
    reason = reason,
    provenance = "child-of-index"
  )
}

# Record one index-expansion problem into the accumulator (severity "warning",
# code-free per the problems!=findings invariant; see file header).
add_index_problem <- function(acc, category, subject_ref, message) {
  acc$problems[[length(acc$problems) + 1L]] <- parse_problems(
    severity = "warning",
    category = category,
    subject_ref = subject_ref,
    message = message
  )
}

# Record one traversal event: its problem, and its INDEX_* finding `code` in
# the side table (add_child_code()). The mapper reads the code from there and
# never from `message`, which holds a URL of the sitemap's choosing.
add_index_event <- function(acc, code, subject_ref, message) {
  add_index_problem(acc, "index-expansion", subject_ref, message)
  add_child_code(acc, code, subject_ref)
}

# Traversal-wide aggregate-budget gate, evaluated at the top of every child
# loop (so it spans nested recursion via the shared accumulator). Returns TRUE
# once a budget stops the traversal, recording a single code-free problem the
# first time. The sitemap-count budget is enforced here (before fetching one
# more child); the URL-row budget is enforced in `add_leaf_index_child()`, which
# knows a leaf's row count and sets `acc$stopped` for this gate to honor.
index_budget_stop <- function(acc, parent_url, limits) {
  if (isTRUE(acc$stopped)) {
    return(TRUE)
  }
  if (acc$total_sitemaps >= limits$max_total_sitemaps) {
    add_index_event(
      acc,
      "INDEX_TOTAL_SITEMAPS_EXCEEDED",
      parent_url,
      sprintf(
        paste0(
          "Aggregate sitemap budget reached: %d child sitemaps fetched ",
          "(max_total_sitemaps = %s); traversal stopped, partial result."
        ),
        acc$total_sitemaps,
        format(limits$max_total_sitemaps)
      )
    )
    acc$stopped <- TRUE
    return(TRUE)
  }
  FALSE
}

# Deduplicate an index's children on the full-URL identity key (keeping catalog
# order) and apply the per-index child-count cap. The same child listed twice is
# fetched and expanded exactly once; overflow beyond the cap is dropped with one
# recorded event. Returns `list(locs, keys)` of the survivors.
dedup_and_cap_children <- function(locs, parent_url, limits, acc) {
  keys <- vapply(locs, index_loc_key, character(1L))
  keep <- !duplicated(keys)
  # Within this index only, deduplicate hostless entries by their text.
  # Blank and absent locations still share one missing-location report.
  hostless <- is.na(keys)
  if (any(hostless)) {
    text <- locs[hostless]
    text[!nzchar(trimws(text))] <- NA_character_
    keep[hostless] <- !duplicated(text)
  }
  locs <- locs[keep]
  keys <- keys[keep]

  if (length(locs) > limits$max_children) {
    add_index_event(
      acc,
      "INDEX_CHILD_COUNT_EXCEEDED",
      parent_url,
      sprintf(
        "Sitemap index %s lists %d children; expanding the first %d (cap).",
        parent_url,
        length(locs),
        limits$max_children
      )
    )
    locs <- locs[seq_len(limits$max_children)]
    keys <- keys[seq_len(limits$max_children)]
  }

  list(locs = locs, keys = keys)
}

# Pre-fetch reject gates for one child, evaluated in order. Returns a rejection
# reason (`"cycle"` / `"depth-exceeded"`) and records the matching problem, or
# `NA_character_` when the child is fetchable. Cycle detection runs first and
# before any fetch, so a self-reference or A -> B -> A loop never recurses.
index_child_reject <- function(child_url, key, child_depth, limits, acc) {
  if (!is.na(key) && key %in% acc$visited) {
    child_url <- refused_source_ref(child_url)
    add_index_event(
      acc,
      "INDEX_CYCLE_DETECTED",
      child_url,
      sprintf(
        "Sitemap index cycle: %s already visited; not followed.",
        child_url
      )
    )
    return("cycle")
  }

  if (child_depth > limits$max_depth) {
    child_url <- refused_source_ref(child_url)
    add_index_event(
      acc,
      "INDEX_DEPTH_EXCEEDED",
      child_url,
      sprintf(
        "Sitemap index depth limit (%d) exceeded at %s; not followed.",
        limits$max_depth,
        child_url
      )
    )
    return("depth-exceeded")
  }

  NA_character_
}

# Record the finding code for the problem just added to `acc$problems`, on
# `subject` (a sitemap URL). This side table is the channel by which
# index_findings_from_problems() (R/validate-sitemap.R) learns a problem's code
# without reading it from the message, since problems carry no code (file
# header). Call it right after add_index_problem(): `problem` is that row. An
# NA `code` says the problem gets no finding; `detail` is what the mapper
# needs to build the code's rows, if anything (see index_unfetchable_child()).
add_child_code <- function(acc, code, subject, detail = NULL) {
  acc$child_codes[[length(acc$child_codes) + 1L]] <- tibble::tibble(
    problem = length(acc$problems),
    code = code,
    subject = subject,
    detail = list(detail)
  )
}

# The child-code side table: one row per coded problem.
empty_child_codes <- function() {
  tibble::tibble(
    problem = integer(0),
    code = character(0),
    subject = character(0),
    detail = list()
  )
}

# A nested index's entries with a blank or missing loc, for their schema
# finding (SITE-dmpiqaum): the index document parsed twice from the bytes
# already fetched (never refetched), as `full` and as `stripped`, the latter
# without those `<sitemap>` entries, matched as parse_sitemapindex() matches
# them. index_nested_missing_loc_findings() (R/validate-sitemap.R) keeps what
# the XSD check gives `full` and not `stripped`. Kept on `acc` by index URL
# until its entries are reported; nothing is kept for an index with none, or
# whose bytes fail to parse again (no finding, never an abort).
index_note_missing_locs <- function(acc, crec, cparsed) {
  loc <- cparsed$children$loc
  if (!any(is.na(loc) | !nzchar(loc))) {
    return(invisible(NULL))
  }
  docs <- tryCatch(
    index_missing_loc_docs(attr(crec, "body")),
    error = function(cnd) NULL
  )
  if (!is.null(docs)) {
    acc$missing_loc_docs[[crec$final_url]] <- docs
  }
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

# The `full` and `stripped` documents of index_note_missing_locs() from an
# index body, gzip or not.
index_missing_loc_docs <- function(bytes) {
  if (identical(sniff_format(bytes), "gzip")) {
    bytes <- gzip_decompress(bytes)
  }
  stripped <- read_sitemap_xml(bytes)
  entries <- xml2::xml_find_all(
    xml2::xml_root(stripped),
    xpath_child_core("sitemap")
  )
  entry_loc <- core_child_text(entries, "loc")
  xml2::xml_remove(entries[is.na(entry_loc) | !nzchar(entry_loc)])
  list(full = read_sitemap_xml(bytes), stripped = stripped)
}

# A child that could not be fetched. index_child_fetch_failed()
# (R/validate-sitemap.R) reads this message and index_http_error_child()'s to
# emit a fetch finding, whose code `code` records (fetch_failure_code(): a
# timeout, the body ceiling, else FETCH_FAILED). A child with an empty or
# missing loc (NA) is worded apart, naming the index that lists it, and gets
# no fetch finding (SITE-brphivwe). The root's own entries are left to the
# root's XSD check (code NA: no finding). In a nested index the entry is
# reported as that index's own XSD check reports it: the first such entry
# carries the index's two documents (index_note_missing_locs()), which the
# mapper validates once for all of them (SITE-dmpiqaum).
index_unfetchable_child <- function(
  acc,
  child_url,
  child_depth,
  parent_url,
  code = "FETCH_FAILED"
) {
  if (is.na(child_url)) {
    add_index_problem(
      acc,
      "fetch",
      child_url,
      sprintf(
        "Sitemap index %s lists a child with an empty or missing <loc>; %s",
        parent_url,
        "skipped."
      )
    )
    acc$no_loc_indexes <- c(acc$no_loc_indexes, parent_url)
    if (isTRUE(child_depth > acc$root_depth + 1L)) {
      docs <- acc$missing_loc_docs[[parent_url]]
      # Released once taken: the index's later no-loc entries carry nothing,
      # so its rows are built once, and the documents are not held further.
      acc$missing_loc_docs[[parent_url]] <- NULL
      add_child_code(acc, "SCHEMA_INVALID", parent_url, detail = docs)
    } else {
      add_child_code(acc, NA_character_, parent_url)
    }
  } else {
    add_index_problem(
      acc,
      "fetch",
      child_url,
      sprintf("Child sitemap %s could not be fetched; skipped.", child_url)
    )
    add_child_code(acc, code, child_url)
  }
  add_tree_row(
    acc,
    child_depth,
    parent_url,
    child_url,
    status = "rejected",
    reason = "unfetchable"
  )
}

# A child the fetch guard refused (a private address, a downgrade under
# "strict"): reported as refused, with discovery's reason "blocked", never as
# an unfetchable or invalid sitemap (ADR-013 §3).
index_blocked_child <- function(acc, cnd, child_url, child_depth, parent_url) {
  target <- refused_source_ref(child_url)
  add_index_problem(
    acc,
    "fetch",
    target,
    sprintf(
      "Child sitemap %s was refused by the fetch policy (%s); skipped.",
      target,
      cnd$reason
    )
  )
  add_tree_row(
    acc,
    child_depth,
    parent_url,
    child_url,
    status = "rejected",
    reason = "blocked"
  )
}

index_http_error_child <- function(acc, crec, child_depth, parent_url) {
  add_index_problem(
    acc,
    "fetch",
    crec$final_url,
    sprintf(
      "Child sitemap %s returned HTTP %s; skipped.",
      crec$final_url,
      crec$status
    )
  )
  add_tree_row(
    acc,
    child_depth,
    parent_url,
    crec$final_url,
    status = "rejected",
    reason = "http-error"
  )
}

# A child that fetched but could not be parsed, and `failure`, the
# child_parse_failure() that says why. The problem names the XML parser's
# message when the body is not well-formed XML, else it is generic. The code is
# the one the same body gets when submitted alone, kept in the side table with
# what index_child_parse_finding() (R/validate-sitemap.R) needs to build that
# row. An uncoded failure gets no finding.
index_unparseable_child <- function(
  acc,
  final_url,
  child_depth,
  parent_url,
  failure
) {
  message <- if (is.null(failure$xml_detail)) {
    sprintf("Child sitemap %s could not be parsed; skipped.", final_url)
  } else {
    sprintf(
      "Child sitemap %s could not be parsed as XML: %s; skipped.",
      final_url,
      failure$xml_detail
    )
  }
  add_index_problem(acc, "classification", final_url, message)
  subject <- if (is.null(failure$subject)) final_url else failure$subject
  add_child_code(acc, failure$code, subject, detail = failure$detail)
  add_tree_row(
    acc,
    child_depth,
    parent_url,
    final_url,
    status = "rejected",
    reason = "unparseable"
  )
}

# Why a fetched child failed to parse: its finding `code` (NA for none), the
# `detail` the mapper needs to build that code's row (the root name, the gzip
# or XML parser's message, a source failure condition), `xml_detail`, the XML
# parser's message when the body is not well-formed XML, for the problem's
# wording, and `subject`, the URL the row names when it is not the child's
# final URL (NULL).
child_parse_failure <- function(
  code,
  detail = NULL,
  xml_detail = NULL,
  subject = NULL
) {
  structure(
    list(
      code = code,
      detail = detail,
      xml_detail = xml_detail,
      subject = subject
    ),
    class = "child_parse_failure"
  )
}

# A body parse_dispatch() refuses by its sniffed format. HTML is
# UNSUPPORTED_HTML_MASQUERADE, as a submitted source; any other format (an
# empty or binary body, a tar over the network) reaches the XML parser as a
# submitted source (validate_sitemap_source(), validate_xml_parts()), and the
# same parse is run here for it: a body that is not well-formed is
# UNSUPPORTED_FORMAT with the parser's message, and one that parses is checked
# for its root as the source is, so another root is UNSUPPORTED_ROOT. A body
# that parses to a supported root (one the sniffer took for binary) gets no
# classification finding as a source, so none here either: NA.
child_format_failure <- function(cnd, bytes) {
  if (identical(cnd$format, "html")) {
    return(child_parse_failure("UNSUPPORTED_HTML_MASQUERADE"))
  }
  if (identical(sniff_format(bytes), "gzip")) {
    bytes <- gzip_decompress(bytes)
  }
  doc <- tryCatch(
    read_sitemap_xml(bytes),
    sitemapr_xml_parse_error = function(e) e
  )
  if (inherits(doc, "condition")) {
    return(child_parse_failure("UNSUPPORTED_FORMAT", xml_parse_detail(doc)))
  }
  root <- xml2::xml_name(xml2::xml_root(doc))
  if (is.na(schema_root_kind(root))) {
    return(child_parse_failure("UNSUPPORTED_ROOT", root))
  }
  child_parse_failure(NA_character_)
}

# A child sniffed as a feed but rejected by `parse_feed()` as an unsupported
# dialect (a `<feed>` in a non-Atom namespace). Recorded under the distinct
# `"feed"` problem category so Layer F maps it to UNSUPPORTED_FEED, separate
# from a generic unparseable child; supported feeds parse into rows and never
# reach here.
index_unsupported_feed_child <- function(acc, final_url, child_depth, parent) {
  add_index_problem(
    acc,
    "feed",
    final_url,
    sprintf(
      "Child sitemap %s is an unsupported RSS/Atom feed dialect; skipped.",
      final_url
    )
  )
  add_tree_row(
    acc,
    child_depth,
    parent,
    final_url,
    status = "rejected",
    reason = "unsupported-feed"
  )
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
  cache <- acc$fetch_cache
  name <- fetch_cache_name(child_url)
  if (!is.null(cache) && !is.null(cache[[name]])) {
    entry <- cache[[name]]
    rm(list = name, envir = cache)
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
# from the URLs alone (fetch_cache_name()), so the cache the commit loop reads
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
    acc$fetch_cache[[fetch_cache_name(ordered[[k]])]] <- list(
      crec = records[[k]]
    )
  }
  invisible()
}

# R translates binding names to the native encoding before applying its
# 10,000-byte limit. Even a short IRI can exceed it when characters expand
# to <U+XXXX> in the C locale. Keep only short ASCII URLs as literal names.
fetch_cache_name <- function(url) {
  if (
    nchar(url, type = "bytes") <= 4096L &&
      !grepl("[\\x80-\\xff]", url, perl = TRUE, useBytes = TRUE)
  ) {
    return(url)
  }
  paste0("\001oversize:", rlang::hash(enc2utf8(url)))
}

# Warm the concurrent fetch cache for one index node's children. Dispatches
# children in CATALOG order that pass the pre-fetch cycle/depth gate and fall
# within the remaining aggregate sitemap-count budget (reserve-before-dispatch,
# §3), so it never dispatches a child without a count slot. The URL-row budget
# is data-dependent (known only after a leaf parses); the commit loop enforces
# it and leaves any over-warmed body unconsumed (canceled, §5). Keys are the
# requested URLs, matched by `child_fetch_cached()`.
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
  remaining <- limits$max_total_sitemaps - acc$total_sitemaps
  if (!is.finite(remaining)) {
    remaining <- length(locs)
  }
  dispatch <- character(0)
  for (i in seq_along(locs)) {
    if (length(dispatch) >= remaining) {
      break
    }
    if (!is.na(keys[[i]]) && keys[[i]] %in% acc$visited) {
      next
    }
    # A blank or NA loc has no URL to fetch; the commit loop reports it.
    if (is.na(locs[[i]]) || !nzchar(trimws(locs[[i]]))) {
      next
    }
    dispatch <- c(dispatch, locs[[i]])
  }
  fetch_batch_into_cache(
    dispatch,
    acc$max_active,
    user_agent,
    net_limits,
    policy,
    acc
  )
}

# Fetch one child sitemap and parse it, recording its source metadata and any
# fetch/HTTP/parse failure as a problem + rejected tree row. Returns
# `list(crec, cparsed)` on success, or `NULL` when the child was skipped (the
# caller advances to the next child). The caller records the requested URL
# when it has a host. Record the final URL too, for later cycle checks.
fetch_and_parse_child <- function(
  child_url,
  child_depth,
  parent_url,
  user_agent,
  net_limits,
  policy,
  acc
) {
  crec <- child_fetch_cached(child_url, user_agent, net_limits, policy, acc)
  # A URL ssrfr could not read is a `sitemapr_ssrf_blocked` condition too, but
  # not a refusal: it is unfetchable (fetch_policy_refusal()).
  if (fetch_policy_refusal(crec)) {
    index_blocked_child(acc, crec, child_url, child_depth, parent_url)
    return(NULL)
  }
  if (inherits(crec, "condition")) {
    index_unfetchable_child(
      acc,
      child_url,
      child_depth,
      parent_url,
      code = fetch_failure_code(crec)
    )
    return(NULL)
  }
  acc$sources[[length(acc$sources) + 1L]] <- crec
  acc$total_sitemaps <- acc$total_sitemaps + 1L
  final_key <- index_loc_key(crec$final_url, hostless = character(0))
  acc$visited <- c(acc$visited, final_key)

  if (!is.na(crec$error_class)) {
    index_http_error_child(acc, crec, child_depth, parent_url)
    return(NULL)
  }

  # Batched validation reports these conditions on the submitted URL, before
  # redirects. Keep the condition for validate_failure_finding().
  source_failure <- function(e) {
    child_parse_failure(
      source_failure_code(e),
      e,
      subject = index_loc_key(child_url, hostless = child_url)
    )
  }

  # Each parse failure is coded as the same body submitted alone is reported
  # (validate_sitemap_source()); index_unparseable_child() records the code.
  cparsed <- tryCatch(
    parse_dispatch(
      attr(crec, "body"),
      source_sitemap = crec$final_url,
      evidence = acc$evidence
    ),
    sitemapr_unsupported_feed = function(e) "unsupported-feed",
    sitemapr_xml_parse_error = function(e) {
      detail <- xml_parse_detail(e)
      child_parse_failure("UNSUPPORTED_FORMAT", detail, xml_detail = detail)
    },
    sitemapr_unsupported_root = function(e) {
      child_parse_failure("UNSUPPORTED_ROOT", e$root)
    },
    sitemapr_unsupported_format = function(e) {
      child_format_failure(e, attr(crec, "body"))
    },
    sitemapr_decompression_error = function(e) {
      child_parse_failure("UNSUPPORTED_MALFORMED_GZIP", conditionMessage(e))
    },
    sitemapr_body_ceiling = source_failure,
    sitemapr_text_parse_error = source_failure,
    error = function(e) child_parse_failure(NA_character_)
  )
  if (identical(cparsed, "unsupported-feed")) {
    index_unsupported_feed_child(acc, crec$final_url, child_depth, parent_url)
    return(NULL)
  }
  if (inherits(cparsed, "child_parse_failure")) {
    index_unparseable_child(
      acc,
      crec$final_url,
      child_depth,
      parent_url,
      cparsed
    )
    return(NULL)
  }

  list(crec = crec, cparsed = cparsed)
}

add_nested_index_child <- function(
  crec,
  cparsed,
  child_depth,
  parent_url,
  user_agent,
  limits,
  net_limits,
  policy,
  acc,
  gzip
) {
  add_index_event(
    acc,
    "SITEMAP_INDEX_NESTED",
    crec$final_url,
    sprintf(
      "Nested sitemap index at %s; expanded with a warning.",
      crec$final_url
    )
  )
  add_tree_row(
    acc,
    child_depth,
    parent_url,
    crec$final_url,
    page_count = nrow(cparsed$children),
    gzip = gzip,
    status = "accepted"
  )
  index_note_missing_locs(acc, crec, cparsed)
  note_missing_locs(acc, crec$final_url, cparsed$missing_locs)
  expand_index_node(
    crec$final_url,
    cparsed$children,
    child_depth,
    user_agent,
    limits,
    net_limits,
    policy,
    acc
  )
}

# A "row sink" consumes one completed leaf sitemap: it receives that leaf's tidy
# URL rows plus the leaf's fetch record (a `source_metadata` row) each time the
# expander admits a leaf under the aggregate URL budget. The DEFAULT sink keeps
# the rows in the accumulator, so `expand_index()` returns one combined tibble
# exactly as it always has (the "default collection is byte-identical" bar). A
# caller-supplied sink instead consumes each leaf as it lands (e.g. streaming it
# out) and retains nothing, bounding peak retained-row memory to a single leaf.
# The sink is invoked for its side effect only; its return value is ignored.
default_row_sink <- function(acc) {
  function(rows, source) {
    acc$rows[[length(acc$rows) + 1L]] <- rows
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

add_leaf_index_child <- function(
  crec,
  cparsed,
  child_depth,
  parent_url,
  limits,
  acc,
  gzip
) {
  n <- nrow(cparsed$rows)
  # Format is a property of the parsed source, even for an empty feed or
  # one whose rows exceed the budget. The fetch record may say only "gzip".
  if (identical(cparsed$kind, "feed")) {
    acc$feeds[[length(acc$feeds) + 1L]] <- list(
      url = crec$final_url,
      variant = cparsed$variant
    )
  }
  # Stop before emitting rows that would breach the aggregate URL budget: the
  # leaf is left out whole (never partially), so the partial result stays
  # internally consistent, and the leaf is recorded as a rejected tree node.
  if (acc$total_urls + n > limits$max_total_urls) {
    add_index_event(
      acc,
      "INDEX_TOTAL_URLS_EXCEEDED",
      crec$final_url,
      sprintf(
        paste0(
          "Aggregate URL budget reached: %d URL rows gathered, %d more from ",
          "%s would breach max_total_urls = %s; traversal stopped, partial ",
          "result."
        ),
        acc$total_urls,
        n,
        crec$final_url,
        format(limits$max_total_urls)
      )
    )
    acc$stopped <- TRUE
    add_tree_row(
      acc,
      child_depth,
      parent_url,
      crec$final_url,
      page_count = n,
      gzip = gzip,
      status = "rejected",
      reason = "url-budget"
    )
    return(invisible(NULL))
  }
  note_missing_locs(acc, crec$final_url, cparsed$missing_locs)
  # Hand the leaf to the row sink (default: retain in `acc`; streaming: consume
  # and drop). Sink failures propagate BEFORE the budget/tree updates below, so
  # the accumulator is never left half-updated for this leaf.
  acc$sink(cparsed$rows, crec)
  acc$total_urls <- acc$total_urls + n
  add_tree_row(
    acc,
    child_depth,
    parent_url,
    crec$final_url,
    page_count = n,
    gzip = gzip,
    status = "accepted"
  )
}

expand_index_child <- function(
  child_url,
  child_depth,
  parent_url,
  user_agent,
  limits,
  net_limits,
  policy,
  acc
) {
  res <- fetch_and_parse_child(
    child_url,
    child_depth,
    parent_url,
    user_agent,
    net_limits,
    policy,
    acc
  )
  if (is.null(res)) {
    return(invisible(NULL))
  }

  crec <- res$crec
  cparsed <- res$cparsed
  gzip <- identical(as.character(crec$format), "gzip")

  if (identical(cparsed$kind, "sitemapindex")) {
    add_nested_index_child(
      crec,
      cparsed,
      child_depth,
      parent_url,
      user_agent,
      limits,
      net_limits,
      policy,
      acc,
      gzip
    )
    return(invisible(NULL))
  }

  add_leaf_index_child(
    crec,
    cparsed,
    child_depth,
    parent_url,
    limits,
    acc,
    gzip
  )
  invisible(NULL)
}

# Expand one already-parsed sitemapindex node's children into the accumulator,
# recursing into nested indexes. `parent_url` is the index that listed these
# children; `parent_depth` is that index's depth (its children land at
# `parent_depth + 1`). The accumulator `acc` is an environment carrying the
# growing `rows`/`sources`/`problems`/`tree` lists and the `visited` key set.
expand_index_node <- function(
  parent_url,
  children,
  parent_depth,
  user_agent,
  limits,
  net_limits,
  policy,
  acc
) {
  capped <- dedup_and_cap_children(children$loc, parent_url, limits, acc)
  locs <- capped$locs
  keys <- capped$keys

  child_depth <- parent_depth + 1L

  # Opt-in bounded concurrency: warm this node's child bodies concurrently
  # (§2/§3) before the deterministic commit loop below consumes them in catalog
  # order. Inert (byte-identical to sequential) when `max_active <= 1`.
  if (acc$max_active > 1L) {
    prefetch_index_children(
      locs,
      keys,
      child_depth,
      user_agent,
      limits,
      net_limits,
      policy,
      acc
    )
  }

  for (i in seq_along(locs)) {
    if (index_budget_stop(acc, parent_url, limits)) {
      break
    }
    child_url <- locs[[i]]
    key <- keys[[i]]
    # A blank or NA loc is a missing one (SITE-brphivwe). It is reported before
    # the cycle and depth gates, so its key never enters `acc$visited` (every
    # such loc keys alike, and a second one would read as a cycle), and it never
    # reaches the fetch-cache lookup, which cannot take an empty name.
    if (is.na(child_url) || !nzchar(trimws(child_url))) {
      index_unfetchable_child(acc, NA_character_, child_depth, parent_url)
      next
    }

    reason <- index_child_reject(child_url, key, child_depth, limits, acc)
    if (!is.na(reason)) {
      add_tree_row(
        acc,
        child_depth,
        parent_url,
        child_url,
        status = "rejected",
        reason = reason
      )
      next
    }

    if (!is.na(key)) {
      acc$visited <- c(acc$visited, key)
    }

    expand_index_child(
      child_url,
      child_depth,
      parent_url,
      user_agent,
      limits,
      net_limits,
      policy,
      acc
    )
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
# cycle.
#
# Returns `list(rows, sources, problems, tree, child_codes, feeds,
# missing_locs, no_loc_indexes)`:
#   rows        tidy URL rows from every reachable leaf (urlset/text/feed), with
#               per-child `source_sitemap` provenance.
#   sources     fetch-metadata records for every fetched child (not the root).
#   problems    index-expansion / fetch / classification events (warnings).
#   tree        one `sitemap_tree` row per visited child node (depth >=
#               depth + 1).
#   child_codes the finding code of a coded problem (`problem` is its row in
#               `problems`; NA for none), the sitemap it is on (`subject`)
#               and what the mapper needs to build it (`detail`); see
#               add_child_code().
#   feeds       final URL and parsed dialect of each recognized feed child.
#   missing_locs `list(url, entries)` for each document below the root with
#               entries that have no usable loc (R/missing-loc.R).
#   no_loc_indexes the indexes with a problem for a child with no loc.
expand_index <- function(
  root_url,
  root_children,
  depth = 0L,
  user_agent = default_user_agent(),
  limits = index_limits(),
  net_limits = fetch_limits(),
  policy = request_policy(),
  visited = NULL,
  sink = NULL,
  throttle_state = NULL,
  max_active = policy_max_active(policy),
  evidence = NULL
) {
  # Entry points pin first; this is the backstop for one that forgets.
  policy <- request_policy_pin(policy, root_url)
  acc <- new.env(parent = emptyenv())
  acc$evidence <- evidence
  acc$rows <- list()
  acc$sources <- list()
  acc$problems <- list()
  acc$child_codes <- list()
  acc$feeds <- list()
  acc$missing_loc_docs <- list()
  acc$missing_locs <- list()
  acc$no_loc_indexes <- character(0)
  acc$tree <- list()
  acc$root_depth <- depth
  acc$visited <- if (is.null(visited)) {
    index_loc_key(root_url, hostless = character(0))
  } else {
    visited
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

  expand_index_node(
    root_url,
    root_children,
    depth,
    user_agent,
    limits,
    net_limits,
    policy,
    acc
  )

  rows <- if (length(acc$rows) > 0L) {
    do.call(rbind, acc$rows)
  } else {
    empty_sitemap_rows()
  }
  sources <- if (length(acc$sources) > 0L) {
    do.call(rbind, acc$sources)
  } else {
    NULL
  }
  tree <- if (length(acc$tree) > 0L) {
    do.call(rbind, acc$tree)
  } else {
    empty_sitemap_tree()
  }

  # Last, so that `child_codes` still names the row it was recorded for.
  no_loc <- lapply(acc$missing_locs, function(d) {
    expanded_missing_loc_problems(d$entries, d$url, acc$no_loc_indexes)
  })

  list(
    rows = rows,
    sources = sources,
    problems = combine_problems(c(acc$problems, no_loc)),
    tree = tree,
    child_codes = if (length(acc$child_codes) > 0L) {
      do.call(rbind, acc$child_codes)
    } else {
      empty_child_codes()
    },
    feeds = acc$feeds,
    missing_locs = acc$missing_locs,
    no_loc_indexes = acc$no_loc_indexes
  )
}
