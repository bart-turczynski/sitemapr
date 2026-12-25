audit_check_coverage_flag <- function(coverage) {
  if (!rlang::is_bool(coverage)) {
    rlang::abort(
      "`coverage` must be TRUE or FALSE.",
      class = "sitemapr_bad_input"
    )
  }
}

# Check the original tree before projection hides skipped wrappers or extra
# locations. Count only direct candidates of the expected kind. A namespace
# mismatch prevents confirmation but never contributes a row or a fetch.
audit_record_locations <- function(evidence, xml, source) {
  if (is.null(evidence) || is.null(xml$doc)) {
    return(invisible(NULL))
  }
  tag <- if (identical(xml$kind, "sitemapindex")) "sitemap" else "url"
  entry <- xpath_child_core(tag)
  candidates <- sprintf("count(./*[local-name()='%s'])", tag)
  loc <- xpath_child_core("loc")
  bad <- sprintf("%s[count(%s) != 1 or %s/*]", entry, loc, loc)
  root <- xml2::xml_root(xml$doc)
  entries <- length(xml2::xml_find_all(root, entry))
  record <- data.frame(
    source = source,
    entries = entries,
    complete = entries == xml2::xml_find_num(root, candidates) &&
      length(xml2::xml_find_all(root, bad)) == 0L
  )
  evidence$documents[[length(evidence$documents) + 1L]] <- record
  invisible(NULL)
}

audit_redirects_known <- function(s) {
  all(vapply(
    seq_len(nrow(s)),
    function(i) {
      chain <- s$redirect_chain[[i]]
      is.character(chain) &&
        length(chain) > 0L &&
        !anyNA(chain) &&
        all(nzchar(chain)) &&
        chain[1L] == s$requested_url[i] &&
        chain[length(chain)] == s$final_url[i]
    },
    logical(1)
  ))
}

# Whether a source could not be read. Each failure is `fatal` but one: too many
# redirects. That code also tells of a sitemap that was reached, which then has
# a fetch record.
audit_source_failed <- function(findings, sources) {
  unreached <- findings$code == "FETCH_REDIRECT_LIMIT" &
    !findings$subject_ref %in% sources$requested_url
  any(findings$severity == "fatal" | unreached, na.rm = TRUE)
}

# A rule outcome alone cannot prove a complete URL projection. Check both
# captures as a whole, including visits that contributed no retained rows.
audit_capture_coverage <- function(x) {
  s <- x$sources
  tree <- x$tree
  checks <- findings_source_checks(x$findings)
  proof <- attr(x, "url_coverage", exact = TRUE)
  limits <- c(
    index_budget_codes,
    "INDEX_CHILD_COUNT_EXCEEDED",
    "INDEX_DEPTH_EXCEEDED"
  )
  if (
    any(x$findings$code %in% limits) ||
      any(tree$reason %in% c("url-budget", "depth-exceeded"))
  ) {
    return("truncated")
  }
  if (!is.null(attr(x$urls, "streamed_row_count", exact = TRUE))) {
    return("streamed")
  }
  if (
    any(tree$status == "rejected", na.rm = TRUE) ||
      !all(is.na(s$error_class)) ||
      audit_source_failed(x$findings, s) ||
      any(s$status < 200L | s$status >= 300L, na.rm = TRUE)
  ) {
    return("failed")
  }
  if (
    anyDuplicated(s$requested_url) ||
      anyDuplicated(s$final_url) ||
      anyDuplicated(tree$sitemap_url)
  ) {
    return("ambiguous")
  }
  if (
    nrow(x$problems) ||
      any(s$status == 206L, na.rm = TRUE) ||
      anyNA(x$urls$loc) ||
      !all(nzchar(x$urls$loc))
  ) {
    return("incomplete")
  }
  if (
    !is.data.frame(checks) ||
      !all(c("source", "code", "state", "complete") %in% names(checks)) ||
      !nrow(checks) ||
      !nrow(s)
  ) {
    return("unknown")
  }
  if ("blocked" %in% checks$state) {
    return("incomplete")
  }
  if (!audit_checks_observed(checks, s$final_url)) {
    return("unknown")
  }
  if (!is.list(proof)) {
    return("unknown")
  }
  if (isTRUE(proof$discovery %in% c("at-limit", "partial"))) {
    return("incomplete")
  }
  if (
    any(tree$depth == 0L, na.rm = TRUE) &&
      !identical(proof$discovery, "complete")
  ) {
    return("unknown")
  }
  audit_tree_coverage(x, proof$documents)
}

# Require a full set per final URL, even for an empty child.
audit_checks_observed <- function(checks, urls) {
  source <- match(checks$source, urls)
  rule <- match(checks$code, source_check_codes)
  pair <- (source - 1L) * length(source_check_codes) + rule
  observed <- checks$state %in% c("passed", "fired", "not-applicable")
  is.logical(checks$complete) &&
    length(pair) == length(urls) * length(source_check_codes) &&
    !anyNA(pair) &&
    !anyDuplicated(pair) &&
    isTRUE(all(observed & checks$complete))
}

# Index children are keyed by final URL. Discovery roots name the candidate
# instead, so a redirected discovery root cannot be joined this way. Direct
# submissions have no tree row unless expanded. Only their index parents can
# safely be absent from the count table.
audit_tree_coverage <- function(x, docs) {
  s <- x$sources
  tree <- x$tree
  urls <- x$urls
  ids <- c(s$requested_url, s$final_url, tree$sitemap_url, urls$source_sitemap)
  if (anyNA(ids) || !all(nzchar(ids)) || !audit_redirects_known(s)) {
    return("ambiguous")
  }
  if (
    !nrow(tree) ||
      !isTRUE(all(s$status == 200L)) ||
      !isTRUE(all(tree$status == "accepted")) ||
      anyNA(tree$page_count) ||
      anyNA(tree$provenance)
  ) {
    return("unknown")
  }
  # Text children can lose undecodable lines without a traversal problem.
  # The outer gzip format likewise cannot establish the inner document type.
  if (!all(s$format %in% c("xml-sitemapindex", "xml-urlset"))) {
    return("unknown")
  }
  if (
    !is.data.frame(docs) ||
      !all(c("source", "complete", "entries") %in% names(docs)) ||
      anyDuplicated(docs$source) ||
      !setequal(docs$source, s$final_url) ||
      anyNA(docs$entries)
  ) {
    return("unknown")
  }
  if (!isTRUE(all(docs$complete))) {
    return("incomplete")
  }
  index <- s$final_url[s$format == "xml-sitemapindex"]
  leaves <- s$final_url[s$format == "xml-urlset"]
  child <- tree$depth == 1L
  parent <- tree$parent_sitemap[child]
  if (
    !all(tree$depth %in% 0:1) ||
      !all(tree$provenance[child] == "child-of-index") ||
      !all(is.na(tree$reason[child])) ||
      !all(tree$provenance[!child] %in% c("robots", "guessed-path", "seed")) ||
      !all(is.na(tree$parent_sitemap[!child])) ||
      !setequal(parent, index) ||
      !all(tree$sitemap_url[child] %in% leaves) ||
      !all(tree$sitemap_url %in% s$final_url) ||
      !all(urls$source_sitemap %in% leaves)
  ) {
    return("ambiguous")
  }
  counts <- tree$page_count[match(leaves, tree$sitemap_url)]
  if (anyNA(counts)) {
    return("unknown")
  }
  retained <- tabulate(match(urls$source_sitemap, leaves), length(leaves))
  children <- tabulate(match(parent, index), length(index))
  if (
    any(counts != retained) ||
      any(docs$entries[match(index, docs$source)] != children) ||
      any(docs$entries[match(tree$sitemap_url, docs$source)] != tree$page_count)
  ) {
    return("incomplete")
  }
  "complete"
}

audit_same_lineage <- function(old, new) {
  same <- function(a, b, key, fields) {
    if (!setequal(a[[key]], b[[key]])) {
      return(FALSE)
    }
    i <- match(a[[key]], b[[key]])
    all(vapply(
      fields,
      function(nm) {
        identical(a[[nm]], b[[nm]][i])
      },
      logical(1)
    ))
  }
  same(
    old$sources,
    new$sources,
    "requested_url",
    c("final_url", "redirect_chain", "format")
  ) &&
    same(
      old$tree,
      new$tree,
      "sitemap_url",
      c("parent_sitemap", "depth", "provenance")
    )
}

audit_diff_coverage <- function(old, new) {
  before <- audit_capture_coverage(old)
  after <- audit_capture_coverage(new)
  comparison <- if (before != "complete" || after != "complete") {
    "unobserved"
  } else if (audit_same_lineage(old, new)) {
    "comparable"
  } else {
    "ambiguous"
  }
  tibble::tibble(old = before, new = after, comparison = comparison)
}

# Count exact (source, loc) pairs without parsing or joining URL text. Integer
# keys keep literal delimiters and NA distinct. Never pair duplicate rows by
# position, or let another child's copy cancel a deficit.
audit_missing_urls <- function(old, new, coverage) {
  sources <- c(old$source_sitemap, new$source_sitemap)
  locs <- c(old$loc, new$loc)
  key <- paste(match(sources, sources), match(locs, locs))
  first <- which(!duplicated(key))
  group <- match(key, key[first])
  before <- seq_len(nrow(old))
  n <- length(first)
  a <- tabulate(group[before], n)
  b <- tabulate(group[nrow(old) + seq_len(nrow(new))], n)
  lost <- which(a > b)
  i <- first[lost]
  status <- rep("unobserved", length(i))
  if (coverage$comparison == "comparable") {
    status[] <- "confirmed_absent"
    status[locs[i] %in% new$loc] <- "absent_from_source"
    status[b[lost] > 0L] <- "fewer_occurrences"
  }
  out <- tibble::tibble(
    source_sitemap = sources[i],
    loc = locs[i],
    old_count = a[lost],
    new_count = b[lost],
    status = status
  )
  out[order(out$source_sitemap, out$loc, method = "radix"), ]
}
