# A rule outcome alone cannot prove a complete URL projection. Check both
# captures as a whole, including visits that contributed no retained rows.
audit_capture_coverage <- function(x) {
  s <- x$sources
  tree <- x$tree
  checks <- findings_source_checks(x$findings)
  limits <- c(
    index_budget_codes,
    "INDEX_CHILD_COUNT_EXCEEDED",
    "INDEX_DEPTH_EXCEEDED"
  )
  if (
    any(x$findings$code %in% limits) ||
      any(tree$reason %in% c("url-budget", "depth-limit"))
  ) {
    return("truncated")
  }
  if (!is.null(attr(x$urls, "streamed_row_count", exact = TRUE))) {
    return("streamed")
  }
  if (
    any(tree$status == "rejected", na.rm = TRUE) ||
      !all(is.na(s$error_class)) ||
      any(x$findings$severity == "fatal", na.rm = TRUE) ||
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
  audit_tree_coverage(x)
}

# Require a full set per final URL, even for an empty child. A missing
# fetch time affects the date heuristic alone.
audit_checks_observed <- function(checks, urls) {
  source <- match(checks$source, urls)
  rule <- match(checks$code, source_check_codes)
  pair <- (source - 1L) * length(source_check_codes) + rule
  dated <- checks$code == "PROTOCOL_LASTMOD_LOOKS_GENERATED" &
    checks$state == "missing-context"
  observed <- checks$state %in% c("passed", "fired", "not-applicable")
  is.logical(checks$complete) &&
    length(pair) == length(urls) * length(source_check_codes) &&
    !anyNA(pair) &&
    !anyDuplicated(pair) &&
    isTRUE(all((observed & checks$complete) | (dated & !checks$complete)))
}

# Index children are keyed by final URL. Discovery roots name the candidate
# instead, so a redirected discovery root cannot be joined this way. Direct
# submissions have no tree row unless expanded. Only their index parents can
# safely be absent from the count table.
audit_tree_coverage <- function(x) {
  s <- x$sources
  tree <- x$tree
  urls <- x$urls
  ids <- c(s$requested_url, s$final_url, tree$sitemap_url, urls$source_sitemap)
  if (anyNA(ids) || !all(nzchar(ids))) {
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
  roots <- tree$sitemap_url %in% index
  children <- tabulate(match(parent, tree$sitemap_url), nrow(tree))
  if (
    any(counts != retained) ||
      any(tree$page_count[roots] != children[roots])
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
