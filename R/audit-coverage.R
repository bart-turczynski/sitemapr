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
      audit_chain_known(
        s$redirect_chain[[i]],
        s$requested_url[i],
        s$final_url[i]
      )
    },
    logical(1)
  ))
}

# Whether a redirect chain leads from the URL that was asked for to the last.
audit_chain_known <- function(chain, requested, final) {
  is.character(chain) &&
    length(chain) > 0L &&
    isTRUE(all(nzchar(chain, keepNA = TRUE))) &&
    chain[1L] == requested &&
    chain[length(chain)] == final
}

# Whether a source could not be read. Each failure is `fatal` but one: too many
# redirects. That code also tells of a sitemap that was reached, which then has
# a fetch record, or a row of the tree that says that it was read already.
audit_source_failed <- function(findings, sources, tree) {
  reached <- c(
    sources$requested_url,
    tree$sitemap_url[which(tree$reason == "already-read")]
  )
  unreached <- findings$code == "FETCH_REDIRECT_LIMIT" &
    !findings$subject_ref %in% reached
  any(findings$severity == "fatal" | unreached, na.rm = TRUE)
}

# A rule outcome alone cannot prove a complete URL projection. Check both
# captures as a whole, including visits that contributed no retained rows. The
# first thing that is wrong gives the state.
audit_capture_coverage <- function(x) {
  if (audit_hit_limit(x)) {
    return("truncated")
  }
  if (!is.null(attr(x$urls, "streamed_row_count", exact = TRUE))) {
    return("streamed")
  }
  if (audit_lost_source(x)) {
    return("failed")
  }
  if (audit_repeats_source(x)) {
    return("ambiguous")
  }
  if (audit_lost_rows(x)) {
    return("incomplete")
  }
  proof <- attr(x, "url_coverage", exact = TRUE)
  unproven <- audit_unproven(x, proof)
  if (is.null(unproven)) audit_tree_coverage(x, proof$documents) else unproven
}

audit_hit_limit <- function(x) {
  limits <- c(
    index_budget_codes,
    "INDEX_CHILD_COUNT_EXCEEDED",
    "INDEX_DEPTH_EXCEEDED"
  )
  any(x$findings$code %in% limits) ||
    any(
      x$tree$reason %in% c("sitemap-budget", "url-budget", "depth-exceeded")
    )
}

audit_lost_source <- function(x) {
  s <- x$sources
  any(x$tree$status == "rejected", na.rm = TRUE) ||
    !all(is.na(s$error_class)) ||
    audit_source_failed(x$findings, s, x$tree) ||
    any(s$status < 200L | s$status >= 300L, na.rm = TRUE)
}

audit_repeats_source <- function(x) {
  anyDuplicated(x$sources$requested_url) ||
    anyDuplicated(x$sources$final_url) ||
    anyDuplicated(first_visits(x$tree)$sitemap_url)
}

# The tree without the rows of sitemaps that were read already. Whether one of
# them has the address of the first visit depends on which came first, and none
# has a page count.
first_visits <- function(tree) {
  tree[is.na(tree$reason) | tree$reason != "already-read", ]
}

# An `info` problem is a note on the requests (R/held-back.R).
audit_lost_rows <- function(x) {
  length(setdiff(x$problems$severity, "info")) > 0L ||
    any(x$sources$status == 206L, na.rm = TRUE) ||
    anyNA(x$urls$loc) ||
    !all(nzchar(x$urls$loc))
}

# The state when the checks and the discovery of an audit don't prove that each
# source was found and went through every check, NULL when they do. `proof` is
# the audit's attribute `url_coverage`.
audit_unproven <- function(x, proof) {
  checks <- findings_source_checks(
    x$findings,
    findings_first_ruleset(x$findings)
  )
  if (!audit_has_checks(checks) || !nrow(x$sources)) {
    return("unknown")
  }
  if ("blocked" %in% checks$state) {
    return("incomplete")
  }
  if (!audit_checks_observed(checks, x$sources$final_url) || !is.list(proof)) {
    return("unknown")
  }
  audit_undiscovered(x$tree, proof$discovery)
}

# The state when the discovery stopped at a limit or read only a part, or when
# the tree has sitemaps that it found and it is not known to be complete. NULL
# when neither holds.
audit_undiscovered <- function(tree, discovery) {
  if (isTRUE(discovery %in% c("at-limit", "partial"))) {
    return("incomplete")
  }
  discovered <- any(tree$depth == 0L, na.rm = TRUE)
  if (discovered && !identical(discovery, "complete")) {
    return("unknown")
  }
  NULL
}

audit_has_checks <- function(checks) {
  is.data.frame(checks) &&
    all(c("source", "code", "state", "complete") %in% names(checks)) &&
    nrow(checks) > 0L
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

# The state of an audit whose checks and discovery are complete: whether its
# sources, tree, documents and rows fit together and nothing is missing.
audit_tree_coverage <- function(x, docs) {
  s <- x$sources
  if (!audit_addresses_known(x)) {
    return("ambiguous")
  }
  if (!audit_tree_read(s, x$tree) || !audit_documents_known(docs, s)) {
    return("unknown")
  }
  if (!isTRUE(all(docs$complete))) {
    return("incomplete")
  }
  index <- s$final_url[s$format == "xml-sitemapindex"]
  leaves <- s$final_url[s$format == "xml-urlset"]
  if (!audit_tree_joins(x, index, leaves)) {
    return("ambiguous")
  }
  audit_count_coverage(x, docs, index, leaves)
}

audit_addresses_known <- function(x) {
  s <- x$sources
  ids <- c(
    s$requested_url,
    s$final_url,
    x$tree$sitemap_url,
    x$urls$source_sitemap
  )
  !anyNA(ids) && all(nzchar(ids)) && audit_redirects_known(s)
}

# Whether each source is an XML document that was read as a whole. Text children
# can lose undecodable lines without a traversal problem. The outer gzip format
# likewise cannot establish the inner document type.
audit_tree_read <- function(s, tree) {
  nrow(tree) > 0L &&
    isTRUE(all(s$status == 200L)) &&
    isTRUE(all(tree$status == "accepted")) &&
    !anyNA(tree$provenance) &&
    !anyNA(first_visits(tree)$page_count) &&
    all(s$format %in% c("xml-sitemapindex", "xml-urlset"))
}

# Whether `docs`, the records of audit_record_locations(), has one for each
# source.
audit_documents_known <- function(docs, s) {
  is.data.frame(docs) &&
    all(c("source", "complete", "entries") %in% names(docs)) &&
    !anyDuplicated(docs$source) &&
    setequal(docs$source, s$final_url) &&
    !anyNA(docs$entries)
}

# Whether the tree is one level of indexes and their children, whose names lead
# to the sources and to the rows. Index children are keyed by final URL.
# Discovery roots name the candidate instead, so a redirected discovery root
# cannot be joined this way.
audit_tree_joins <- function(x, index, leaves) {
  tree <- x$tree
  child <- tree$depth == 1L
  nrow(first_visits(tree)) == nrow(tree) &&
    all(tree$depth %in% 0:1) &&
    audit_children_join(tree, child, index, leaves) &&
    audit_roots_join(tree, !child) &&
    all(tree$sitemap_url %in% x$sources$final_url) &&
    all(x$urls$source_sitemap %in% leaves)
}

# `child` and `root` say which rows of the tree they are about.
audit_children_join <- function(tree, child, index, leaves) {
  all(tree$provenance[child] == "child-of-index") &&
    all(is.na(tree$reason[child])) &&
    setequal(tree$parent_sitemap[child], index) &&
    all(tree$sitemap_url[child] %in% leaves)
}

audit_roots_join <- function(tree, root) {
  all(tree$provenance[root] %in% c("robots", "guessed-path", "seed")) &&
    all(is.na(tree$parent_sitemap[root]))
}

# Whether the rows that were kept, the counts in the tree and the entries of the
# documents agree. Direct submissions have no tree row unless expanded. Only
# their index parents can safely be absent from the counts.
audit_count_coverage <- function(x, docs, index, leaves) {
  tree <- x$tree
  counts <- tree$page_count[match(leaves, tree$sitemap_url)]
  if (anyNA(counts)) {
    return("unknown")
  }
  parent <- tree$parent_sitemap[tree$depth == 1L]
  retained <- tabulate(match(x$urls$source_sitemap, leaves), length(leaves))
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
  out[byte_order(out$source_sitemap, out$loc), ]
}
