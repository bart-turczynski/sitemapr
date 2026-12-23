# Sitemap entries with no usable `<loc>` (PROTOCOL_LOC_MISSING).
#
# Internal only. The parser lists them once per XML document, while it still
# has the tree (`missing_locs()`), so read, validation, audit and probe all
# report the same entries. Two kinds count:
#   - a core entry (R/parse-xml.R) whose core `<loc>` is absent or blank. A
#     `<url>` stays a row without a URL, a `<sitemap>` has no child to fetch;
#   - a direct `<url>` or `<sitemap>` child outside the root's namespace and
#     the 0.9 one. It is no core entry, so it gives no row at all.
# Feeds and text sitemaps have no `<loc>`, so they never appear here.
#
# Columns, one row per such entry in document order:
#   tag       "url" or "sitemap"
#   entry     position among the core entries, as `#entry:<n>` and
#             `#index-child:<n>` count them; NA for one outside the namespace
#   position  position among all children of that name
#   ns        the entry's own namespace URI, NA for a core entry
#   loc       the core loc as parsed (NA or ""), NA outside the namespace
missing_loc_rows <- function(
  tag = character(0),
  entry = NA_integer_,
  position = integer(0),
  ns = NA_character_,
  loc = NA_character_
) {
  n <- length(position)
  data.frame(
    tag = rep_len(tag, n),
    entry = rep_len(entry, n),
    position = position,
    ns = rep_len(ns, n),
    loc = rep_len(loc, n)
  )
}

# `loc` holds the trimmed core loc of every core entry, in document order.
missing_locs <- function(root, tag, loc) {
  bad <- which(is.na(loc) | !nzchar(loc))
  total <- xml2::xml_find_num(
    root,
    sprintf("count(./*[local-name()='%s'])", tag)
  )
  if (total == length(loc)) {
    return(missing_loc_rows(tag, bad, bad, loc = loc[bad]))
  }
  # Only now look at each entry: compare namespaces as xpath_child_core() does.
  # The default `ns` would merge the namespaces of every node, which is
  # quadratic when each entry declares its own (`<url xmlns="">`).
  nodes <- xml2::xml_find_all(root, sprintf("./*[local-name()='%s']", tag))
  ns <- xml2::xml_find_chr(nodes, "namespace-uri(.)", ns = character())
  own <- xml2::xml_find_chr(root, "namespace-uri(.)")
  is_core <- ns == own | ns == schema_core_namespace
  core <- which(is_core)
  outside <- which(!is_core)
  out <- rbind(
    missing_loc_rows(tag, bad, core[bad], loc = loc[bad]),
    missing_loc_rows(tag, position = outside, ns = ns[outside])
  )
  out[order(out$position), , drop = FALSE]
}

missing_loc_message <- function(x) {
  index <- x$tag == "sitemap"
  ifelse(
    is.na(x$entry),
    sprintf(
      paste0(
        "The <%s> in position %d is outside the sitemap's namespace, so it ",
        "has no usable <loc>; skipped."
      ),
      x$tag,
      x$position
    ),
    sprintf(
      "%s %d has an empty or missing <loc>; %s.",
      ifelse(index, "Index entry", "Entry"),
      x$entry,
      ifelse(index, "skipped", "kept without a URL")
    )
  )
}

# A core entry takes the ref its other findings have. One outside the
# namespace has no entry number, so it is named by its element; its position is
# in the message.
missing_loc_refs <- function(x, base) {
  refs <- protocol_ref_fragment(base, paste0("#field:", x$tag))
  core <- which(!is.na(x$entry))
  child <- core[x$tag[core] == "sitemap"]
  page <- setdiff(core, child)
  refs[page] <- protocol_ref_fragment(base, paste0("#entry:", x$entry[page]))
  refs[child] <- index_child_subject_ref(base, x$entry[child], x$loc[child])
  refs
}

# One PROTOCOL_LOC_MISSING row per entry. `assemble_findings()` caps the code.
# An archive passes the member's own ref as `member_ref`: a ref takes one
# fragment, and an entry number means nothing without its member.
missing_loc_findings <- function(x, base, member_ref = NULL) {
  n <- NROW(x)
  if (n == 0L) {
    return(empty_protocol_findings())
  }
  type <- ifelse(is.na(x$entry), "field", "entry")
  element <- ifelse(is.na(x$entry), sprintf("{%s}%s", x$ns, x$tag), NA)
  protocol_findings(
    code = rep("PROTOCOL_LOC_MISSING", n),
    severity = rep("error", n),
    subject_type = if (is.null(member_ref)) type else rep("archive-member", n),
    subject_ref = if (is.null(member_ref)) {
      missing_loc_refs(x, base)
    } else {
      rep(member_ref, n)
    },
    message = missing_loc_message(x),
    evidence = lapply(element, function(e) finding_evidence(excerpt = e)),
    is_strict_only = rep(FALSE, n)
  )
}

# The findings of every document an index expansion read (`ex$missing_locs`).
index_missing_loc_findings <- function(documents) {
  parts <- lapply(documents, function(d) {
    missing_loc_findings(d$entries, sitemap_subject_ref(d$url))
  })
  do.call(rbind, c(list(empty_protocol_findings()), parts))
}

# One part per XML archive member (the extractor's `missing_locs`).
archive_missing_loc_parts <- function(members, base) {
  lapply(members, function(m) {
    ref <- paste0("#archive-member:", ref_encode_payload(m$member))
    missing_loc_findings(m$entries, base, protocol_ref_fragment(base, ref))
  })
}

# The same entries as parse problems, one row each. A document lists as many as
# a report does rows of one code (`findings_per_code_cap()`), then one row
# counts the rest.
missing_loc_problems <- function(x, base) {
  n <- NROW(x)
  if (n == 0L) {
    return(empty_problems())
  }
  shown <- x[seq_len(min(n, max(0, findings_per_code_cap()))), , drop = FALSE]
  listed <- parse_problems(
    severity = rep("warning", nrow(shown)),
    category = rep("protocol", nrow(shown)),
    subject_ref = missing_loc_refs(shown, base),
    message = missing_loc_message(shown)
  )
  if (nrow(shown) == n) {
    return(listed)
  }
  rest <- parse_problems(
    severity = "warning",
    category = "protocol",
    subject_ref = base,
    message = sprintf(
      "%d more <%s> entries have no usable <loc>.",
      n - nrow(shown),
      x$tag[1L]
    )
  )
  rbind(listed, rest)
}

# For an expanded index. Its core entries with no loc already have a problem,
# which names the index (index_unfetchable_child()), unless the expansion
# stopped at a limit before it reached one. `reported` lists those indexes.
expanded_missing_loc_problems <- function(x, base, reported) {
  reported <- !is.na(x$entry) & x$tag == "sitemap" & base %in% reported
  missing_loc_problems(x[!reported, , drop = FALSE], base)
}

# ---- evidence for the report -------------------------------------------------
#
# Whether a run looked for missing locs in every sitemap that can have one.
# TRUE: in each. FALSE: some sitemap was not read. NA: only text sitemaps or
# feeds were. Carried as the `loc_check` attribute, since a clean document
# leaves no finding, and another document's rows do not prove this one's.

record_loc_check <- function(sink, covered) {
  if (!is.null(sink)) {
    sink$loc_check <- c(sink$loc_check, covered)
  }
  invisible(NULL)
}

# An expansion that rejected a child, or stopped at a cap, left one unread. A
# cycle did not: that sitemap has a tree row of its own, or is the root.
record_index_loc_check <- function(sink, ex, issues) {
  capped <- c(index_budget_codes, "INDEX_CHILD_COUNT_EXCEEDED")
  tree <- ex$tree
  cycle <- !is.na(tree$reason) & tree$reason == "cycle"
  unread <- tree$status != "accepted" & !cycle
  if (any(unread) || any(capped %in% issues$code)) {
    record_loc_check(sink, FALSE)
  }
}

# A local index lists children that are never fetched.
record_local_index_loc_check <- function(sink, children) {
  if (nrow(children) > 0L) {
    record_loc_check(sink, FALSE)
  }
}

# As archive_encoding_covered(), but a sitemap has to be parsed here: one in a
# member the extractor skips, or that failed to parse, was not read.
archive_loc_covered <- function(res) {
  if (
    isFALSE(archive_encoding_covered(res)) ||
      res$unread_sitemap ||
      nrow(res$not_well_formed) > 0L
  ) {
    return(FALSE)
  }
  if (length(res$missing_locs) > 0L) TRUE else NA
}

loc_check_union <- function(covered) {
  if (all(is.na(covered))) NA else all(covered, na.rm = TRUE)
}

# A source that recorded nothing was not read as a sitemap.
source_loc_check <- function(src) {
  covered <- src$layer_sink$loc_check
  if (!is.null(covered)) {
    return(loc_check_union(covered))
  }
  if (identical(src$format, "text")) NA else FALSE
}

findings_loc_check <- function(findings) {
  attr(findings, "loc_check", exact = TRUE)
}
