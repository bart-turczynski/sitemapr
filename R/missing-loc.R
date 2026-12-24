# Sitemap entries with no usable `<loc>` (PROTOCOL_LOC_MISSING), or with a
# second one (PROTOCOL_LOC_MULTIPLE).
#
# Internal only. The parser lists them once per XML document, while it still
# has the tree (`missing_locs()`), so read, validation, audit and probe all
# report the same entries. Three kinds count:
#   - a core entry (R/parse-xml.R) whose core `<loc>` is absent or blank. A
#     `<url>` stays a row without a URL, a `<sitemap>` has no child to fetch;
#   - a direct `<url>` or `<sitemap>` child outside the root's namespace and
#     the 0.9 one. It is no core entry, so it gives no row at all;
#   - a core entry with a second `<loc>` for another URL. Only the first is
#     read, so the other address is lost (#78).
# Feeds and text sitemaps have no `<loc>`, so they never appear here.
#
# Columns, one row per such entry in document order:
#   tag       "url" or "sitemap"
#   entry     position among the core entries, as `#entry:<n>` and
#             `#index-child:<n>` count them; NA for one outside the namespace
#   position  position among all children of that name
#   ns        the entry's own namespace URI, NA for a core entry
#   loc       the core loc as parsed, NA outside the namespace
#   lost      the address of a second `<loc>`, NA for the first two kinds
missing_loc_rows <- function(
  tag = character(0),
  entry = NA_integer_,
  position = integer(0),
  ns = NA_character_,
  loc = NA_character_,
  lost = NA_character_
) {
  n <- length(position)
  data.frame(
    tag = rep_len(tag, n),
    entry = rep_len(entry, n),
    position = position,
    ns = rep_len(ns, n),
    loc = rep_len(loc, n),
    lost = rep_len(lost, n)
  )
}

# For each core entry, the first address in it for another URL than its `loc`,
# the one that is read; NA where there is none or `loc` is missing itself.
lost_locs <- function(root, tag, loc) {
  out <- rep(NA_character_, length(loc))
  entries <- xpath_child_core(tag)
  locs <- sub("./", "", xpath_child_core("loc"), fixed = TRUE)
  locs <- sprintf("%s/%s", entries, locs)
  total <- xml2::xml_find_num(root, sprintf("count(%s)", locs))
  if (total <= sum(!is.na(loc))) {
    return(out)
  }
  counts <- xml2::xml_find_num(
    xml2::xml_find_all(root, entries),
    sprintf("count(%s)", xpath_child_core("loc")),
    ns = character()
  )
  text <- trim_space(xml2::xml_text(xml2::xml_find_all(root, locs)))
  owner <- rep(seq_along(loc), counts)
  read <- loc[owner]
  other <- which(nzchar(read) & nzchar(text) & text != read)
  other <- other[!same_loc(read[other], text[other])]
  other <- other[!duplicated(owner[other])]
  out[owner[other]] <- text[other]
  out
}

# TRUE where `a` and `b` are two spellings of one absolute URL, by the key that
# PROTOCOL_URL_EQUIVALENT uses. A pair with a URL of over 512 characters, or
# with white space, a non-ASCII character, a dot segment or two `@` in it, is
# never parsed and counts as two: rurl's time grows with the square of those,
# and this runs whenever a sitemap is read.
same_loc <- function(a, b) {
  same <- logical(length(a))
  slow <- "[^\\x21-\\x7e]|@.*@|[/\\\\](\\.|%2e){1,2}([/\\\\?#]|$)"
  plain <- function(x) {
    nchar(x) <= 512L &
      loc_absoluteness(x) == "http(s)" &
      !grepl(slow, x, ignore.case = TRUE, perl = TRUE)
  }
  absolute <- which(plain(a) & plain(b))
  if (length(absolute) == 0L) {
    return(same)
  }
  parsed <- parse_url_adapter(
    c(a[absolute], b[absolute]),
    compare_passwords = TRUE
  )
  key <- build_loc_key(parsed)
  key[is.na(parsed$host) | !nzchar(as.character(parsed$host))] <- NA
  first <- seq_along(absolute)
  second <- first + length(absolute)
  group <- parsed$password_group
  same[absolute] <- !is.na(key[first]) &
    key[first] == key[second] &
    group[first] == group[second]
  same & !is.na(same)
}

# `loc` holds the trimmed core loc of every core entry, in document order.
missing_locs <- function(root, tag, loc) {
  lost <- lost_locs(root, tag, loc)
  bad <- which(is.na(loc) | !nzchar(loc) | !is.na(lost))
  total <- xml2::xml_find_num(
    root,
    sprintf("count(./*[local-name()='%s'])", tag)
  )
  if (total == length(loc)) {
    return(missing_loc_rows(tag, bad, bad, loc = loc[bad], lost = lost[bad]))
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
    missing_loc_rows(tag, bad, core[bad], loc = loc[bad], lost = lost[bad]),
    missing_loc_rows(tag, position = outside, ns = ns[outside])
  )
  out[order(out$position), , drop = FALSE]
}

missing_loc_message <- function(x) {
  index <- x$tag == "sitemap"
  name <- ifelse(index, "Index entry", "Entry")
  out <- ifelse(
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
      name,
      x$entry,
      ifelse(index, "skipped", "kept without a URL")
    )
  )
  twice <- !is.na(x$lost)
  out[twice] <- sprintf(
    "%s %d has more than one <loc>; only the first is read, not '%s'.",
    name[twice],
    x$entry[twice],
    shown_value(x$lost[twice], 2048L)
  )
  out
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

# One row per entry. The call caps the codes.
# An archive passes the member's own ref as `member_ref`: a ref takes one
# fragment, and an entry number means nothing without its member.
missing_loc_findings <- function(x, base, member_ref = NULL) {
  n <- NROW(x)
  if (n == 0L) {
    return(empty_findings())
  }
  type <- ifelse(is.na(x$entry), "field", "entry")
  element <- ifelse(is.na(x$entry), sprintf("{%s}%s", x$ns, x$tag), x$lost)
  build_findings(
    layer = "protocol",
    code = ifelse(
      is.na(x$lost),
      "PROTOCOL_LOC_MISSING",
      "PROTOCOL_LOC_MULTIPLE"
    ),
    severity = "error",
    subject_type = if (is.null(member_ref)) type else "archive-member",
    subject_ref = if (is.null(member_ref)) {
      missing_loc_refs(x, base)
    } else {
      member_ref
    },
    message = missing_loc_message(x),
    excerpt = element
  )
}

# The findings of every document an index expansion read (`ex$missing_locs`).
index_missing_loc_findings <- function(documents) {
  bind_findings(lapply(documents, function(d) {
    missing_loc_findings(d$entries, sitemap_subject_ref(d$url))
  }))
}

# One part per XML archive member (the extractor's `missing_locs`).
archive_missing_loc_parts <- function(members, base) {
  lapply(members, function(m) {
    ref <- paste0("#archive-member:", ref_encode_payload(m$member))
    missing_loc_findings(m$entries, base, protocol_ref_fragment(base, ref))
  })
}

# The same entries as parse problems, one row each. A document lists as many of
# each kind as a report does rows of one code (`findings_per_code_cap()`), then
# one row per kind counts the rest.
missing_loc_problems <- function(x, base) {
  n <- NROW(x)
  if (n == 0L) {
    return(empty_problems())
  }
  kind <- ifelse(is.na(x$lost), "no usable <loc>", "more than one <loc>")
  keep <- findings_code_rank(kind) <= findings_per_code_cap()
  shown <- x[keep, , drop = FALSE]
  listed <- parse_problems(
    severity = rep("warning", nrow(shown)),
    category = rep("protocol", nrow(shown)),
    subject_ref = missing_loc_refs(shown, base),
    message = missing_loc_message(shown)
  )
  if (all(keep)) {
    return(listed)
  }
  more <- table(kind[!keep])
  rest <- parse_problems(
    severity = rep("warning", length(more)),
    category = rep("protocol", length(more)),
    subject_ref = rep(base, length(more)),
    message = sprintf(
      "%d more <%s> entries have %s.",
      as.integer(more),
      x$tag[1L],
      names(more)
    )
  )
  rbind(listed, rest)
}

# For an expanded index. Its core entries with no loc already have a problem,
# which names the index (index_missing_loc_child()), unless the expansion
# stopped at a limit before it reached one. `reported` lists those indexes.
expanded_missing_loc_problems <- function(x, base, reported) {
  reported <- !is.na(x$entry) &
    is.na(x$lost) &
    x$tag == "sitemap" &
    base %in% reported
  missing_loc_problems(x[!reported, , drop = FALSE], base)
}

# ---- evidence for the report -------------------------------------------------
#
# The codes above, which the `loc_check` attribute speaks for.
loc_check_codes <- c("PROTOCOL_LOC_MISSING", "PROTOCOL_LOC_MULTIPLE")

# Whether a run looked for missing locs in every sitemap that can have one.
# TRUE: in each. FALSE: some sitemap was not read. NA: only text sitemaps or
# feeds were. Kept in the run manifest, since a clean document leaves no
# finding, and another document's rows do not prove this one's.

record_loc_check <- function(sink, covered) {
  if (!is.null(sink)) {
    sink$loc_check <- c(sink$loc_check, covered)
  }
  invisible(NULL)
}

# An expansion that rejected a child, or stopped at a cap, left one unread. A
# cycle did not: that sitemap has a tree row of its own, or is the root.
record_index_loc_check <- function(sink, ex) {
  read <- c("accepted", "nested", "cycle")
  if (!all(outcome_field(ex$outcomes, "kind") %in% read)) {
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
