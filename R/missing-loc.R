# Sitemap entries with no usable `<loc>` (PROTOCOL_LOC_MISSING), or with a
# second one (PROTOCOL_LOC_MULTIPLE).
#
# Internal only. The parser lists them once per XML document, while it still
# has the tree (`missing_locs()`), so read, validation, audit and probe all
# report the same entries. Four kinds count:
#   - a core entry (R/parse-xml.R) whose core `<loc>` is absent or blank. A
#     `<url>` stays a row without a URL, a `<sitemap>` has no child to fetch;
#   - a direct `<url>` or `<sitemap>` child outside the root's namespace and
#     the 0.9 one. It is no core entry, so it gives no row at all;
#   - a core entry with a second `<loc>` for another URL. Only the first is
#     read, so the other address is lost (#78);
#   - elements inside an XML entity, in an entry or directly under the root
#     (`hidden_elements()`, R/parse-entities.R). They are not read (#103). That
#     is a gap and no fault of the sitemap, so it gets a problem and evidence,
#     but no finding. Whether an entry has a `<loc>` is not known then, unless
#     its entity surely holds none. A feed has rows of this kind alone.
#
# Columns, one row per such entry in document order, the last kind at the end:
#   tag       "url" or "sitemap"
#   entry     position among the core entries, as `#entry:<n>` and
#             `#index-child:<n>` count them; NA for one outside the namespace
#   position  position among all children of that name
#   ns        the entry's own namespace URI, NA for a core entry
#   loc       the core loc as parsed, NA outside the namespace
#   lost      the address of a second `<loc>`, NA for the other kinds
#   hidden    the name of the entity, NA for the other kinds. `entry` is NA for
#             one directly under the root, which may hold whole entries
#   hides_loc whether that entity may hold a `<loc>`, or a feed's `<link>`
#   hides_links, hides_date
#             the same for hreflang links and for the date (unread_parts())
missing_loc_rows <- function(
  tag = character(0),
  entry = NA_integer_,
  position = integer(0),
  ns = NA_character_,
  loc = NA_character_,
  lost = NA_character_,
  hidden = NA_character_,
  hides_loc = FALSE,
  hides_links = FALSE,
  hides_date = FALSE
) {
  n <- length(position)
  data.frame(
    tag = rep_len(tag, n),
    entry = rep_len(entry, n),
    position = position,
    ns = rep_len(ns, n),
    loc = rep_len(loc, n),
    lost = rep_len(lost, n),
    hidden = rep_len(hidden, n),
    hides_loc = rep_len(hides_loc, n),
    hides_links = rep_len(hides_links, n),
    hides_date = rep_len(hides_date, n)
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

# The rows for elements inside an entity: in the `holder`s of the entries, as
# whole entries, and in each of the `entries` a query found there. NULL without
# a DTD, as in nearly every sitemap. `address` and `date` are the elements that
# have the two in an entry.
hidden_rows <- function(
  root,
  holder,
  entries,
  tag,
  address = "loc",
  date = "lastmod"
) {
  entities <- document_entities(root)
  if (is.null(entities)) {
    return(NULL)
  }
  whole <- hidden_elements(holder, entities, tag, only = TRUE)
  tags <- c(loc = address, date = date, links = "link")
  part <- hidden_elements(entries, entities, tags)
  rbind(
    missing_loc_rows(
      tag,
      position = rep(NA_integer_, nrow(whole)),
      hidden = whole$entity,
      hides_loc = TRUE,
      hides_date = TRUE
    ),
    missing_loc_rows(
      tag,
      part$owner,
      part$owner,
      hidden = part$entity,
      hides_loc = part$loc,
      hides_links = part$links,
      hides_date = part$date
    )
  )
}

# What the entries of a document may have that was not read, for the checks that
# report something absent (#114): the numbers of those with hreflang `links`
# inside an entity, and whether any has its `date` there. A whole entry inside
# one has no number. It could only matter to the links of an entry with the same
# address. `x` is NULL for a format that has no entities.
unread_parts <- function(x) {
  if (is.null(x)) {
    x <- missing_loc_rows()
  }
  list(
    links = x$entry[which(x$hides_links)],
    date = any(x$hides_date)
  )
}

# The same for several documents whose rows were joined. `sizes` has the number
# of rows of each.
join_unread_parts <- function(documents, sizes) {
  before <- cumsum(c(0, sizes))[seq_along(sizes)]
  parts <- lapply(documents, unread_parts)
  list(
    links = unlist(Map(function(x, by) x$links + by, parts, before)),
    date = any(vapply(parts, `[[`, NA, "date"))
  )
}

# The `alternates` of the rows without those of an entry that may have more, as
# half a set of links says nothing about the page.
whole_alternates <- function(rows, unread) {
  replace(rows$alternates, unread$links, list(NULL))
}

# The rows of a sitemap or an index. `loc` holds the trimmed core loc of every
# core entry, in document order.
missing_locs <- function(root, tag, loc) {
  entries <- xpath_child_core(tag)
  hidden <- hidden_rows(root, root, xml2::xml_find_all(root, entries), tag)
  absent <- is.na(loc) | !nzchar(loc)
  absent[hidden$entry[hidden$hides_loc]] <- FALSE
  rbind(listed_missing_locs(root, tag, loc, absent), hidden)
}

# The rows of every kind but the last.
listed_missing_locs <- function(root, tag, loc, absent) {
  lost <- lost_locs(root, tag, loc)
  bad <- which(absent | !is.na(lost))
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

# The numbers of the core entries of a decoded index that have no usable loc.
no_loc_entries <- function(decoded) {
  x <- decoded$missing_locs
  x$entry[!is.na(x$entry) & is.na(x$lost) & is.na(x$hidden)]
}

# The sitemaps an index lists, for its expansion. `hidden` marks an entry whose
# loc is inside an entity: it names none that can be fetched, and is no entry
# without a loc. One more row stands for entries that are inside one as a whole.
followed_children <- function(decoded) {
  children <- decoded$children
  absent <- which(is.na(children$loc) | !nzchar(children$loc))
  unknown <- setdiff(absent, no_loc_entries(decoded))
  children$hidden <- seq_along(children$loc) %in% unknown
  if (hides_entries(decoded$missing_locs)) {
    children[nrow(children) + 1L, "hidden"] <- TRUE
  }
  children
}

# Whether whole entries of an index are inside an entity.
hides_entries <- function(x) {
  any(!is.na(x$hidden) & is.na(x$entry))
}

hidden_message <- function(x, name) {
  ifelse(
    is.na(x$entry),
    sprintf(
      "<%s> elements inside the XML entity '%s' are not read.",
      x$tag,
      shown_value(x$hidden, 200L)
    ),
    sprintf(
      "%s %d has the XML entity '%s'; elements inside it are not read.",
      name,
      x$entry,
      shown_value(x$hidden, 200L)
    )
  )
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
  inside <- !is.na(x$hidden)
  out[inside] <- hidden_message(x[inside, , drop = FALSE], name[inside])
  out
}

# A core entry takes the ref its other findings have. One outside the
# namespace has no entry number, so it is named by its element; its position is
# in the message. One inside an entity may not even be there.
missing_loc_refs <- function(x, base) {
  refs <- protocol_ref_fragment(base, paste0("#field:", x$tag))
  refs[!is.na(x$hidden)] <- base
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
  x <- x[is.na(x$hidden), , drop = FALSE]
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

# One part per XML archive member that was read.
archive_missing_loc_parts <- function(members, base) {
  read <- members[!vapply(members, function(m) is.null(m$missing_locs), NA)]
  lapply(read, function(m) {
    missing_loc_findings(m$missing_locs, base, archive_member_ref(base, m$ref))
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
  kind[!is.na(x$hidden)] <- "elements inside an XML entity"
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
    is.na(x$hidden) &
    x$tag == "sitemap" &
    base %in% reported
  missing_loc_problems(x[!reported, , drop = FALSE], base)
}
