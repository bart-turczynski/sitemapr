# Entries of a sitemap, an index or a feed with no usable address
# (PROTOCOL_LOC_MISSING), or with a second one (PROTOCOL_LOC_MULTIPLE).
#
# Internal only. The parser lists them once per XML document, while it still
# has the tree (`missing_locs()`, and `feed_missing_locs()` in R/parse-feed.R),
# so read, validation, audit and probe all report the same entries. Four kinds
# count:
#   - an entry that is read, but whose `<loc>`, or `<link>` in a feed, is absent
#     or blank. It stays a row without a URL; a `<sitemap>` has no child to
#     fetch;
#   - an element that looks like an entry and is none (`misplaced()`): outside
#     the namespace, in capitals, or in the wrong place. It gives no row at all;
#   - a core entry (R/parse-xml.R) with a second `<loc>` for another URL. Only
#     the first is read, so the other address is lost (#78);
#   - what is inside an XML entity: elements, in an entry or directly under the
#     root (`hidden_elements()`, R/parse-entities.R), which are not read (#103),
#     or part of an address (`cut_addresses()`), which is then not read either
#     (#152). That is a gap and no fault of the sitemap, so it gets a problem
#     and evidence, but no finding. Whether an entry has an address is not known
#     then, unless its entity surely holds none.
#
# Columns, one row per such entry in document order, the last kind at the end:
#   tag       "url", "sitemap", or in a feed "item", "entry" or "channel"
#   entry     position among the entries that are read, as `#entry:<n>` and
#             `#index-child:<n>` count them; NA for an element that is none
#   position  position among all elements of that name
#   ns        the namespace URI of an element that is no entry, else NA
#   loc       the address as parsed, NA for an element that is no entry
#   lost      the address of a second `<loc>`, NA for the other kinds
#   hidden    the name of the entity, NA for the other kinds. `entry` is NA for
#             one directly under the root, which may hold whole entries
#   within    "loc" or "link" for an entity in an address, else NA
#   name      the tag as the document writes it
#   fault     why an element is no entry, else NA (see misplaced())
#   hides_loc whether that entity may hold an address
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
  within = NA_character_,
  name = tag,
  fault = NA_character_,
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
    within = rep_len(within, n),
    name = rep_len(name, n),
    fault = rep_len(fault, n),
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

# The address of each of `entries`, as trimmed text of the element at `path`; NA
# where there is none, and where some of the text is not read (cut_addresses()).
# `path` uses no prefix (core_child_text()).
entry_addresses <- function(root, entries, path) {
  elements <- xml2::xml_find_first(entries, path, ns = character())
  loc <- trim_space(xml2::xml_text(elements))
  loc[cut_addresses(root, elements)$owner] <- NA_character_
  loc
}

# Which of `elements` refer to an entity whose text is not known, as it is
# external or not declared: the `owner`, and the first such `entity`. The text
# around it would make another address (#152).
cut_addresses <- function(root, elements) {
  entities <- document_entities(root)
  if (is.null(entities)) {
    return(data.frame(owner = integer(), entity = character()))
  }
  # No element has an empty name, so only an entity with unknown content counts.
  hidden_elements(elements, entities, c(unknown = ""), only = TRUE)
}

# The rows for what is inside an entity: in the `holder`s of the entries, as
# whole entries, and in each of the `entries` a query found there. NULL without
# a DTD, as in nearly every sitemap. `address` and `date` are the elements that
# have the two in an entry, and `path` leads to the first. It is NULL for an
# address in an attribute, where the parser takes no such entity.
hidden_rows <- function(
  root,
  holder,
  entries,
  tag,
  address = "loc",
  date = "lastmod",
  path = xpath_child_core("loc")
) {
  entities <- document_entities(root)
  if (is.null(entities)) {
    return(NULL)
  }
  whole <- hidden_elements(holder, entities, tag, only = TRUE)
  tags <- c(loc = address, date = date, links = "link")
  part <- hidden_elements(entries, entities, tags)
  cut <- if (!is.null(path)) {
    cut_addresses(root, xml2::xml_find_first(entries, path, ns = character()))
  }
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
    ),
    missing_loc_rows(
      tag,
      cut$owner,
      cut$owner,
      hidden = cut$entity,
      within = address,
      hides_loc = TRUE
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
  listed_missing_locs(
    tag,
    loc,
    lost_locs(root, tag, loc),
    hidden,
    misplaced_entries(root, tag, length(loc))
  )
}

# The rows of every kind. `off` has the elements that look like entries, by
# misplaced(), or NULL where all of them are.
listed_missing_locs <- function(tag, loc, lost, hidden, off = NULL) {
  absent <- is.na(loc) | !nzchar(loc)
  absent[hidden$entry[hidden$hides_loc]] <- FALSE
  bad <- which(absent | !is.na(lost))
  listed <- function(position) {
    missing_loc_rows(tag, bad, position, loc = loc[bad], lost = lost[bad])
  }
  if (is.null(off)) {
    return(rbind(listed(bad), hidden))
  }
  core <- which(off$fault == "")
  other <- which(!off$fault %in% c("", "foreign"))
  out <- rbind(
    listed(off$position[core[bad]]),
    missing_loc_rows(
      ascii_lower(off$name[other]),
      position = off$position[other],
      ns = off$ns[other],
      name = off$name[other],
      fault = off$fault[other]
    )
  )
  out <- out[order(c(core[bad], other)), , drop = FALSE]
  rbind(out, hidden)
}

# An XPath test for a local name in any case. `name` is one of ours, in lower
# case.
xpath_any_case <- function(name) {
  letters <- paste(letters, collapse = "")
  sprintf(
    "translate(local-name(), '%s', '%s') = '%s'",
    ascii_upper(letters),
    letters,
    name
  )
}

# The elements at `paths` that look like entries, in document order, or NULL
# where they are `n`, all those that were read. Only then is each looked at: its
# `name`, its namespace `ns`, its `position` among those of that name, and its
# `fault`, by `judge(nodes, name, ns)`:
#   ""           none, it is an entry that was read
#   "namespace"  it is outside the namespace of the sitemap or feed
#   "root"       a `<sitemap>` in a `<urlset>`, or a `<url>` in an index
#   "case"       its name has a capital letter
#   "channel"    an RSS `<item>` outside the `<channel>`
#   "foreign"    it belongs to an extension, and is no fault
misplaced <- function(root, paths, n, judge) {
  counts <- xml2::xml_find_num(root, sprintf("count(%s)", paths))
  if (counts == n) {
    return(NULL)
  }
  nodes <- xml2::xml_find_all(root, paths)
  name <- node_strings(nodes, "local-name(.)")
  ns <- node_strings(nodes, "namespace-uri(.)")
  data.frame(
    name = name,
    ns = ns,
    position = stats::ave(seq_along(name), name, FUN = seq_along),
    fault = judge(nodes, name, ns)
  )
}

# The default `ns` would merge the namespaces of every node, which is quadratic
# when each entry declares its own (`<url xmlns="">`).
node_strings <- function(nodes, xpath) {
  xml2::xml_find_chr(nodes, xpath, ns = character())
}

# The `<url>`s and `<sitemap>`s of a sitemap or an index, whose core entries are
# `tag`s. Namespaces are compared as xpath_child_core() does.
misplaced_entries <- function(root, tag, n) {
  own <- xml2::xml_find_chr(root, "namespace-uri(.)")
  either <- paste(xpath_any_case(c("url", "sitemap")), collapse = " or ")
  misplaced(root, sprintf("./*[%s]", either), n, function(nodes, name, ns) {
    core <- ns == own | ns == schema_core_namespace
    fault <- ifelse(ascii_lower(name) == tag, "case", "root")
    fault[!core] <- "foreign"
    fault[name == tag] <- ifelse(core, "", "namespace")[name == tag]
    fault
  })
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

# The element that has the address of an entry, and what becomes of an entry
# without one.
address_tag <- function(tag) {
  ifelse(tag %in% c("url", "sitemap"), "loc", "link")
}
missing_loc_fate <- function(tag) {
  ifelse(tag == "sitemap", "skipped", "kept without a URL")
}

hidden_message <- function(x, name) {
  entity <- shown_value(x$hidden, 200L)
  out <- ifelse(
    is.na(x$entry),
    sprintf(
      "<%s> elements inside the XML entity '%s' are not read.",
      x$tag,
      entity
    ),
    sprintf(
      "%s %d has the XML entity '%s'; elements inside it are not read.",
      name,
      x$entry,
      entity
    )
  )
  ifelse(
    is.na(x$within),
    out,
    sprintf(
      "%s %d has the XML entity '%s' in its <%s>, which is not read; %s.",
      name,
      x$entry,
      entity,
      x$within,
      missing_loc_fate(x$tag)
    )
  )
}

# What is said of an element that is no entry, by its `fault` (misplaced()).
misplaced_message <- function(x) {
  why <- c(
    namespace = "is outside the sitemap's namespace, so it has no usable <loc>",
    root = "does not belong in a <%s>",
    case = "must be <%s>: XML names are case-sensitive",
    channel = "is not in the <channel> of the feed"
  )[x$fault]
  root <- x$fault == "root"
  why[root] <- sprintf(
    why[root],
    ifelse(x$tag[root] == "url", "sitemapindex", "urlset")
  )
  case <- x$fault == "case"
  why[case] <- sprintf(why[case], x$tag[case])
  outside <- x$fault == "namespace"
  why[outside & x$tag == "entry"] <- "is outside the feed's namespace"
  item <- outside & x$tag == "item"
  why[item] <- sprintf(
    "is in the namespace '%s', and RSS elements have none",
    shown_value(x$ns[item], 200L)
  )
  sprintf("The <%s> in position %d %s; skipped.", x$name, x$position, why)
}

missing_loc_message <- function(x) {
  name <- ifelse(x$tag == "sitemap", "Index entry", "Entry")
  address <- address_tag(x$tag)
  out <- sprintf(
    ifelse(
      address == "loc",
      "%s %d has an empty or missing <%s>; %s.",
      "%s %d has no <%s> with an address; %s."
    ),
    name,
    x$entry,
    address,
    missing_loc_fate(x$tag)
  )
  off <- !is.na(x$fault)
  out[off] <- misplaced_message(x[off, , drop = FALSE])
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

# An entry takes the ref its other findings have. An element that is none has no
# entry number, so it is named by its element; its position is in the message.
# One inside an entity may not even be there.
missing_loc_refs <- function(x, base) {
  refs <- protocol_ref_fragment(base, paste0("#field:", x$name))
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
  ns <- ifelse(nzchar(x$ns), sprintf("{%s}", x$ns), "")
  element <- ifelse(is.na(x$entry), paste0(ns, x$name), x$lost)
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
# one row per kind counts the rest. Elements of two names are two kinds.
missing_loc_problems <- function(x, base) {
  n <- NROW(x)
  if (n == 0L) {
    return(empty_problems())
  }
  address <- sprintf("<%s>", address_tag(x$tag))
  kind <- paste(
    ifelse(is.na(x$lost), "no usable", "more than one"),
    address
  )
  kind[!is.na(x$hidden)] <- "elements inside an XML entity"
  cut <- !is.na(x$within)
  kind[cut] <- paste("an XML entity in the", address[cut])
  kind <- sprintf("<%s> entries have %s", x$tag, kind)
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
    message = sprintf("%d more %s.", as.integer(more), names(more))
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
