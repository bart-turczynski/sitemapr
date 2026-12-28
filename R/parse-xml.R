# XML sitemap parser (Layer C input; architecture.md §7).
#
# Internal only. Parses Sitemap Protocol 0.9 `urlset` and `sitemapindex`
# documents into the tidy row schema (R/parse-rows.R). Pure and offline: it
# takes already-fetched bytes or text, never touches the network, and signals
# failures as classed conditions (never findings; architecture.md §3).
#
# XXE safety (architecture.md §6): parsing uses `xml2::read_xml()` with its
# default libxml2 options. `NOENT` and `DTDLOAD` are never set, so external
# entities are not resolved (a `file://` SYSTEM entity yields empty text rather
# than file contents). Internal entities expand as normal, well-formed XML.
#
# Element matching is namespace-aware and prefix-agnostic. Core elements are
# located by expanded name: their local name, in their parent's namespace
# (whatever URI that is, or none) or in the sitemaps.org 0.9 namespace. So an
# unusual or absent core-namespace prefix, a mistyped core namespace, a
# document with no namespace and a 0.9 entry under a root outside 0.9 all
# read. Under a root in the 0.9 namespace, an element in another namespace
# that shares a core local name (a foreign `<x:loc>`, `<x:url>` or
# `<x:sitemap>`, or a `<loc xmlns="">`) is not core and is never read as one
# (SITE-mhpogeou).
# Extension elements are located by their namespace URI plus local name, so a
# document may bind any prefix to the image/video/news/xhtml namespaces.
#
# Extension list-columns. Each of `images`, `video`, `news`, and `alternates`
# holds, per row, either `NULL` (no extension element of that kind) or a list
# with one entry per extension element, each entry the faithful nested
# `xml2::as_list()` conversion of that element. Element attributes (e.g. the
# `hreflang`/`href` of an `<xhtml:link>`) are preserved as R attributes on the
# converted entry, and child elements as nested named lists. Entities are
# written out in it (R/parse-entities.R). This keeps the
# parser lossless and free of per-field maintenance; downstream Layer D
# validators read the fields they need from these structures.

# Namespace URIs for the v1 extension set. The core namespace is not taken
# from this map (see header and xpath_child_core()).
sitemap_xml_ns <- c(
  image = "http://www.google.com/schemas/sitemap-image/1.1",
  video = "http://www.google.com/schemas/sitemap-video/1.1",
  news = "http://www.google.com/schemas/sitemap-news/0.9",
  xhtml = "http://www.w3.org/1999/xhtml"
)

# XPath for a direct core child (the core url/sitemap/loc/lastmod/changefreq/
# priority elements), regardless of prefix: local name `name`, in its parent's
# namespace or in the 0.9 namespace (see header). Under a 0.9 root both tests
# name the same namespace. The 0.9 URI is the package constant
# `schema_core_namespace` (R/schema-catalog.R), never document text, and the
# parent's is compared with `namespace-uri(..)`, so no document value is
# quoted into the XPath.
xpath_child_core <- function(name) {
  sprintf(
    paste0(
      "./*[local-name()='%s' and ",
      "(namespace-uri()=namespace-uri(..) or namespace-uri()='%s')]"
    ),
    name,
    schema_core_namespace
  )
}

# Trimmed text of each node's first core child `name`; NA where it has none.
# The path uses no prefix, so `ns` is empty. The default `ns` lists every
# namespace declaration in the document and registers them all again for each
# node, which is quadratic when each entry declares its own (`<url xmlns="">`).
core_child_text <- function(nodes, name) {
  trim_space(xml2::xml_text(
    xml2::xml_find_first(nodes, xpath_child_core(name), ns = character())
  ))
}

# The six forms of the W3C note on date and time formats, and no other
# (https://www.w3.org/TR/NOTE-datetime): YYYY, YYYY-MM, YYYY-MM-DD, and a full
# date with a time to the minute, second or fraction of a second. A time needs a
# zone, `Z` or an offset with a colon. `T` and `Z` are uppercase.
w3c_date_pattern <- paste0(
  "^[0-9]{4}(-(0[1-9]|1[0-2])(-(0[1-9]|[12][0-9]|3[01])",
  "(T([01][0-9]|2[0-3]):[0-5][0-9](:[0-5][0-9]([.][0-9]+)?)?",
  "(Z|[+-]([01][0-9]|2[0-3]):[0-5][0-9]))?)?)?$"
)

# Parse W3C dates, such as `<lastmod>` values, to POSIXct (UTC). A part that is
# left out is the first one: "2024" is 2024-01-01 at midnight UTC. Anything else
# is NA (a malformed `lastmod` is a Layer D finding, not a parse error), as is a
# day the month does not have. Vectorized over `x`.
parse_lastmod <- function(x) {
  out <- as.POSIXct(rep(NA_real_, length(x)), tz = "UTC")
  x <- trim_space(as.character(x))
  hit <- grep(w3c_date_pattern, x, perl = TRUE, useBytes = TRUE)
  x <- x[hit]
  size <- nchar(x, type = "bytes")
  timed <- size > 10L
  day <- substr(x, 1L, 10L)
  day[size == 4L] <- paste0(day[size == 4L], "-01-01")
  day[size == 7L] <- paste0(day[size == 7L], "-01")
  seconds <- as.numeric(as.Date(day, format = "%Y-%m-%d")) * 86400
  seconds[timed] <- seconds[timed] + w3c_clock(x[timed], size[timed])
  out[hit] <- as.POSIXct(seconds, origin = "1970-01-01", tz = "UTC")
  out
}

# Seconds from midnight UTC of its date to each date with a time, of `size`
# characters.
w3c_clock <- function(x, size) {
  zone_at <- size - ifelse(endsWith(x, "Z"), 0L, 5L)
  clock <- clock_seconds(substr(x, 12L, 13L), substr(x, 15L, 16L))
  # More digits than a number holds would make as.numeric() give NaN.
  exact <- which(zone_at > 17L)
  clock[exact] <- clock[exact] +
    as.numeric(substr(x[exact], 18L, pmin(zone_at[exact] - 1L, 40L)))
  zone <- sub(":", "", substr(x, zone_at, size), fixed = TRUE)
  numeric <- which(zone != "Z")
  clock[numeric] <- clock[numeric] - numeric_offset(zone[numeric])
  clock
}

clock_seconds <- function(hours, minutes) {
  as.numeric(hours) * 3600 + as.numeric(minutes) * 60
}

# The seconds in a zone offset such as "+0130".
numeric_offset <- function(zone) {
  sign <- ifelse(startsWith(zone, "-"), -1, 1)
  sign * clock_seconds(substr(zone, 2L, 3L), substr(zone, 4L, 5L))
}

# Parse `priority` text to numeric in [0, 1]; NA when absent or unparseable.
# Out-of-range values pass through unchanged (Layer D flags them).
parse_priority <- function(x) {
  suppressWarnings(as.numeric(trim_space(x)))
}

# XXE-safe parse of raw bytes or a character string into an xml2 document.
# Re-raises any libxml2 well-formedness failure as a classed condition.
#
# libxml2 2.12, which xml2 has on Windows, says nothing of a document that is
# cut off after it warned of something else, such as a prefix without a
# declaration, nor of text after the root. So a document with a warning is tried
# for its end (#128) and for what follows it (#140).
#
# `charset` is the one of the HTTP header, NA without one.
read_sitemap_xml <- function(x, charset = NA_character_) {
  encoding <- parser_encoding(x, charset)
  # One warning for each such name: a list that grows would be copied each time.
  heard <- new.env(parent = emptyenv())
  count <- new.env(parent = emptyenv())
  count$warnings <- 0L
  refuse <- function(cnd) {
    abort(
      "The XML sitemap is not well-formed and could not be parsed.",
      class = "sitemapr_xml_parse_error",
      parent = cnd
    )
  }
  doc <- catch_error(
    withCallingHandlers(
      xml_tree(x, encoding),
      warning = function(cnd) {
        count$warnings <- count$warnings + 1L
        assign(sprintf("%09d", count$warnings), cnd, envir = heard)
        invokeRestart("muffleWarning")
      }
    ),
    identity
  )
  # After the parser is done: `options(warn = 2)` makes an error of a warning,
  # which is then not about the document (#146).
  for (name in ls(heard)) {
    from_caller(hand_on_warning(heard[[name]]))
  }
  if (inherits(doc, "error")) {
    refuse(doc)
  }
  if (count$warnings == 0L) {
    return(doc)
  }
  if (xml_is_cut(x, encoding)) {
    name <- xml2::xml_name(xml2::xml_root(doc))
    refuse(simpleError(sprintf("Premature end of data in tag %s", name)))
  }
  if (xml_goes_on(x, encoding)) {
    refuse(simpleError("Extra content at the end of the document"))
  }
  doc
}

# The tree of `x`, which the parser reads in `encoding`, or in the one it finds
# where that is NA. Told of one, it must not go over to the one that the XML
# declaration names: libxml2 2.9 does.
xml_tree <- function(x, encoding = NA_character_) {
  if (is.na(encoding)) {
    return(xml2::read_xml(x))
  }
  xml2::read_xml(
    x,
    encoding = encoding,
    options = c("NOBLANKS", "IGNORE_ENC")
  )
}

# Whether an element of `x`, a document that the parser took, is still open at
# its end. An end tag of a name that no element has is put after it: the parser
# reports that as a mismatch where an element is open, and else as nothing or
# as text after the root.
xml_is_cut <- function(x, encoding = NA_character_) {
  tag <- "sitemapr-end"
  end <- sprintf("</%s>", tag)
  x <- if (is.character(x)) {
    paste0(x, end)
  } else {
    c(x, xml_tag_bytes(end, x))
  }
  said <- catch_error(
    {
      suppressWarnings(xml_tree(x, encoding))
      ""
    },
    conditionMessage
  )
  grepl(tag, said, fixed = TRUE, useBytes = TRUE)
}

# Whether more follows the root of `x`, a document that the parser took, than
# comments, processing instructions and white space (XML 1.0 section 2.1, rule
# 27). In an element of ours around the root, what follows is content, which the
# parser reads and reports. An empty element of ours comes after it: a parser
# that gave up in silence does not get there. White space as a character
# reference passes, and so does any tail of a root that is nested as deep as the
# parser goes, where the element of ours is one level too many.
xml_goes_on <- function(x, encoding = NA_character_) {
  x <- if (is.character(x)) charToRaw(enc2utf8(x)) else x
  before <- xml_prolog_size(x)
  name <- xml_free_name("sitemapr-around", x)
  bytes <- c(
    utils::head(x, before),
    xml_tag_bytes(sprintf("<%s>", name), x),
    x[seq_len(length(x) - before) + before],
    xml_tag_bytes(sprintf("<%1$s/></%1$s>", name), x)
  )
  around <- catch_error(
    suppressWarnings(xml_tree(bytes, encoding)),
    function(cnd) cnd
  )
  if (inherits(around, "condition")) {
    said <- conditionMessage(around)
    deep <- grepl("Excessive depth", said, fixed = TRUE)
    return(!deep || !xml_is_deep(x, encoding))
  }
  alone <- "count(*) = 2 and *[2][self::%s] and not(text()[normalize-space()])"
  if (!xml2::xml_find_lgl(around, sprintf(alone, name))) {
    return(TRUE)
  }
  # XPath does not see a reference to an entity.
  kinds <- xml2::xml_type(xml2::xml_contents(around))
  !all(kinds %in% c("element", "comment", "pi", "text"))
}

# `name`, with as many dashes after it as the document `x` leaves free. `x` can
# have a long run of them, and a search for each takes minutes. The parser takes
# no name over 50,000 characters, so the shortest free one is found.
xml_free_name <- function(name, x) {
  longer <- function(n) paste0(name, strrep("-", n))
  taken <- function(n) {
    length(grepRaw(xml_tag_bytes(longer(n), x), x, fixed = TRUE)) > 0L
  }
  used <- -1L
  free <- 0L
  while (taken(free)) {
    used <- free
    free <- 2L * free + 1L
  }
  while (free - used > 1L) {
    middle <- (free + used) %/% 2L
    if (taken(middle)) used <- middle else free <- middle
  }
  longer(free)
}

# Whether elements of `x`, a document that the parser took, are nested 255 deep.
# The parser stops soon after that.
xml_is_deep <- function(x, encoding = NA_character_) {
  doc <- suppressWarnings(xml_tree(x, encoding))
  xml2::xml_find_lgl(doc, sprintf("boolean(%s)", strrep("/*", 255L)))
}

# The bytes of `x`, a document that the parser took, before its root: what XML
# 1.0 section 2.8 allows there.
xml_prolog_size <- function(x) {
  unit <- xml_code_unit(x)
  at <- seq(unit$at, by = unit$width, length.out = length(x) %/% unit$width)
  chars <- x[at]
  wide <- logical(length(chars))
  for (other in setdiff(seq_len(unit$width), unit$at)) {
    wide <- wide | x[at - unit$at + other] != 0L
  }
  # One character for one of the document, whatever it is.
  chars[wide | chars == 0L | chars > 0x7eL] <- charToRaw("_")
  comment <- "<!--.*?-->"
  instruction <- "<\\?.*?\\?>"
  quoted <- "\"[^\"]*+\"|'[^']*+'"
  declared <- sprintf("<![A-Z]++(?:[^>\"']++|%s)*+>", quoted)
  subset <- paste(comment, instruction, declared, "[^\\]<]++", sep = "|")
  doctype <- sprintf(
    "<!DOCTYPE(?:[^>\\[\"']++|%s)*+(?:\\[(?:%s)*+\\]\\s*+)?>",
    quoted,
    subset
  )
  tokens <- gregexpr(
    sprintf(
      "(?s)\\G(?:%s|%s|%s|(?:\\s|_)++)",
      comment,
      instruction,
      doctype
    ),
    rawToChar(chars),
    perl = TRUE,
    useBytes = TRUE
  )[[1L]]
  sum(attr(tokens, "match.length")[tokens > 0L]) * unit$width
}

# `tag` in the encoding of the document `x`.
xml_tag_bytes <- function(tag, x) {
  unit <- xml_code_unit(x)
  bytes <- charToRaw(tag)
  out <- raw(length(bytes) * unit$width)
  out[seq(unit$at, by = unit$width, length.out = length(bytes))] <- bytes
  out
}

# How the document `x` encodes ASCII, told by the zero bytes around its first
# character (XML 1.0 appendix F): none, one in UTF-16, three in UTF-32. `width`
# is the bytes of a character, and `at` which of them holds it.
xml_code_unit <- function(x) {
  marks <- list(c(0xff, 0xfe, 0, 0), c(0, 0, 0xfe, 0xff), c(0xff, 0xfe))
  marks <- c(marks, list(c(0xfe, 0xff)))
  for (mark in lapply(marks, as.raw)) {
    if (identical(utils::head(x, length(mark)), mark)) {
      x <- x[-seq_along(mark)]
      break
    }
  }
  first <- utils::head(x, 4L)
  zero <- first == as.raw(0L)
  width <- c(1L, 1L, 2L, 4L)[sum(zero) + 1L]
  if (length(first) < 4L || is.na(width) || width == 1L) {
    return(list(width = 1L, at = 1L))
  }
  list(width = width, at = which(!zero)[[1L]])
}

# Collect the extension list-column for one extension type across all `url`
# nodes. Returns a list aligned to `url_nodes`: each element is NULL (no such
# extension element on that URL) or a list of `xml2::as_list()` conversions.
#
# One query on the whole document finds every matching element (a direct child
# of a `url`). Counting the matches of each `url` then says which hits are its
# own, since both come in document order. That takes time linear in the entries
# and their children. `xml_path()` would not: it counts the preceding siblings
# of every node (#61). The count uses no prefix, so `ns` is empty, as in
# core_child_text().
collect_extension <- function(root, url_nodes, uri, name) {
  n <- length(url_nodes)
  out <- vector("list", n)
  if (n == 0L) {
    return(out)
  }
  # The owning `url` is matched as parse_urlset() matches it
  # (xpath_child_core()), so an extension under a foreign wrapper attaches to
  # no row, and every hit has an owner in `url_nodes`.
  child <- sprintf("*[namespace-uri()='%s' and local-name()='%s']", uri, name)
  els <- xml2::xml_find_all(
    root,
    sprintf("%s/%s", xpath_child_core("url"), child)
  )
  if (length(els) == 0L) {
    return(out) # no such extension anywhere — every element stays NULL
  }
  counts <- xml2::xml_find_num(
    url_nodes,
    sprintf("count(./%s)", child),
    ns = character()
  )
  owned <- which(counts > 0)
  converted <- extension_lists(root, els)
  out[owned] <- unname(split(converted, rep(seq_along(owned), counts[owned])))
  out
}

# Parse a `urlset` root into the tidy row tibble.
parse_urlset <- function(root, source_sitemap) {
  url_nodes <- xml2::xml_find_all(root, xpath_child_core("url"))
  if (length(url_nodes) == 0L) {
    return(empty_sitemap_rows())
  }

  loc <- entry_addresses(root, url_nodes, xpath_child_core("loc"))
  lastmod <- core_child_text(url_nodes, "lastmod")
  lastmod[!nzchar(lastmod)] <- NA_character_
  changefreq <- core_child_text(url_nodes, "changefreq")
  changefreq[!nzchar(changefreq)] <- NA_character_
  priority <- core_child_text(url_nodes, "priority")
  priority[!nzchar(priority)] <- NA_character_

  sitemap_rows(
    loc = loc,
    lastmod = lastmod,
    changefreq = changefreq,
    priority = priority,
    images = collect_extension(
      root,
      url_nodes,
      sitemap_xml_ns[["image"]],
      "image"
    ),
    video = collect_extension(
      root,
      url_nodes,
      sitemap_xml_ns[["video"]],
      "video"
    ),
    news = collect_extension(root, url_nodes, sitemap_xml_ns[["news"]], "news"),
    alternates = collect_extension(
      root,
      url_nodes,
      sitemap_xml_ns[["xhtml"]],
      "link"
    ),
    source_sitemap = source_sitemap
  )
}

# Parse a `sitemapindex` root into a tibble of child sitemaps (loc + lastmod),
# the input the index-expansion slice consumes.
#
# `lastmod` is the RAW string, exactly as `parse_urlset()` carries it (ADR-004
# faithful rows): coercing here would destroy the original text before any
# validator could judge it, which is precisely what made an invalid index-entry
# `<lastmod>` unreportable. Callers wanting a `POSIXct` coerce late, the same
# way `project_typed_rows()` does for URL rows.
parse_sitemapindex <- function(root) {
  sm_nodes <- xml2::xml_find_all(root, xpath_child_core("sitemap"))
  loc <- entry_addresses(root, sm_nodes, xpath_child_core("loc"))
  lastmod <- core_child_text(sm_nodes, "lastmod")
  lastmod[!is.na(lastmod) & !nzchar(lastmod)] <- NA_character_
  tibble::tibble(loc = loc, lastmod = lastmod)
}

# What a sitemap document lists. The faithful fields (ADR-004), extension
# attributes included, are taken before schema validation can touch the tree.
sitemap_xml_content <- function(doc, source_sitemap) {
  root <- xml2::xml_root(doc)
  if (identical(xml2::xml_name(root), "sitemapindex")) {
    children <- parse_sitemapindex(root)
    return(list(
      kind = "sitemapindex",
      rows = empty_sitemap_rows(),
      children = children,
      missing_locs = missing_locs(root, "sitemap", children$loc)
    ))
  }
  rows <- parse_urlset(root, source_sitemap)
  list(
    kind = "urlset",
    rows = rows,
    children = NULL,
    missing_locs = missing_locs(root, "url", rows$loc)
  )
}

# A decoded XML document as the read projection takes it. An unsupported root is
# data to the decoder, and only an error here.
xml_read_result <- function(decoded) {
  if (is.na(schema_root_kind(decoded$root))) {
    abort(
      sprintf(
        paste0(
          "Unsupported sitemap root element <%s>; expected <urlset> or ",
          "<sitemapindex>."
        ),
        decoded$root
      ),
      class = "sitemapr_unsupported_root",
      root = decoded$root
    )
  }
  decoded[c("kind", "rows", "children", "missing_locs")]
}

#' Parse an XML sitemap document into rows
#'
#' Dispatches on the document root: a `urlset` yields the tidy URL-row tibble
#' (with extension list-columns); a `sitemapindex` yields the child-sitemap
#' table for the expansion layer. Any other root raises a classed condition.
#'
#' @param x Raw bytes or a character string of XML (already fetched/decoded).
#' @param source_sitemap Provenance value written to the `source_sitemap`
#'   column of `urlset` rows. Defaults to `NA`.
#' @return A list with `kind` (`"urlset"` or `"sitemapindex"`), `rows` (the
#'   tidy row tibble; empty for an index), `children` (the child-sitemap
#'   tibble for an index, otherwise `NULL`), and `missing_locs` (the entries
#'   with no usable `<loc>`, R/missing-loc.R).
#' @keywords internal
#' @noRd
parse_sitemap_xml <- function(x, source_sitemap = NA_character_) {
  opened <- list(bytes = x, format = "xml", charset = NA_character_)
  parse_dispatch(decode_xml(opened, source_sitemap))
}
