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
# converted entry, and child elements as nested named lists. This keeps the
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
  trimws(xml2::xml_text(
    xml2::xml_find_first(nodes, xpath_child_core(name), ns = character())
  ))
}

# Parse W3C Datetime / ISO 8601 sitemap `lastmod` values to POSIXct (UTC).
# Accepts a date (`YYYY-MM-DD`, taken as midnight UTC) or a datetime with a
# `Z` or `+hh:mm` offset, with optional fractional seconds. Unparseable or
# empty values become `NA` (a malformed `lastmod` is a Layer D finding, not a
# parse error). Vectorized over `x`.
#
# as.POSIXct() stops on a string of more than 1,000 characters, counted in the
# native encoding, so one such value would lose the whole document (#91). No
# date has non-ASCII characters, so those values never reach it either.
parse_lastmod <- function(x) {
  out <- as.POSIXct(rep(NA_real_, length(x)), tz = "UTC")
  x <- trimws(as.character(x))
  ok <- !is.na(x) & nzchar(x)

  date_only <- ok & grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", x)
  if (any(date_only)) {
    out[date_only] <- as.POSIXct(
      paste0(x[date_only], "T00:00:00+0000"),
      format = "%Y-%m-%dT%H:%M:%S%z",
      tz = "UTC"
    )
  }

  dt <- ok & !date_only
  if (any(dt)) {
    norm <- sub("[Zz]$", "+0000", x[dt])
    norm <- sub("([+-][0-9]{2}):([0-9]{2})$", "\\1\\2", norm)
    fits <- nchar(norm, type = "bytes") <= 1000L &
      !grepl("[^ -~]", norm, perl = TRUE, useBytes = TRUE)
    norm[!fits] <- NA_character_
    out[dt] <- as.POSIXct(
      norm,
      format = "%Y-%m-%dT%H:%M:%OS%z",
      tz = "UTC"
    )
  }

  out
}

# Parse `priority` text to numeric in [0, 1]; NA when absent or unparseable.
# Out-of-range values pass through unchanged (Layer D flags them).
parse_priority <- function(x) {
  suppressWarnings(as.numeric(trimws(x)))
}

# XXE-safe parse of raw bytes or a character string into an xml2 document.
# Re-raises any libxml2 well-formedness failure as a classed condition.
read_sitemap_xml <- function(x) {
  tryCatch(
    xml2::read_xml(x),
    error = function(cnd) {
      rlang::abort(
        "The XML sitemap is not well-formed and could not be parsed.",
        class = "sitemapr_xml_parse_error",
        parent = cnd
      )
    }
  )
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
  converted <- lapply(els, xml2::as_list)
  out[owned] <- unname(split(converted, rep(seq_along(owned), counts[owned])))
  out
}

# Parse a `urlset` root into the tidy row tibble.
parse_urlset <- function(root, source_sitemap) {
  url_nodes <- xml2::xml_find_all(root, xpath_child_core("url"))
  if (length(url_nodes) == 0L) {
    return(empty_sitemap_rows())
  }

  loc <- core_child_text(url_nodes, "loc")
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
  loc <- core_child_text(sm_nodes, "loc")
  lastmod <- core_child_text(sm_nodes, "lastmod")
  lastmod[!is.na(lastmod) & !nzchar(lastmod)] <- NA_character_
  tibble::tibble(loc = loc, lastmod = lastmod)
}

# Keep the tree private to this call. Snapshot the faithful fields (ADR-004)
# before schema validation can touch the tree, including extension attributes.
# Unsupported roots are data here: only the read projection rejects them.
sitemap_xml_document <- function(x, source_sitemap) {
  signals <- new.env(parent = emptyenv())
  signals$warnings <- list()
  doc <- withCallingHandlers(
    read_sitemap_xml(x),
    warning = function(w) {
      signals$warnings[[length(signals$warnings) + 1L]] <- w
    }
  )
  root <- xml2::xml_root(doc)
  kind <- xml2::xml_name(root)
  rows <- if (identical(kind, "urlset")) {
    parse_urlset(root, source_sitemap)
  } else {
    empty_sitemap_rows()
  }
  children <- if (identical(kind, "sitemapindex")) parse_sitemapindex(root)
  list(
    doc = doc,
    kind = kind,
    warnings = signals$warnings,
    rows = rows,
    children = children,
    missing_locs = switch(
      kind,
      urlset = missing_locs(root, "url", rows$loc),
      sitemapindex = missing_locs(root, "sitemap", children$loc)
    )
  )
}

# Each former read signaled libxml warnings (e.g. a relative namespace).
# The first read still signals normally. Reuse its conditions in order when
# another projection consumes the same document, without parsing again.
replay_xml_warnings <- function(xml) {
  for (w in xml$warnings) {
    warning(w)
  }
}

xml_read_result <- function(xml) {
  if (is.na(schema_root_kind(xml$kind))) {
    rlang::abort(
      sprintf(
        paste0(
          "Unsupported sitemap root element <%s>; expected <urlset> or ",
          "<sitemapindex>."
        ),
        xml$kind
      ),
      class = "sitemapr_unsupported_root",
      root = xml$kind
    )
  }
  xml[c("kind", "rows", "children", "missing_locs")]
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
parse_sitemap_xml <- function(
  x,
  source_sitemap = NA_character_,
  evidence = NULL
) {
  xml <- sitemap_xml_document(x, source_sitemap)
  audit_record_locations(evidence, xml, source_sitemap)
  xml_read_result(xml)
}
