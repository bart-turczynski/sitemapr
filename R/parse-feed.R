# RSS / Atom feed parser (Layer C input; architecture.md §7).
#
# Internal only. Parses the three feed dialects the Sitemap Protocol accepts as
# a sitemap substitute — RSS 2.0, Atom 0.3, and Atom 1.0 — into the same tidy
# faithful row schema every other format parser emits (R/parse-rows.R). Pure and
# offline: it takes already-fetched bytes or text, never touches the network,
# and signals failures as classed conditions (never findings; architecture.md
# §3). This is the parser PRIMITIVE only; wiring feeds into the classification /
# validation / index pipeline is a separate slice.
#
# XXE safety (architecture.md §6): parsing reuses `read_sitemap_xml()`, the same
# `xml2::read_xml()` path `parse_urlset()` uses, with libxml2's default options.
# `NOENT`/`DTDLOAD` are never set, so an external `file://` SYSTEM entity yields
# empty text rather than file contents.
#
# Faithful dates (ADR-004): the publication/updated date is kept as the raw,
# trimmed string in the `lastmod` column (RFC-822 for RSS `<pubDate>`, ISO 8601
# for Atom `<updated>`/`<modified>`). Normalization to POSIXct is deferred; the
# feed parser never coerces dates, mirroring the XML parser's faithful form.
#
# RSS core elements have no namespace. Atom core elements share the root's
# namespace URI, regardless of the prefixes used in the document.
#
# Feeds carry no changefreq/priority and none of the sitemap extension
# elements, so every column other than `loc`, `lastmod`, and the
# entrypoint-supplied `source_sitemap` is NA / per-row NULL.

# Namespace URIs that identify the two supported Atom dialects. RSS 2.0 carries
# no namespace on its `<rss>` root, so it is matched by root name alone.
feed_xml_ns <- c(
  "atom1.0" = "http://www.w3.org/2005/Atom",
  "atom0.3" = "http://purl.org/atom/ns#"
)

# The namespaces an entry of a feed is written in by mistake: those above, and
# those of RSS 1.0 and of the unofficial ones for RSS 2.0. An element in any
# other is an extension.
feed_item_namespaces <- c(
  feed_xml_ns,
  "http://purl.org/rss/1.0/",
  "http://backend.userland.com/rss2",
  "http://blogs.law.harvard.edu/tech/rss"
)

# The element each dialect dates an entry with, as named in a finding.
feed_date_tags <- c(
  "rss2.0" = "pubDate",
  "atom1.0" = "updated",
  "atom0.3" = "modified"
)

# Classify the feed variant from the root element's local name plus (for Atom)
# its namespace URI: `<rss>` -> "rss2.0"; `<feed>` in the 2005 namespace ->
# "atom1.0"; in the purl.org/atom/ns# namespace -> "atom0.3". Any other root or
# an `<feed>` in an unknown namespace (e.g. RSS 1.0/RDF) is an unsupported
# dialect and raises a classed condition rather than being silently mis-parsed.
feed_variant <- function(root) {
  name <- xml2::xml_name(root)
  if (identical(name, "rss")) {
    return("rss2.0")
  }
  if (identical(name, "feed")) {
    uri <- xml2::xml_find_chr(root, "namespace-uri(.)")
    hit <- names(feed_xml_ns)[match(uri, feed_xml_ns)]
    if (!is.na(hit)) {
      return(hit)
    }
  }
  abort(
    sprintf(
      paste0(
        "Unsupported feed dialect <%s>; expected RSS 2.0 or Atom 0.3/1.0."
      ),
      name
    ),
    class = "sitemapr_unsupported_feed",
    root = name
  )
}

# RFC 822 §5.1 zones as UTC offsets in hours. §5.1 gives the military letters
# the wrong sign (RFC 1123 §5.2.14), so only "Z" has a known offset; the others
# are read as UTC, as RFC 5322 §4.3 asks.
rfc822_zones <- c(
  c(ut = 0, gmt = 0, est = -5, edt = -4, cst = -6, cdt = -5),
  c(mst = -7, mdt = -6, pst = -8, pdt = -7),
  stats::setNames(rep(0, 25L), setdiff(letters, "j"))
)

rfc822_pattern <- paste0(
  "^(?:(mon|tue|wed|thu|fri|sat|sun)\\s*,\\s*)?",
  "([0-9]{1,2})\\s+",
  "(jan|feb|mar|apr|may|jun|jul|aug|sep|oct|nov|dec)\\s+",
  "([0-9]{4}|[0-9]{2})\\s+",
  "([01][0-9]|2[0-3]):([0-5][0-9])(?::([0-5][0-9]))?\\s*",
  "([+-][0-9]{2}[0-5][0-9]|[a-z]{1,3})$"
)

# Parse RSS 2.0 `<pubDate>` values to POSIXct (UTC). RSS asks for an RFC 822
# date-time, with a year of two or four digits. The weekday is optional, but
# must be the right one (RFC 822 §5.2). Anything else is NA. Names are matched
# in English in any locale. Vectorized over `x`.
parse_rfc822 <- function(x) {
  out <- as.POSIXct(rep(NA_real_, length(x)), tz = "UTC")
  x <- ascii_lower(trim_space(drop_rfc822_comments(as.character(x))))
  hit <- grep(rfc822_pattern, x, perl = TRUE)
  if (length(hit) == 0L) {
    return(out)
  }
  parts <- regmatches(x[hit], regexec(rfc822_pattern, x[hit], perl = TRUE))
  parts <- do.call(rbind, parts)[, -1L, drop = FALSE]

  days <- rfc822_days(parts[, 2L], parts[, 3L], parts[, 4L])
  # 1970-01-01 was a Thursday.
  weekday <- c("thu", "fri", "sat", "sun", "mon", "tue", "wed")[days %% 7 + 1]
  days[nzchar(parts[, 1L]) & parts[, 1L] != weekday] <- NA

  seconds <- parts[, 7L]
  seconds[!nzchar(seconds)] <- "0"
  clock <- clock_seconds(parts[, 5L], parts[, 6L]) + as.numeric(seconds)
  out[hit] <- as.POSIXct(
    days * 86400 + clock - rfc822_offset(parts[, 8L]),
    origin = "1970-01-01",
    tz = "UTC"
  )
  out
}

# Comments in parentheses may stand anywhere, nest and hold escaped characters
# (RFC 822 §3.4.3). Each pass drops the innermost ones; a date nested deeper
# than the passes keeps a parenthesis, so it is invalid.
drop_rfc822_comments <- function(x, passes = 5L) {
  x <- gsub("\\\\.", "?", x)
  for (i in seq_len(passes)) {
    if (!any(grepl("(", x, fixed = TRUE))) {
      break
    }
    x <- gsub("\\([^()]*\\)", " ", x)
  }
  x
}

# Days since 1970-01-01, NA for a day the month does not have. A two-digit year
# is in 1950 to 2049 (RFC 5322 §4.3).
rfc822_days <- function(day, month, year) {
  short <- nchar(year) == 2L
  year <- as.integer(year)
  year <- year + short * (1900L + 100L * (year < 50L))
  month <- match(month, ascii_lower(month.abb))
  as.numeric(as.Date(
    sprintf("%04d-%02d-%02d", year, month, as.integer(day)),
    format = "%Y-%m-%d"
  ))
}

# A zone's offset from UTC in seconds, NA for a name RFC 822 does not have.
rfc822_offset <- function(zone) {
  out <- unname(rfc822_zones[zone]) * 3600
  num <- grep("^[+-]", zone)
  out[num] <- numeric_offset(zone[num])
  out
}

# The link of an RSS item: its first `<link>` without a namespace. One with an
# href attribute is an Atom link that lost its own.
rss_link_path <- "./link[not(@href)]"

# Parse an RSS 2.0 `<rss>` root into faithful rows: one row per `<item>`. The
# link is the text at `rss_link_path`; the date is the RFC-822 `<pubDate>`, kept
# raw. A missing link/date yields NA (no silent drop: feed_missing_locs()).
parse_feed_rss <- function(root, source_sitemap) {
  items <- xml2::xml_find_all(root, "./channel/item")
  if (length(items) == 0L) {
    return(empty_sitemap_rows())
  }
  loc <- entry_addresses(root, items, rss_link_path)
  # No prefix to resolve, so skip the default `ns` (see core_child_text()).
  lastmod <- trim_space(xml2::xml_text(
    xml2::xml_find_first(items, "./pubDate", ns = character())
  ))
  lastmod[!nzchar(lastmod)] <- NA_character_
  sitemap_rows(loc = loc, lastmod = lastmod, source_sitemap = source_sitemap)
}

# Parse an Atom `<feed>` root (0.3 or 1.0) into faithful rows: one row per
# `<entry>`. The link is the `href` of the entry's alternate `<link>` (no `rel`
# or `rel="alternate"`, so a `rel="self"`/`"enclosure"` link is ignored); the
# date element differs by dialect (`date_local`), kept raw. A missing link/date
# yields NA (no silent drop: feed_missing_locs()).
parse_feed_atom <- function(root, source_sitemap, date_local) {
  ns <- c(atom = xml2::xml_find_chr(root, "namespace-uri(.)"))
  entries <- xml2::xml_find_all(root, "./atom:entry", ns = ns)
  if (length(entries) == 0L) {
    return(empty_sitemap_rows())
  }
  links <- xml2::xml_find_first(
    entries,
    "./atom:link[not(@rel) or @rel='alternate']",
    ns = ns
  )
  # Without ns, xml_attr() can return an extension's prefixed href.
  loc <- trim_space(xml2::xml_attr(links, "href", ns = ns))
  lastmod <- trim_space(xml2::xml_text(
    xml2::xml_find_first(entries, paste0("./atom:", date_local), ns = ns)
  ))
  lastmod[!nzchar(lastmod)] <- NA_character_
  sitemap_rows(loc = loc, lastmod = lastmod, source_sitemap = source_sitemap)
}

#' Parse an RSS 2.0 or Atom feed document into rows
#'
#' Reuses the XXE-safe `read_sitemap_xml()` parse, classifies the feed variant
#' (`rss2.0` / `atom0.3` / `atom1.0`) from the root element and namespace, and
#' extracts each item/entry's link URL and publication/updated date into the
#' faithful row tibble (dates kept raw, per ADR-004). An unrecognized feed
#' dialect or not-well-formed XML raises a classed condition. The decoder
#' (R/decode.R) reads the tree itself and calls `feed_content()`.
#'
#' @param x Raw bytes or a character string of the feed (already fetched).
#' @param source_sitemap Provenance value written to the `source_sitemap`
#'   column of every row. Defaults to `NA`.
#' @return A list with `kind` (`"feed"`), `variant` (the classified dialect),
#'   `rows` (the faithful row tibble; one row per item/entry), `children`
#'   (`NULL`; feeds never nest like a sitemap index), and `missing_locs` (the
#'   entries with no usable address, R/missing-loc.R).
#' @keywords internal
#' @noRd
parse_feed <- function(x, source_sitemap = NA_character_) {
  feed_content(read_sitemap_xml(x), source_sitemap)
}

# What a feed document lists.
feed_content <- function(doc, source_sitemap) {
  root <- xml2::xml_root(doc)
  variant <- feed_variant(root)
  rows <- switch(
    variant,
    "rss2.0" = parse_feed_rss(root, source_sitemap),
    parse_feed_atom(root, source_sitemap, feed_date_tags[[variant]])
  )
  list(
    kind = "feed",
    variant = variant,
    rows = rows,
    children = NULL,
    missing_locs = feed_missing_locs(root, variant, rows$loc)
  )
}

# The entries of a feed with no usable address (R/missing-loc.R), from the `loc`
# of each row: those without a link, those inside an entity, and elements that
# look like entries and are none, such as an `<item>` beside the `<channel>`.
feed_missing_locs <- function(root, variant, loc) {
  rss <- identical(variant, "rss2.0")
  listed_missing_locs(
    if (rss) "item" else "entry",
    loc,
    rep(NA_character_, length(loc)),
    feed_hidden_rows(root, variant),
    if (rss) {
      misplaced_items(root, length(loc))
    } else {
      misplaced_atom_entries(root, length(loc))
    }
  )
}

misplaced_items <- function(root, n) {
  item <- sprintf("*[%s]", xpath_any_case("item"))
  inside <- sprintf("./*[%s]/%s", xpath_any_case("channel"), item)
  paths <- paste0("./", item, " | ", inside)
  misplaced(root, paths, n, function(nodes, name, ns) {
    parent <- node_strings(nodes, "name(..)")
    parent_ns <- node_strings(nodes, "namespace-uri(..)")
    fault <- ifelse(parent == "channel" & parent_ns == "", "", "channel")
    fault[ns != ""] <- "namespace"
    fault[name != "item"] <- "case"
    fault[is_extension(root, nodes, ns)] <- "foreign"
    fault
  })
}

misplaced_atom_entries <- function(root, n) {
  own <- xml2::xml_find_chr(root, "namespace-uri(.)")
  path <- sprintf("./*[%s]", xpath_any_case("entry"))
  misplaced(root, path, n, function(nodes, name, ns) {
    fault <- ifelse(ns == own, "", "namespace")
    fault[name != "entry"] <- "case"
    fault[is_extension(root, nodes, ns)] <- "foreign"
    fault
  })
}

# Whether an element is one that an extension adds to the feed, as both RSS 2.0
# and Atom allow: it is in a namespace that is neither the feed's nor that of
# another feed. A prefix says the same, whatever the namespace.
is_extension <- function(root, nodes, ns) {
  own <- xml2::xml_find_chr(root, "namespace-uri(.)")
  prefixed <- grepl(":", node_strings(nodes, "name(.)"), fixed = TRUE)
  ns != own & (prefixed | !ns %in% c("", feed_item_namespaces))
}

# The items or entries inside an entity, whole or in part. RSS has its items in
# a `<channel>`, which can be in one itself.
feed_hidden_rows <- function(root, variant) {
  date <- feed_date_tags[[variant]]
  if (!identical(variant, "rss2.0")) {
    ns <- c(atom = xml2::xml_find_chr(root, "namespace-uri(.)"))
    entries <- xml2::xml_find_all(root, "./atom:entry", ns = ns)
    return(hidden_rows(root, root, entries, "entry", "link", date, NULL))
  }
  items <- xml2::xml_find_all(root, "./channel/item")
  channels <- xml2::xml_find_all(root, "./channel")
  none <- xml2::xml_find_all(root, "./*[false()]")
  rbind(
    hidden_rows(root, root, none, "channel"),
    hidden_rows(root, channels, items, "item", "link", date, rss_link_path)
  )
}
