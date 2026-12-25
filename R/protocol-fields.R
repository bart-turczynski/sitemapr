# Field-value rules (D.2) read the FAITHFUL row tibble (ADR-004): `lastmod` and
# `priority` arrive as the raw `<lastmod>`/`<priority>` strings, so the original
# text is available where format matters. `priority` is validated against
# `[0.0, 1.0]` by parsing the raw string to numeric once (the parser
# deliberately passes out-of-range values through); `changefreq` against its
# enum on the character column. `lastmod` format is classified directly from the
# raw column (`classify_lastmod()`), distinguishing malformed and date-only
# values that a POSIXct coercion would have collapsed; the corpus heuristic
# parses the raw column to POSIXct once internally. `PROTOCOL_SIZE_EXCEEDED` is
# about the whole document, not its rows (validate_doc_size()).

# The `<changefreq>` enumeration (sitemaps.org Protocol 0.9). Case-sensitive,
# matching the XSD enumeration; a wrong-case value (`Daily`) is invalid.
protocol_changefreq_values <- c(
  "always",
  "hourly",
  "daily",
  "weekly",
  "monthly",
  "yearly",
  "never"
)

# The dates of one document's rows as POSIXct. `feed` is the variant of the feed
# they come from (feed_variant()), NULL for an XML sitemap: an RSS date is
# RFC 822, every other one is W3C (#87).
parse_row_dates <- function(raw, feed = NULL) {
  if (identical(feed, "rss2.0")) {
    return(parse_rfc822(raw))
  }
  parse_lastmod(raw)
}

# The element the `lastmod` column was read from, as a finding names it.
row_date_tag <- function(feed = NULL) {
  if (is.null(feed)) "lastmod" else feed_date_tags[[feed]]
}

# Classify each ORIGINAL `<lastmod>` string into "absent", "invalid",
# "date-only", or "datetime". Reuses parse_lastmod() (R/parse-xml.R) for the
# valid/invalid split so that, RSS dates aside (#93), the parser and this
# validator agree: a value the parser turns into NA is an invalid value here,
# and a date-only one is a W3C date without a time: a day, a month or a year.
# `feed` is as in parse_row_dates(); an RFC 822 date always has a time.
classify_lastmod <- function(raw, feed = NULL) {
  raw <- as.character(raw)
  trimmed <- trim_space(raw)
  out <- rep("absent", length(raw))
  present <- !is.na(trimmed) & nzchar(trimmed)
  if (!any(present)) {
    return(out)
  }
  parsed <- parse_row_dates(raw[present], feed)
  is_date <- grepl("^[0-9-]+$", trimmed[present])
  cls <- rep("datetime", length(parsed))
  cls[is.na(parsed)] <- "invalid"
  cls[!is.na(parsed) & is_date] <- "date-only"
  out[present] <- cls
  out
}

# Document-level URL-count rule. More than `limit` URL entries is a non-fatal
# protocol violation (reading continues; sitemap-spec.md §2 Axis 2). Takes the
# entry COUNT rather than the rows so the text path can share it: there `n` is
# the number of non-blank lines, which is exactly what `parse_sitemap_text()`
# turns into rows.
validate_url_count <- function(n, base, limit) {
  if (is.na(limit) || n <= limit) {
    return(empty_findings())
  }
  document_findings(
    "PROTOCOL_URL_COUNT_EXCEEDED",
    "error",
    base,
    sprintf(
      "Sitemap has %d URL entries; the protocol limit is %d.",
      n,
      limit
    )
  )
}

# The uncompressed-size rule, for the documents of one source, whatever they
# hold: `size` is the length in bytes of each as decoded (R/decode.R), `base`
# its ref. Over the limit is a non-fatal protocol violation; the body is still
# read (sitemap-spec.md §2 Axis 1). Runs apart from the entry rules, which an
# index, a text sitemap or a sitemap without entries does not go through (#67).
validate_doc_size <- function(size, base, limits = protocol_limits()) {
  limit <- limits$max_uncompressed_bytes
  over <- which(size > limit)
  if (length(over) == 0L) {
    return(empty_findings())
  }
  document_findings(
    "PROTOCOL_SIZE_EXCEEDED",
    "error",
    base[over],
    sprintf(
      "Sitemap is %.0f bytes uncompressed; the protocol limit is %.0f.",
      size[over],
      limit
    )
  )
}

# The rule on a source that is one document, with its record.
check_doc_size <- function(src) {
  record_evidence(src$layer_sink, src$base, size_evidence())
  validate_doc_size(src$decoded$size, src$base)
}

# The message for each bad `<priority>`: a present value that will not parse as
# a number reads differently from one that parses but lands outside the range.
priority_message <- function(shown, parsed) {
  ifelse(
    is.na(parsed),
    sprintf(
      "<priority> '%s' is not a number in the permitted range [0.0, 1.0].",
      shown
    ),
    sprintf("<priority> %s is outside the permitted range [0.0, 1.0].", shown)
  )
}

# A PRESENT `<priority>` that will not parse as a number is as much a value
# violation as one outside [0.0, 1.0], and shares its code — the registry maps
# PROTOCOL_PRIORITY_OUT_OF_RANGE to the sibling port's PROTO_PRIORITY_INVALID,
# which fires on `Number.isNaN(numVal) || numVal < 0 || numVal > 1`, so the two
# ports agree on the code and only the message differs.
#
# Presence is read off the RAW column, not the coerced numeric: the parser
# already normalizes an absent, empty, or whitespace-only element to NA
# (ADR-004), so a non-NA raw string with an NA numeric is unambiguously
# "present but not a number". Guarding on the numeric alone — the old
# `!is.na(pri)` — collapsed those two cases and made `priority` the only
# bounded field with no protocol-layer message, while `changefreq` and
# `lastmod` each produced one alongside the generic SCHEMA_INVALID
# (SITE-prnqukft).
validate_priority_values <- function(rows, base) {
  raw <- as.character(rows$priority)
  pri <- suppressWarnings(as.numeric(raw))
  bad <- which(!is.na(raw) & (is.na(pri) | pri < 0 | pri > 1))
  shown <- trim_space(raw[bad])
  entry_findings(
    "PROTOCOL_PRIORITY_OUT_OF_RANGE",
    "info",
    base,
    bad,
    shown,
    priority_message(shown_value(shown), pri[bad])
  )
}

validate_changefreq_values <- function(rows, base) {
  cf <- rows$changefreq
  bad <- which(!is.na(cf) & !(cf %in% protocol_changefreq_values))
  entry_findings(
    "PROTOCOL_CHANGEFREQ_INVALID",
    "info",
    base,
    bad,
    cf[bad],
    sprintf(
      "<changefreq> '%s' is not one of: %s.",
      shown_value(cf[bad]),
      toString(protocol_changefreq_values)
    )
  )
}

validate_lastmod_values <- function(rows, base, feed = NULL) {
  lm <- as.character(rows$lastmod)
  cls <- classify_lastmod(lm, feed)
  tag <- row_date_tag(feed)
  format <- if (identical(feed, "rss2.0")) "RFC 822" else "W3C"
  invalid <- which(cls == "invalid")
  date_only <- which(cls == "date-only")
  bind_findings(list(
    entry_findings(
      "PROTOCOL_LASTMOD_INVALID",
      "warning",
      base,
      invalid,
      lm[invalid],
      sprintf(
        "<%s> '%s' is not a valid %s Date-Time value.",
        tag,
        shown_value(trim_space(lm[invalid])),
        format
      )
    ),
    entry_findings(
      "PROTOCOL_LASTMOD_DATE_ONLY",
      "info",
      base,
      date_only,
      lm[date_only],
      sprintf(
        "<%s> '%s' is date-only; including a time is recommended.",
        tag,
        trim_space(lm[date_only])
      ),
      is_strict_only = TRUE
    )
  ))
}

# Per-tag raw-byte limits of the Yandex data-limit guard (sitemap-spec
# §12.5/§12.7). The 100 bytes of the optional tags are documented as the largest
# allowed size, so exactly 100 is fine. The 1,500 of <loc> come from Yandex's
# checker, which already warned at 1,500 (#88).
protocol_tag_byte_limits <- function() {
  c(loc = 1500L, lastmod = 100L, changefreq = 100L, priority = 100L)
}

# Yandex per-tag byte guard (sitemap-spec §12.5/§12.7): "Data limit exceeded in
# tag X" fires on over-long RAW tag content - distinct from
# PROTOCOL_SIZE_EXCEEDED (whole-file 50 MB). yandex ruleset only; warning;
# provenance advisory (never a hard failure). Baseline / google / bing emit
# nothing (byte-identical). Measures raw byte length; the !is.na guard keeps
# absent (NA) tags from being counted.
validate_tag_data_limits <- function(rows, base, ruleset = NULL) {
  if (!identical(loc_scope_engine(ruleset), "yandex")) {
    return(empty_findings())
  }
  limits <- protocol_tag_byte_limits()
  bind_findings(lapply(names(limits), function(tag) {
    vals <- as.character(rows[[tag]])
    bytes <- nchar(vals, type = "bytes")
    allowed <- limits[[tag]] - (tag == "loc")
    over <- which(!is.na(vals) & bytes > allowed)
    entry_findings(
      "PROTOCOL_TAG_DATA_LIMIT_EXCEEDED",
      "warning",
      base,
      over,
      vals[over],
      sprintf(
        "Data limit exceeded in tag <%s>: %d raw bytes (limit %d).",
        tag,
        bytes[over],
        limits[[tag]]
      )
    )
  }))
}

# Per-entry field-value rules: priority range, changefreq enum, and lastmod
# format. Reads the FAITHFUL row tibble (ADR-004): `lastmod` and `priority` are
# the raw `<lastmod>`/`<priority>` strings. Returns a (possibly empty)
# protocol-findings tibble.
validate_field_values <- function(rows, base, feed = NULL) {
  bind_findings(list(
    validate_priority_values(rows, base),
    validate_changefreq_values(rows, base),
    validate_lastmod_values(rows, base, feed)
  ))
}

# Corpus-level lastmod-honesty heuristic (sitemap-spec.md §4.1). It scans ALL
# dated entries of one sitemap, so it is document-level, not per-entry. The raw
# `lastmod` column is parsed to POSIXct once here (parse-once, use-late;
# ADR-004).
validate_lastmod_corpus <- function(rows, base, limits, feed = NULL) {
  lastmod <- parse_row_dates(rows$lastmod, feed)
  dated <- lastmod[!is.na(lastmod)]
  if (length(dated) < 2L) {
    return(empty_findings())
  }
  # A year or a month reads as its first day, but is not the same value.
  size <- nchar(trim_space(as.character(rows$lastmod[!is.na(lastmod)])))
  counts <- table(paste(as.numeric(dated), pmin(size, 10L)))
  if (max(counts) / length(dated) < limits$lastmod_identical_ratio) {
    return(empty_findings())
  }
  document_findings(
    "PROTOCOL_LASTMOD_ALL_IDENTICAL",
    "warning",
    base,
    sprintf(
      paste0(
        "%d of %d dated entries share one <%s> value; engines may ",
        "distrust uniformly identical dates."
      ),
      max(counts),
      length(dated),
      row_date_tag(feed)
    )
  )
}
