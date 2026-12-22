# Field-value rules (D.2) read the FAITHFUL row tibble (ADR-004): `lastmod` and
# `priority` arrive as the raw `<lastmod>`/`<priority>` strings, so the original
# text is available where format matters. `priority` is validated against
# `[0.0, 1.0]` by parsing the raw string to numeric once (the parser
# deliberately passes out-of-range values through); `changefreq` against its
# enum on the character column. `lastmod` format is classified directly from the
# raw column (`classify_lastmod()`), distinguishing malformed and date-only
# values that a POSIXct coercion would have collapsed; the corpus heuristics
# parse the raw column to POSIXct once internally. The uncompressed `byte_size`
# and the `fetched_at` time are external to the rows and gate
# `PROTOCOL_SIZE_EXCEEDED` and `PROTOCOL_LASTMOD_LOOKS_GENERATED` respectively.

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

# Classify each ORIGINAL `<lastmod>` string into "absent", "invalid",
# "date-only", or "datetime". Reuses parse_lastmod() (R/parse-xml.R) for the
# valid/invalid split so the parser and this validator can never diverge: a
# value the parser turns into NA is exactly an invalid value here, and the
# date-only form is the one the parser accepts as a bare `YYYY-MM-DD`.
classify_lastmod <- function(raw) {
  raw <- as.character(raw)
  trimmed <- trimws(raw)
  out <- rep("absent", length(raw))
  present <- !is.na(trimmed) & nzchar(trimmed)
  if (!any(present)) {
    return(out)
  }
  parsed <- parse_lastmod(raw[present])
  is_date <- grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", trimmed[present])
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
    return(empty_protocol_findings())
  }
  protocol_document_finding(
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

# Document-level uncompressed-size rule. `byte_size` is the uncompressed byte
# count of the source document (NA skips the check). Over `limit` is a non-fatal
# protocol violation; the body is still read (sitemap-spec.md §2 Axis 1).
validate_doc_size <- function(byte_size, base, limit) {
  if (is.na(byte_size) || is.na(limit) || byte_size <= limit) {
    return(empty_protocol_findings())
  }
  protocol_document_finding(
    "PROTOCOL_SIZE_EXCEEDED",
    "error",
    base,
    sprintf(
      "Sitemap is %.0f bytes uncompressed; the protocol limit is %.0f.",
      byte_size,
      limit
    )
  )
}

# The message for one bad `<priority>`: a present value that will not parse as
# a number reads differently from one that parses but lands outside the range.
priority_message <- function(shown, parsed) {
  if (is.na(parsed)) {
    return(sprintf(
      "<priority> '%s' is not a number in the permitted range [0.0, 1.0].",
      shown
    ))
  }
  sprintf("<priority> %s is outside the permitted range [0.0, 1.0].", shown)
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
  out <- list()
  raw <- as.character(rows$priority)
  pri <- suppressWarnings(as.numeric(raw))
  bad_pri <- which(!is.na(raw) & (is.na(pri) | pri < 0 | pri > 1))
  for (j in bad_pri) {
    shown <- trimws(raw[j])
    out[[length(out) + 1L]] <- protocol_url_finding(
      "PROTOCOL_PRIORITY_OUT_OF_RANGE",
      "error",
      "entry",
      base,
      j,
      shown,
      priority_message(shown, pri[j])
    )
  }
  out
}

validate_changefreq_values <- function(rows, base) {
  out <- list()
  cf <- rows$changefreq
  bad_cf <- which(!is.na(cf) & !(cf %in% protocol_changefreq_values))
  for (j in bad_cf) {
    out[[length(out) + 1L]] <- protocol_url_finding(
      "PROTOCOL_CHANGEFREQ_INVALID",
      "error",
      "entry",
      base,
      j,
      cf[j],
      sprintf(
        "<changefreq> '%s' is not one of: %s.",
        cf[j],
        toString(protocol_changefreq_values)
      )
    )
  }
  out
}

validate_lastmod_values <- function(rows, base) {
  out <- list()
  lm <- rows$lastmod
  cls <- classify_lastmod(lm)
  for (j in which(cls == "invalid")) {
    out[[length(out) + 1L]] <- protocol_url_finding(
      "PROTOCOL_LASTMOD_INVALID",
      "error",
      "entry",
      base,
      j,
      as.character(lm[j]),
      sprintf(
        "<lastmod> '%s' is not a valid W3C Date-Time value.",
        trimws(as.character(lm[j]))
      )
    )
  }
  for (j in which(cls == "date-only")) {
    out[[length(out) + 1L]] <- protocol_url_finding(
      "PROTOCOL_LASTMOD_DATE_ONLY",
      "info",
      "entry",
      base,
      j,
      as.character(lm[j]),
      sprintf(
        "<lastmod> '%s' is date-only; including a time is recommended.",
        trimws(as.character(lm[j]))
      ),
      is_strict_only = TRUE
    )
  }
  out
}

# Per-tag raw-byte ceilings for the Yandex data-limit guard (sitemap-spec
# §12.5/§12.7): ~1,500 raw bytes for <loc>, ~100 for the optional metadata tags.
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
    return(empty_protocol_findings())
  }
  limits <- protocol_tag_byte_limits()
  out <- list()
  for (tag in names(limits)) {
    vals <- as.character(rows[[tag]])
    bytes <- nchar(vals, type = "bytes")
    over <- which(!is.na(vals) & bytes >= limits[[tag]])
    for (j in over) {
      out[[length(out) + 1L]] <- protocol_url_finding(
        "PROTOCOL_TAG_DATA_LIMIT_EXCEEDED",
        "warning",
        "entry",
        base,
        j,
        vals[j],
        sprintf(
          "Data limit exceeded in tag <%s>: %d raw bytes (limit %d).",
          tag,
          bytes[j],
          limits[[tag]]
        )
      )
    }
  }
  if (length(out) == 0L) {
    return(empty_protocol_findings())
  }
  do.call(rbind, out)
}

# Per-entry field-value rules: priority range, changefreq enum, and lastmod
# format. Reads the FAITHFUL row tibble (ADR-004): `lastmod` and `priority` are
# the raw `<lastmod>`/`<priority>` strings. Returns a (possibly empty)
# protocol-findings tibble.
validate_field_values <- function(rows, base) {
  out <- c(
    validate_priority_values(rows, base),
    validate_changefreq_values(rows, base),
    validate_lastmod_values(rows, base)
  )

  if (length(out) == 0L) {
    return(empty_protocol_findings())
  }
  do.call(rbind, out)
}

# Corpus-level lastmod-honesty heuristics (sitemap-spec.md §4.1). These scan
# ALL dated entries of one sitemap, so they are document-level, not per-entry.
# `fetched_at` is the sitemap's fetch/generation time (NA skips the
# looks-generated heuristic). The raw `lastmod` column is parsed to POSIXct once
# here (parse-once, use-late; ADR-004).
lastmod_identical_finding <- function(counts, dated, base, limits) {
  modal_ratio <- max(counts) / length(dated)
  if (modal_ratio < limits$lastmod_identical_ratio) {
    return(NULL)
  }
  protocol_document_finding(
    "PROTOCOL_LASTMOD_ALL_IDENTICAL",
    "warning",
    base,
    sprintf(
      paste0(
        "%d of %d dated entries share one <lastmod> value; engines may ",
        "distrust uniformly identical dates."
      ),
      max(counts),
      length(dated)
    )
  )
}

lastmod_generated_finding <- function(dated, base, fetched_at, limits) {
  if (is.na(fetched_at)) {
    return(NULL)
  }
  near <- abs(as.numeric(dated) - as.numeric(fetched_at)) <=
    limits$lastmod_generated_tolerance
  if (mean(near) < limits$lastmod_identical_ratio) {
    return(NULL)
  }
  protocol_document_finding(
    "PROTOCOL_LASTMOD_LOOKS_GENERATED",
    "info",
    base,
    sprintf(
      paste0(
        "%d of %d dated entries fall within %.0fs of the sitemap's ",
        "fetch time; <lastmod> looks auto-generated, not content-derived."
      ),
      sum(near),
      length(dated),
      limits$lastmod_generated_tolerance
    )
  )
}

validate_lastmod_corpus <- function(rows, base, fetched_at, limits) {
  lastmod <- parse_lastmod(rows$lastmod)
  dated <- lastmod[!is.na(lastmod)]
  out <- list()
  if (length(dated) < 2L) {
    return(empty_protocol_findings())
  }

  counts <- table(as.numeric(dated))
  out <- Filter(
    Negate(is.null),
    list(
      lastmod_identical_finding(counts, dated, base, limits),
      lastmod_generated_finding(dated, base, fetched_at, limits)
    )
  )

  if (length(out) == 0L) {
    return(empty_protocol_findings())
  }
  do.call(rbind, out)
}
