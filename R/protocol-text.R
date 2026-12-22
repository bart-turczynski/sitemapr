# Text sitemaps take a DEDICATED path (sitemap-spec.md §7.2; SPEC §18), never
# the XML rows path: `validate_text_protocol()` reads the RAW document text, not
# the parsed rows, because the row tibble has already dropped blank lines and
# line numbers (R/parse-text.R). It is a standalone producer parallel to
# `validate_protocol()`; the Layer F assembler routes text sources to it. The
# two document-wide rules that do not depend on parsed markup — the URL-count
# cap and byte-identical duplicate detection — are reported under the SAME
# codes on both paths (`PROTOCOL_URL_COUNT_EXCEEDED`, `PROTOCOL_DUPLICATE_LOC`)
# so the format never changes a finding's identity.

# --- Text-sitemap rules (D.5) ------------------------------------------------

# Text-sitemap evidence: like finding_evidence() but the excerpt is clamped to
# the contract's tighter 200-char cap for text lines (findings-contract.md;
# sitemap-spec.md §7.2) and the 1-based line number is always recorded.
protocol_text_evidence <- function(excerpt, line) {
  if (!is.na(excerpt)) {
    excerpt <- substr(excerpt, 1L, 200L)
  }
  list(excerpt = excerpt, line = as.integer(line), column = NA_integer_)
}

# One text-sitemap finding row, scoped to a 1-based line via the `#line:<n>`
# subject_ref fragment (findings-contract.md). A text line is an `entry`.
protocol_text_finding <- function(
  code,
  severity,
  base,
  line,
  excerpt,
  message,
  is_strict_only = FALSE
) {
  protocol_findings(
    code = code,
    severity = severity,
    subject_type = "entry",
    subject_ref = protocol_ref_fragment(base, paste0("#line:", line)),
    message = message,
    evidence = list(protocol_text_evidence(excerpt, line)),
    is_strict_only = is_strict_only
  )
}

#' Validate a text sitemap against protocol/semantic rules (Layer D)
#'
#' The text-format counterpart of `validate_protocol()` and a standalone
#' finding-producer: text sitemaps never go through the XML rows path
#' (sitemap-spec.md §7.2). It reads the RAW document because the parsed row
#' tibble has already dropped blank lines and line numbers (R/parse-text.R).
#'
#' Each line (split on `\n` / `\r\n` / `\r`, matching the parser, then trimmed)
#' is checked: a blank/whitespace-only line emits a strict-only
#' `PROTOCOL_TEXT_BLANK_LINE` `info`; a non-absolute line emits
#' `PROTOCOL_URL_NOT_ABSOLUTE`; an absolute line whose host is lost only to an
#' invalid port emits `PROTOCOL_URL_BAD_PORT`; any other absolute line missing
#' a host emits `PROTOCOL_URL_NO_HOST`; an over-long line emits
#' `PROTOCOL_TEXT_URL_TOO_LONG`;
#' an absolute line byte-identical to an earlier one emits
#' `PROTOCOL_DUPLICATE_LOC`. Findings are scoped to their 1-based line via the
#' `#line:<n>` subject_ref and carry a ≤ 200-char excerpt. The document-level
#' `PROTOCOL_URL_COUNT_EXCEEDED` rule is shared with the XML path. Like the XML
#' producer it does not assemble the final contract (no `mode`, filtering,
#' dedup, or sort — those are Layer F).
#'
#' @param text The raw text-sitemap document: a character string/vector or raw
#'   bytes (decoded as UTF-8), the same input `parse_sitemap_text()` accepts.
#' @param subject_ref The document-level sitemap-URL base for each finding's
#'   `subject_ref`. `NA` yields fragment-only refs.
#' @param limits Layer D limit thresholds; see `protocol_limits()`. Only
#'   `max_url_count` applies to the text format.
#' @return A protocol-findings tibble (zero rows when every line conforms).
#' @keywords internal
#' @noRd
# Strict-only blank-line findings for a text sitemap.
text_blank_findings <- function(blank, subject_ref) {
  out <- list()
  for (i in which(blank)) {
    out[[length(out) + 1L]] <- protocol_text_finding(
      "PROTOCOL_TEXT_BLANK_LINE",
      "info",
      subject_ref,
      i,
      NA_character_,
      sprintf(
        "Line %d is blank; blank lines are skipped (reported only in strict).",
        i
      ),
      is_strict_only = TRUE
    )
  }
  out
}

# Non-absolute text lines get a single clear finding; the host/length checks
# assume an absolute http(s) URL.
text_not_absolute_findings <- function(url_idx, vals, kind, subject_ref) {
  out <- list()
  for (k in which(kind != "http(s)")) {
    i <- url_idx[k]
    out[[length(out) + 1L]] <- protocol_text_finding(
      "PROTOCOL_URL_NOT_ABSOLUTE",
      "error",
      subject_ref,
      i,
      vals[k],
      sprintf("Line %d: '%s' is not an absolute http/https URL.", i, vals[k])
    )
  }
  out
}

# The host component of each absolute http(s) text line, `""` when absent.
# Parsed once per document and shared by the host/length and duplicate checks
# so a 50,000-line sitemap costs one `parse_url_adapter()` call, not two.
text_absolute_hosts <- function(vals) {
  if (length(vals) == 0L) {
    return(character(0))
  }
  host <- as.character(parse_url_adapter(vals)$host)
  host[is.na(host)] <- ""
  host
}

# Host/length checks over the absolute http(s) text lines (`abs_k` indexes into
# `vals`/`url_idx`; `hosts` is `text_absolute_hosts(vals[abs_k])`).
text_absolute_findings <- function(url_idx, abs_k, vals, hosts, subject_ref) {
  out <- list()
  bad_port <- loc_bad_port(vals[abs_k], !nzchar(hosts))
  for (m in seq_along(abs_k)) {
    i <- url_idx[abs_k[m]]
    l <- vals[abs_k[m]]
    if (bad_port[m]) {
      out[[length(out) + 1L]] <- protocol_text_finding(
        "PROTOCOL_URL_BAD_PORT",
        "error",
        subject_ref,
        i,
        l,
        sprintf("Line %d: '%s' has an invalid port.", i, l)
      )
      next
    }
    if (!nzchar(hosts[m])) {
      out[[length(out) + 1L]] <- protocol_text_finding(
        "PROTOCOL_URL_NO_HOST",
        "error",
        subject_ref,
        i,
        l,
        sprintf("Line %d: '%s' has no host component.", i, l)
      )
      next
    }
    if (nchar(l) >= 2048L) {
      out[[length(out) + 1L]] <- protocol_text_finding(
        "PROTOCOL_TEXT_URL_TOO_LONG",
        "warning",
        subject_ref,
        i,
        l,
        sprintf(
          "Line %d: URL is %d characters; sitemap URLs must be under 2048.",
          i,
          nchar(l)
        )
      )
    }
  }
  out
}

# Byte-identical repeat detection over the absolute, host-bearing text lines,
# the text-format counterpart of `loc_duplicate_findings()`'s plain-duplicate
# tier: same code, same `warning` severity, each repeat flagged against its own
# line. Only that tier is ported — the canonical-equivalence tier
# (`PROTOCOL_URL_EQUIVALENT`) has no text counterpart in the sibling port, so
# adding one here would put the two ports' text goldens out of joint.
text_duplicate_findings <- function(url_idx, abs_k, vals, hosts, subject_ref) {
  out <- list()
  lines <- vals[abs_k]
  first <- first_occurrence(lines, nzchar(hosts))
  for (m in which(first < seq_along(lines))) {
    i <- url_idx[abs_k[m]]
    l <- lines[m]
    prior <- url_idx[abs_k[first[m]]]
    out[[length(out) + 1L]] <- protocol_text_finding(
      "PROTOCOL_DUPLICATE_LOC",
      "warning",
      subject_ref,
      i,
      l,
      sprintf("Line %d: URL is byte-identical to line %d.", i, prior)
    )
  }
  out
}

validate_text_protocol <- function(
  text,
  subject_ref = NA_character_,
  limits = protocol_limits()
) {
  validate_text_lines(text_sitemap_lines(text), subject_ref, limits)
}

validate_text_lines <- function(
  lines,
  subject_ref,
  limits = protocol_limits()
) {
  # Undecodable lines are parse problems, neither blank lines nor URLs.
  trimmed <- trimws(lines)
  blank <- !nzchar(trimmed, keepNA = TRUE)

  out <- text_blank_findings(blank, subject_ref)

  url_idx <- which(!blank)
  if (length(url_idx) == 0L) {
    if (length(out) == 0L) {
      return(empty_protocol_findings())
    }
    return(do.call(rbind, out))
  }

  vals <- trimmed[url_idx]
  kind <- loc_absoluteness(vals)
  abs_k <- which(kind == "http(s)")
  hosts <- text_absolute_hosts(vals[abs_k])

  # The count rule is document-level, so it takes every URL line — including
  # the malformed and repeated ones, matching the XML path where `nrow(rows)`
  # counts entries rather than conformant entries.
  parts <- c(
    out,
    text_not_absolute_findings(url_idx, vals, kind, subject_ref),
    text_absolute_findings(url_idx, abs_k, vals, hosts, subject_ref),
    text_duplicate_findings(url_idx, abs_k, vals, hosts, subject_ref),
    list(validate_url_count(
      length(url_idx),
      subject_ref,
      limits$max_url_count
    ))
  )

  parts <- parts[vapply(parts, nrow, integer(1)) > 0L]
  if (length(parts) == 0L) {
    return(empty_protocol_findings())
  }
  do.call(rbind, parts)
}
