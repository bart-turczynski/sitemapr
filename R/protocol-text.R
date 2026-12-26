# Text sitemaps take a DEDICATED path (sitemap-spec.md §7.2; SPEC §18), never
# the XML rows path: `validate_text_protocol()` reads the RAW document text, not
# the parsed rows, because the row tibble has already dropped blank lines and
# line numbers (R/parse-text.R). It is a standalone producer parallel to
# `validate_protocol()`; the Layer F assembler routes text sources to it.
#
# The rules on addresses are those of an XML sitemap (validate_loc_urls()), so
# that a text sitemap gets the same findings whether it is checked directly or
# through an index (#138). Only their place differs, a line instead of an entry,
# and one code: a long address is `PROTOCOL_TEXT_URL_TOO_LONG`.

# --- Text-sitemap rules (D.5) ------------------------------------------------

# Findings on the 1-based lines `line`, scoped via the `#line:<n>` subject_ref
# fragment (findings-contract.md). A text line is an `entry`. The excerpt is
# cut to the contract's tighter 200 characters for text lines
# (sitemap-spec.md §7.2), and the evidence records the line number.
text_line_findings <- function(
  code,
  severity,
  base,
  line,
  excerpt,
  message,
  is_strict_only = FALSE
) {
  if (length(line) == 0L) {
    return(empty_findings())
  }
  build_findings(
    layer = "protocol",
    code = code,
    severity = severity,
    subject_type = "entry",
    subject_ref = protocol_ref_fragment(base, paste0("#line:", line)),
    message = message,
    excerpt = excerpt,
    line = line,
    is_strict_only = is_strict_only,
    excerpt_max = 200L
  )
}

# The findings of validate_loc_urls() on the lines `line`. Its messages start
# with "<loc>", followed by the address in quotes or by what is said of it.
text_loc_findings <- function(code, severity, base, line, excerpt, message) {
  # Without a line, `message` may be the logical(0) of ifelse().
  if (length(line) == 0L) {
    return(empty_findings())
  }
  code[code == "PROTOCOL_URL_TOO_LONG"] <- "PROTOCOL_TEXT_URL_TOO_LONG"
  start <- ifelse(startsWith(message, "<loc> '"), "Line %d:", "Line %d: URL")
  text_line_findings(
    code,
    severity,
    base,
    line,
    excerpt,
    paste0(sprintf(start, line), substring(message, nchar("<loc>") + 1L))
  )
}

# Strict-only blank-line findings for a text sitemap.
text_blank_findings <- function(blank, subject_ref) {
  i <- which(blank)
  text_line_findings(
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

#' Validate a text sitemap against protocol/semantic rules (Layer D)
#'
#' The text-format counterpart of `validate_protocol()` and a standalone
#' finding-producer: text sitemaps never go through the XML rows path
#' (sitemap-spec.md §7.2). It reads the RAW document because the parsed row
#' tibble has already dropped blank lines and line numbers (R/parse-text.R).
#'
#' Each line (split on `\n` / `\r\n` / `\r`, matching the parser, then trimmed)
#' is checked: a blank/whitespace-only line emits a strict-only
#' `PROTOCOL_TEXT_BLANK_LINE` `info`, and any other gets the rules of a `<loc>`
#' (`validate_loc_urls()`). Findings are scoped to their 1-based line via the
#' `#line:<n>` subject_ref and carry a ≤ 200-char excerpt. The document-level
#' `PROTOCOL_URL_COUNT_EXCEEDED` rule is shared with the XML path. Like the XML
#' producer it does not assemble the final contract (no `mode`, filtering,
#' dedup, or sort — those are Layer F).
#'
#' @param text The raw text-sitemap document: a character string/vector or raw
#'   bytes (decoded as UTF-8), the same input `parse_sitemap_text()` accepts.
#' @param subject_ref The document-level sitemap-URL base for each finding's
#'   `subject_ref`. `NA` yields fragment-only refs.
#' @param sitemap_url,rulesets,layer_sink As in `validate_protocol()`.
#' @param limits Layer D limit thresholds; see `protocol_limits()`. Only
#'   `max_url_count` applies to the text format.
#' @return A protocol-findings tibble (zero rows when every line conforms).
#' @keywords internal
#' @noRd
validate_text_protocol <- function(text, subject_ref = NA_character_, ...) {
  validate_text_lines(text_sitemap_lines(text), subject_ref, ...)
}

validate_text_lines <- function(
  lines,
  subject_ref,
  sitemap_url = NA_character_,
  rulesets = ruleset_specs(),
  limits = protocol_limits(),
  layer_sink = NULL
) {
  # Undecodable lines are parse problems, neither blank lines nor URLs.
  trimmed <- trim_space(lines)
  blank <- !nzchar(trimmed, keepNA = TRUE)
  urls <- sum(!blank, na.rm = TRUE)

  scope <- new.env(parent = emptyenv())
  # A line has the number of its row here, and validate_loc_urls() skips the
  # blank and the lost ones.
  rows <- list(loc = trimmed)
  out <- bind_findings(list(
    text_blank_findings(blank, subject_ref),
    validate_loc_urls(
      rows,
      sitemap_url,
      subject_ref,
      rulesets,
      scope,
      text = TRUE
    ),
    # The count rule is document-level, so it takes every URL line — including
    # the malformed and repeated ones, matching the XML path where `nrow(rows)`
    # counts entries rather than conformant entries.
    validate_url_count(urls, subject_ref, limits$max_url_count)
  ))
  record_source_checks(layer_sink, subject_ref, rows, out, scope)
  record_evidence(
    layer_sink,
    subject_ref,
    text_evidence(length(lines) > 0L, urls > 0L, scope$evidence, limits),
    if (anyNA(blank)) lost_lines_evidence(submitted = TRUE)
  )
  out
}
