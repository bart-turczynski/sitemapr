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

# Non-absolute text lines get a single clear finding; the host/length checks
# assume an absolute http(s) URL.
text_not_absolute_findings <- function(url_idx, vals, kind, subject_ref) {
  k <- which(kind != "http(s)")
  text_line_findings(
    "PROTOCOL_URL_NOT_ABSOLUTE",
    "error",
    subject_ref,
    url_idx[k],
    vals[k],
    sprintf(
      "Line %d: '%s' is not an absolute http/https URL.",
      url_idx[k],
      vals[k]
    )
  )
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
# `vals`/`url_idx`; `hosts` is `text_absolute_hosts(vals[abs_k])`). A line gets
# the first rule that applies.
text_absolute_findings <- function(url_idx, abs_k, vals, hosts, subject_ref) {
  i <- url_idx[abs_k]
  l <- vals[abs_k]
  bad_port <- loc_bad_port(l, !nzchar(hosts))
  no_host <- !bad_port & !nzchar(hosts)
  too_long <- !bad_port & !no_host & nchar(l) >= 2048L
  rule <- function(hit, code, severity, message) {
    k <- which(hit)
    findings_at(
      k,
      text_line_findings(
        code,
        severity,
        subject_ref,
        i[k],
        l[k],
        message(i[k], l[k])
      )
    )
  }
  bind_findings_at(list(
    rule(bad_port, "PROTOCOL_URL_BAD_PORT", "error", function(i, l) {
      sprintf("Line %d: '%s' has an invalid port.", i, l)
    }),
    rule(no_host, "PROTOCOL_URL_NO_HOST", "error", function(i, l) {
      sprintf("Line %d: '%s' has no host component.", i, l)
    }),
    rule(too_long, "PROTOCOL_TEXT_URL_TOO_LONG", "warning", function(i, l) {
      sprintf(
        "Line %d: URL is %d characters; sitemap URLs must be under 2048.",
        i,
        nchar(l)
      )
    })
  ))
}

# Byte-identical repeat detection over the absolute, host-bearing text lines,
# the text-format counterpart of `loc_duplicate_findings()`'s plain-duplicate
# tier: same code, same `info` severity, each repeat flagged against its own
# line. Only that tier is ported — the canonical-equivalence tier
# (`PROTOCOL_URL_EQUIVALENT`) has no text counterpart in the sibling port, so
# adding one here would put the two ports' text goldens out of joint.
text_duplicate_findings <- function(url_idx, abs_k, vals, hosts, subject_ref) {
  lines <- vals[abs_k]
  first <- first_occurrence(lines, nzchar(hosts))
  m <- which(first < seq_along(lines))
  i <- url_idx[abs_k[m]]
  text_line_findings(
    "PROTOCOL_DUPLICATE_LOC",
    "info",
    subject_ref,
    i,
    lines[m],
    sprintf(
      "Line %d: URL is byte-identical to line %d.",
      i,
      url_idx[abs_k[first[m]]]
    )
  )
}

validate_text_protocol <- function(
  text,
  subject_ref = NA_character_,
  limits = protocol_limits(),
  layer_sink = NULL
) {
  validate_text_lines(text_sitemap_lines(text), subject_ref, limits, layer_sink)
}

validate_text_lines <- function(
  lines,
  subject_ref,
  limits = protocol_limits(),
  layer_sink = NULL
) {
  # Undecodable lines are parse problems, neither blank lines nor URLs.
  trimmed <- trim_space(lines)
  blank <- !nzchar(trimmed, keepNA = TRUE)

  out <- text_blank_findings(blank, subject_ref)

  url_idx <- which(!blank)
  see <- function(absolute, hosted) {
    record_evidence(
      layer_sink,
      subject_ref,
      text_evidence(
        length(lines) > 0L,
        length(url_idx) > 0L,
        absolute,
        hosted,
        limits
      ),
      if (anyNA(blank)) lost_lines_evidence(submitted = TRUE)
    )
  }
  if (length(url_idx) == 0L) {
    see(FALSE, FALSE)
    return(out)
  }

  vals <- trimmed[url_idx]
  kind <- loc_absoluteness(vals)
  abs_k <- which(kind == "http(s)")
  hosts <- text_absolute_hosts(vals[abs_k])
  see(length(abs_k) > 0L, any(nzchar(hosts)))

  # The count rule is document-level, so it takes every URL line — including
  # the malformed and repeated ones, matching the XML path where `nrow(rows)`
  # counts entries rather than conformant entries.
  bind_findings(list(
    out,
    text_not_absolute_findings(url_idx, vals, kind, subject_ref),
    text_absolute_findings(url_idx, abs_k, vals, hosts, subject_ref),
    text_duplicate_findings(url_idx, abs_k, vals, hosts, subject_ref),
    validate_url_count(length(url_idx), subject_ref, limits$max_url_count)
  ))
}
