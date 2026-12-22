# Evidence for the five page-scope and lastmod checks only. Keep it separate
# from the layer union: a clean sibling cannot speak for an unread child.
source_check_codes <- c(
  "PROTOCOL_URL_OUT_OF_SCOPE",
  "PROTOCOL_LASTMOD_INVALID",
  "PROTOCOL_LASTMOD_DATE_ONLY",
  "PROTOCOL_LASTMOD_ALL_IDENTICAL",
  "PROTOCOL_LASTMOD_LOOKS_GENERATED"
)

source_check_rows <- function(source, state, reason, complete = TRUE) {
  data.frame(
    source = source,
    code = source_check_codes,
    state = state,
    reason = reason,
    complete = complete
  )
}

# Use faithful values and producer rows BEFORE mode filtering and capping.
# Every present date that failed to parse has one invalid row at this point.
record_source_checks <- function(sink, base, rows, codes, scope, fetched_at) {
  if (is.null(sink)) {
    return(invisible(NULL))
  }
  present <- sum(!is.na(rows$lastmod) & nzchar(trimws(rows$lastmod)))
  dated <- present - sum(codes == "PROTOCOL_LASTMOD_INVALID")
  checks <- source_check_rows(
    base,
    "not-applicable",
    c(
      "No eligible page URLs",
      "No lastmod values",
      "No valid dates",
      "Fewer than two valid dates",
      "Fewer than two valid dates"
    )
  )
  index <- is.null(scope)
  if (index) {
    checks$reason[c(1L, 4L, 5L)] <- "Index lists sitemaps, not pages"
  }
  eligible <- c(
    isTRUE(scope$eligible),
    present > 0L,
    dated > 0L,
    !index && dated >= 2L,
    !index && dated >= 2L
  )
  checks$state[eligible] <- "passed"
  checks$reason[eligible] <- NA_character_
  if (eligible[1L] && !scope$origin) {
    checks[1L, c("state", "reason", "complete")] <- list(
      "missing-context",
      "No sitemap origin",
      FALSE
    )
  }
  if (eligible[5L] && is.na(fetched_at)) {
    checks[5L, c("state", "reason", "complete")] <- list(
      "missing-context",
      "No fetch time",
      FALSE
    )
  }
  checks$state[checks$code %in% codes] <- "fired"
  sink$checks[[length(sink$checks) + 1L]] <- checks
  invisible(NULL)
}

checked_index_lastmod <- function(children, src) {
  dates <- validate_index_lastmod(children, src$base)
  record_source_checks(
    src$layer_sink,
    src$base,
    children,
    dates$code,
    NULL,
    NA
  )
  dates
}

# The tree also names children that never supplied protocol rows, including
# transport failures with no fetch metadata. Retain rejected visits even if
# another visit to the same URL succeeded.
record_index_checks <- function(sink, tree, codes, base) {
  observed <- vapply(sink$checks, function(x) x$source[1L], character(1))
  missing <- tree$status == "rejected" | !tree$sitemap_url %in% observed
  for (i in which(missing)) {
    reason <- tree$reason[i]
    if (is.na(reason)) {
      reason <- "No page rows validated"
    }
    sink$checks[[length(sink$checks) + 1L]] <- source_check_rows(
      tree$sitemap_url[i],
      "blocked",
      reason,
      FALSE
    )
  }
  limits <- intersect(
    c(index_budget_codes, "INDEX_CHILD_COUNT_EXCEEDED"),
    codes
  )
  if (length(limits) > 0L) {
    sink$checks[[length(sink$checks) + 1L]] <- source_check_rows(
      base,
      "blocked",
      toString(limits),
      FALSE
    )
  }
}

stamp_source_checks <- function(findings, src, mode) {
  checks <- src$layer_sink$checks
  if (length(checks) == 0L) {
    if (identical(src$format, "text")) {
      checks <- source_check_rows(
        src$base,
        "not-applicable",
        "Text line checks only"
      )
    } else {
      reason <- if (nrow(findings)) findings$code[1L] else "No document checks"
      checks <- source_check_rows(src$base, "blocked", reason, FALSE)
    }
  } else {
    # Streaming visits leaves in traversal order, retained rows in URL order.
    checks <- do.call(rbind, checks)
    checks <- checks[order(checks$source, method = "radix"), ]
    rownames(checks) <- NULL
    if (identical(mode, "non-strict")) {
      strict <- checks$code == "PROTOCOL_LASTMOD_DATE_ONLY" &
        checks$state %in% c("passed", "fired")
      checks$state[strict] <- "not-applicable"
      checks$reason[strict] <- "Strict mode only"
    }
  }
  attr(findings, "source_checks") <- checks
  findings
}

failed_source_findings <- function(source, cnd, mode, ruleset = NULL) {
  part <- validate_failure_finding(source, cnd)
  stamp_source_checks(
    assemble_findings(list(part), mode, ruleset),
    list(base = source$normalized_url[[1L]]),
    mode
  )
}

findings_source_checks <- function(findings) {
  attr(findings, "source_checks", exact = TRUE)
}
