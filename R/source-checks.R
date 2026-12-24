# Evidence for the four page-scope and lastmod checks only. Keep it separate
# from the layer union: a clean sibling cannot speak for an unread child.
source_check_codes <- c(
  "PROTOCOL_URL_OUT_OF_SCOPE",
  "PROTOCOL_LASTMOD_INVALID",
  "PROTOCOL_LASTMOD_DATE_ONLY",
  "PROTOCOL_LASTMOD_ALL_IDENTICAL"
)

# Why an index has no page checks.
source_check_index_reason <- "Index lists sitemaps, not pages"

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
record_source_checks <- function(sink, base, rows, codes, scope) {
  if (is.null(sink)) {
    return(invisible(NULL))
  }
  present <- sum(!is.na(rows$lastmod) & nzchar(trim_space(rows$lastmod)))
  dated <- present - sum(codes == "PROTOCOL_LASTMOD_INVALID")
  checks <- source_check_rows(
    base,
    "not-applicable",
    c(
      "No eligible page URLs",
      "No lastmod values",
      "No valid dates",
      "Fewer than two valid dates"
    )
  )
  index <- is.null(scope)
  if (index) {
    checks$reason[c(1L, 4L)] <- source_check_index_reason
  }
  eligible <- c(
    isTRUE(scope$eligible),
    present > 0L,
    dated > 0L,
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
    NULL
  )
  dates
}

record_blocked_checks <- function(sink, source, reason) {
  if (!is.null(sink)) {
    sink$checks[[length(sink$checks) + 1L]] <- source_check_rows(
      source,
      "blocked",
      reason,
      FALSE
    )
  }
}

# Collected leaves are grouped by final URL, streamed leaves by visit.
# When redirects converge, entry checks combine by final URL on both paths.
# Neither path proves the same per-document corpus check in this case.
combine_redirect_checks <- function(sink, observed, leaves) {
  repeated <- unique(leaves[duplicated(leaves)])
  for (url in repeated) {
    i <- which(observed == url)
    if (!length(i)) {
      next
    }
    visits <- sink$checks[i]
    checks <- visits[[1L]]
    for (visit in visits[-1L]) {
      take <- visit$state == "fired" | checks$state == "not-applicable"
      checks[take, ] <- visit[take, ]
    }
    checks[4L, c("state", "reason", "complete")] <- list(
      "blocked",
      "Multiple visits share this final URL",
      FALSE
    )
    sink$checks[[i[1L]]] <- checks
    sink$checks[i[-1L]] <- list(NULL)
  }
  sink$checks <- Filter(Negate(is.null), sink$checks)
}

# The tree also names children that never supplied protocol rows, including
# transport failures with no fetch metadata. Retain rejected visits even if
# another visit to the same URL succeeded.
record_index_checks <- function(sink, ex, base) {
  tree <- ex$tree
  observed <- vapply(sink$checks, function(x) x$source[1L], character(1))
  nested <- outcome_field(outcomes_of_kind(ex$outcomes, "nested"), "final")
  accepted <- tree$status == "accepted"
  leaves <- tree$sitemap_url[accepted & !tree$sitemap_url %in% nested]
  if (anyDuplicated(leaves)) {
    combine_redirect_checks(sink, observed, leaves)
  }
  missing <- !accepted | !tree$sitemap_url %in% observed
  for (i in which(missing)) {
    url <- tree$sitemap_url[i]
    if (!accepted[i]) {
      if (tree$reason[i] %in% c("blocked", "cycle", "depth-exceeded")) {
        url <- refused_source_ref(url)
      }
      record_blocked_checks(sink, url, tree$reason[i])
      next
    }
    checks <- source_check_rows(url, "not-applicable", "No page rows")
    if (url %in% nested) {
      checks$reason <- source_check_index_reason
      checks[2:3, c("state", "reason", "complete")] <- list(
        "blocked",
        "Nested index dates were not validated",
        FALSE
      )
    }
    sink$checks[[length(sink$checks) + 1L]] <- checks
  }
  limits <- index_truncation_codes(ex$outcomes)
  if (length(limits) > 0L) {
    record_blocked_checks(
      sink,
      index_budget_subject_ref(base),
      toString(limits)
    )
  }
}

# The four checks' states on one source. `findings` are the source's own, after
# the mode was applied: the first code explains a source that recorded nothing.
source_checks_table <- function(findings, src, mode) {
  checks <- src$layer_sink$checks
  if (length(checks) == 0L) {
    if (identical(src$format, "text")) {
      checks <- source_check_rows(
        src$base,
        "not-applicable",
        "Text line checks only"
      )
    } else {
      codes <- findings$code
      # A member's encoding does not explain why an archive gave no rows.
      if (identical(src$kind, "archive")) {
        codes <- codes[order(startsWith(codes, "ENCODING_"))]
      }
      reason <- if (length(codes)) codes[1L] else "No document checks"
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
  checks
}

# Put one source's run manifest on its assembled findings, from what its sink
# recorded. Every source passes here once, whether it was read or failed.
stamp_source_manifest <- function(findings, src, mode, ruleset = NULL) {
  run_manifest_stamp(
    findings,
    run_manifest(
      ruleset,
      checks = source_checks_table(findings, src, mode),
      evidence = sink_evidence(src$layer_sink, mode),
      layers = src$layer_sink$layers,
      loc_check = source_loc_check(src),
      archive_encoding = src$layer_sink$archive_encoding
    )
  )
}

# Whether the encoding checks covered an archive. TRUE: they ran on every
# sitemap member. FALSE: some member was never read. NA: the archive holds no
# sitemap. NULL: the source is not an archive. Kept in the run manifest, because
# a clean member leaves no finding to prove it was checked.
record_archive_encoding <- function(sink, covered) {
  if (!is.null(sink)) {
    sink$archive_encoding <- covered
  }
}

# The same answer for an extracted archive. A rejected member was never opened,
# and a sparse one that was not put back together was never read.
archive_encoding_covered <- function(res) {
  rejected <- length(res$unsafe_names) + length(res$undecodable_names)
  if (rejected > 0L || res$sparse) {
    return(FALSE)
  }
  if (length(res$encodings) > 0L) TRUE else NA
}

# An archive that failed as a whole. Its bytes may never have been inflated, so
# short of an archive's own condition only its name says what it is.
record_unread_archive <- function(sink, source, cnd) {
  named <- isTRUE(source$is_local_file[[1L]]) &&
    grepl("\\.(tar\\.gz|tgz)$", source$normalized_url[[1L]], ignore.case = TRUE)
  if (named || inherits(cnd, "sitemapr_archive_limit")) {
    record_archive_encoding(sink, FALSE)
  }
}

# One archive with an unread member outweighs any number of covered ones, and
# an archive without sitemaps has no say beside one that has them.
archive_encoding_union <- function(covered) {
  covered <- unlist(covered)
  if (is.null(covered) || all(is.na(covered))) {
    return(covered[1L])
  }
  all(covered, na.rm = TRUE)
}

failed_source_findings <- function(source, cnd, mode, ruleset = NULL) {
  part <- validate_failure_finding(source, cnd)
  sink <- layer_sink_new()
  record_evidence(
    sink,
    source$normalized_url[[1L]],
    failed_source_evidence(
      source_failure_code(cnd),
      isTRUE(source$is_local_file[[1L]])
    )
  )
  record_unread_archive(sink, source, cnd)
  stamp_source_manifest(
    assemble_findings(list(part), mode, ruleset),
    list(base = source$normalized_url[[1L]], layer_sink = sink),
    mode,
    ruleset
  )
}
