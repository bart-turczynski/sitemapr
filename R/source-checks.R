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
# `found` are the findings on `rows`. A page can be out of scope under some
# rulesets only: `fired_under` of the sink keeps those of each source, and
# source_checks_table() gives each ruleset its own state.
record_source_checks <- function(sink, base, rows, found, scope) {
  if (is.null(sink)) {
    return(invisible(NULL))
  }
  marks <- found[["rulesets"]][found$code == "PROTOCOL_URL_OUT_OF_SCOPE"]
  codes <- found$code
  if (length(marks) > 0L && !anyNA(marks)) {
    codes <- setdiff(codes, "PROTOCOL_URL_OUT_OF_SCOPE")
    sink$fired_under[[base]] <- union(sink$fired_under[[base]], marks)
  }
  present <- sum(!is.na(rows$lastmod) & nzchar(trim_space(rows$lastmod)))
  dated <- present - sum(found$code == "PROTOCOL_LASTMOD_INVALID")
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
  add_entry(sink$checks, checks)
  invisible(NULL)
}

checked_index_lastmod <- function(children, src) {
  dates <- validate_index_lastmod(children, src$base)
  record_source_checks(
    src$layer_sink,
    src$base,
    children,
    dates,
    NULL
  )
  dates
}

record_blocked_checks <- function(sink, source, reason) {
  if (!is.null(sink)) {
    add_entry(
      sink$checks,
      source_check_rows(source, "blocked", reason, FALSE)
    )
  }
}

# Children that redirect to one URL are checked visit by visit. They share one
# set of outcomes at that URL: a check that fired for a visit fired, and one
# that applied to a visit applied.
combine_redirect_checks <- function(sink, observed, leaves) {
  recorded <- entry_list(sink$checks)
  repeated <- unique(leaves[duplicated(leaves)])
  for (url in repeated) {
    i <- which(observed == url)
    if (!length(i)) {
      next
    }
    visits <- recorded[i]
    checks <- visits[[1L]]
    for (visit in visits[-1L]) {
      take <- visit$state == "fired" | checks$state == "not-applicable"
      checks[take, ] <- visit[take, ]
    }
    recorded[[i[1L]]] <- checks
    recorded[i[-1L]] <- list(NULL)
  }
  sink$checks <- new_entries()
  for (checks in Filter(Negate(is.null), recorded)) {
    add_entry(sink$checks, checks)
  }
}

# The tree also names children that never supplied protocol rows, including
# transport failures with no fetch metadata. Retain rejected visits even if
# another visit to the same URL succeeded.
record_index_checks <- function(sink, ex, base) {
  tree <- ex$tree
  recorded <- entry_list(sink$checks)
  observed <- vapply(recorded, function(x) x$source[1L], character(1))
  # By visit, for a child and a nested index can have one final URL.
  kinds <- outcome_field(index_tree_outcomes(ex$outcomes), "kind")
  nested <- kinds == "nested"
  accepted <- tree$status == "accepted"
  leaves <- tree$sitemap_url[accepted & !nested]
  if (anyDuplicated(leaves)) {
    combine_redirect_checks(sink, observed, leaves)
  }
  missing <- !accepted | nested | !tree$sitemap_url %in% observed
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
    if (nested[i]) {
      checks$reason <- source_check_index_reason
      checks[2:3, c("state", "reason", "complete")] <- list(
        "blocked",
        "Nested index dates were not validated",
        FALSE
      )
    }
    add_entry(sink$checks, checks)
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

# Dates and addresses inside an XML entity were not read, so a check that found
# nothing around them has not passed. `hidden` is that of layer_sink_new().
block_hidden_checks <- function(checks, hidden) {
  sources <- ls(hidden, all.names = TRUE)
  if (length(sources) == 0L) {
    return(checks)
  }
  address <- sources[vapply(sources, function(x) hidden[[x]], NA)]
  unread <- ifelse(
    checks$code == "PROTOCOL_URL_OUT_OF_SCOPE",
    checks$source %in% address,
    checks$source %in% sources
  )
  open <- checks$state == "passed" |
    (checks$state == "not-applicable" &
      checks$reason != source_check_index_reason)
  checks[which(unread & open), c("state", "reason", "complete")] <- list(
    "blocked",
    evidence_hidden,
    FALSE
  )
  checks
}

# What a sink recorded of the four checks, as one table, NULL for nothing.
# Streaming visits leaves in traversal order, retained rows in URL order.
recorded_checks <- function(sink) {
  if (sink$checks$n == 0L) {
    return(NULL)
  }
  checks <- do.call(rbind, entry_list(sink$checks))
  checks <- checks[order(checks$source, method = "radix"), ]
  rownames(checks) <- NULL
  checks
}

# The page scope of the sources where it was broken under some rulesets, for the
# ruleset `name`. `fired_under` is that of record_source_checks().
fire_scope_checks <- function(checks, fired_under, name) {
  sources <- ls(fired_under, all.names = TRUE)
  fired <- vapply(
    sources,
    function(x) any(marks_ruleset(fired_under[[x]], name)),
    NA
  )
  hit <- checks$code == "PROTOCOL_URL_OUT_OF_SCOPE" &
    checks$state == "passed" &
    checks$source %in% sources[fired]
  checks$state[hit] <- "fired"
  checks
}

# The four checks' states on one source under the ruleset `name`. `checks` is
# recorded_checks() of its sink. `findings` are the source's own under that
# ruleset, after the mode was applied: the first code explains a source that
# recorded nothing.
source_checks_table <- function(findings, src, mode, checks, name) {
  if (is.null(checks)) {
    if (identical(src$decoded$format, "text")) {
      checks <- source_check_rows(
        src$base,
        "not-applicable",
        "Text line checks only"
      )
    } else {
      codes <- findings$code
      # Neither a member's encoding nor the redirects to a document that was
      # read explain why there are no rows.
      aside <- codes == "FETCH_REDIRECT_LIMIT"
      if (!is.null(src$archive)) {
        aside <- aside | startsWith(codes, "ENCODING_")
      }
      codes <- codes[order(aside)]
      reason <- if (length(codes)) codes[1L] else "No document checks"
      checks <- source_check_rows(src$base, "blocked", reason, FALSE)
    }
  } else {
    checks <- fire_scope_checks(checks, src$layer_sink$fired_under, name)
    checks <- block_hidden_checks(checks, src$layer_sink$hidden)
    if (identical(mode, "non-strict")) {
      strict <- checks$code == "PROTOCOL_LASTMOD_DATE_ONLY" &
        checks$state %in% c("passed", "fired")
      checks$state[strict] <- "not-applicable"
      checks$reason[strict] <- "Strict mode only"
    }
  }
  checks
}

# The views of a source that could not be read (R/ruleset-views.R). `meta` is
# its fetch record, NULL where the fetch failed.
failed_source_views <- function(source, cnd, checks, meta = NULL) {
  parts <- list(
    validate_failure_finding(source, cnd),
    redirect_chain_findings(meta)
  )
  sink <- layer_sink_new()
  record_evidence(
    sink,
    source$normalized_url[[1L]],
    failed_source_evidence(
      source_failure_code(cnd),
      isTRUE(source$is_local_file[[1L]])
    )
  )
  source_views(
    parts,
    list(base = source$normalized_url[[1L]], layer_sink = sink),
    checks
  )
}
