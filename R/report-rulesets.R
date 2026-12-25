# The report of an audit that checked several rulesets (#84).
#
# Its findings have one row per problem, with the `rulesets` it falls under
# (R/audit-rulesets.R), and the report keeps that layout. What it adds: a table
# of the checks on which the rules differ, and the verdict on each check under
# every ruleset, from the run manifest. The report of a single ruleset has none
# of this.

# The rulesets of a findings table that names them in its rows, NULL for any
# other.
report_rulesets <- function(findings) {
  if (!is.null(findings[["rulesets"]])) findings_rulesets(findings)
}

# check_verdicts() under each ruleset, by name. A table of one ruleset has one,
# without a name.
report_verdicts <- function(findings) {
  rulesets <- report_rulesets(findings)
  if (is.null(rulesets)) {
    return(list(verdicts_keep_engines(check_verdicts(findings), findings)))
  }
  lapply(stats::setNames(nm = rulesets), function(name) {
    out <- verdicts_keep_engines(check_verdicts(findings, name), findings)
    # The evidence of a table that was changed after the run no longer counts,
    # but which checks a ruleset has does.
    own <- check_reachable(out$ruleset, setdiff(name, run_manifest_baseline))
    out$why[!own & out$verdict == "not-run"] <- "ruleset"
    out
  })
}

# ---- heading -----------------------------------------------------------------

report_hero_rules <- function(findings) {
  rulesets <- report_rulesets(findings)
  if (!is.null(rulesets)) {
    htmltools::tags$span(paste("Rules:", toString(rulesets)))
  }
}

# The rulesets with an error, in words for the status, where others have none.
report_error_rules <- function(findings) {
  rulesets <- report_rulesets(findings)
  bad <- findings$severity %in% c("fatal", "error")
  marks <- unique(findings_row_rulesets(findings)[bad])
  under <- vapply(rulesets, function(x) any(marks_ruleset(marks, x)), NA)
  if (all(under)) "" else paste(" under", toString(rulesets[under]))
}

# ---- findings ----------------------------------------------------------------

# One badge for each ruleset a row falls under. An engine's has the provenance
# of the rule, in words where it is only diagnostic (report_provenance_badge()).
report_rules_badges <- function(code, marks) {
  if (is.null(marks)) {
    return(NULL)
  }
  if (is.na(marks)) {
    marks <- run_manifest_baseline
  }
  lapply(strsplit(marks, ", ", fixed = TRUE)[[1L]], function(name) {
    if (name == run_manifest_baseline) {
      return(htmltools::tags$span(class = "smr-badge smr-ruleset", name))
    }
    provenance <- findings_provenance_for(code, name)
    executable <- provenance %in% report_provenance_executable
    htmltools::tags$span(
      class = paste0(
        "smr-badge smr-ruleset smr-prov-",
        if (executable) "exec" else "diag"
      ),
      title = report_provenance_title(provenance),
      if (executable) {
        name
      } else {
        sprintf("%s: %s (diagnostic)", name, provenance)
      }
    )
  })
}

# The checks with a finding that does not fall under every ruleset at the same
# severity: a row per check, and what each ruleset says of it.
report_differences_section <- function(
  findings,
  verdicts = report_verdicts(findings)
) {
  rulesets <- report_rulesets(findings)
  counts <- report_level_counts(findings, findings_precap_levels(findings))
  counts <- counts[counts$code != "REPORT_TRUNCATED", ]
  if (is.null(rulesets) || nrow(counts) == 0L) {
    return(NULL)
  }
  heading <- htmltools::tags$h2("Where the rules differ")
  codes <- unique(counts$code[counts$rulesets != toString(rulesets)])
  if (length(codes) == 0L) {
    return(htmltools::tags$section(
      class = "smr-section",
      heading,
      htmltools::tags$p(
        class = "smr-note",
        "Every finding is the same under all rules of this run."
      )
    ))
  }
  rows <- lapply(codes, function(code) {
    cells <- lapply(rulesets, function(name) {
      under <- counts$code == code & marks_ruleset(counts$rulesets, name)
      verdict <- verdicts[[name]]
      htmltools::tags$td(report_difference_cell(
        counts[under, ],
        verdict[verdict$code == code, ]
      ))
    })
    htmltools::tags$tr(report_check_head(code), cells)
  })
  htmltools::tags$section(
    class = "smr-section",
    heading,
    htmltools::tags$p(
      class = "smr-note",
      paste(
        "The checks on which the rules of this run disagree, with the number",
        "of findings at each level."
      )
    ),
    report_plain_table(c("Check", rulesets), rows, "smr-rules")
  )
}

# The name of a check as the head of its row, which can wrap at an underscore.
report_check_head <- function(code) {
  parts <- gsub("_", "_<wbr>", htmltools::htmlEscape(code), fixed = TRUE)
  htmltools::tags$th(
    scope = "row",
    htmltools::tags$span(class = "smr-code", htmltools::HTML(parts))
  )
}

# What one ruleset says of a check: its findings by level, or why it has none.
report_difference_cell <- function(counts, verdict) {
  if (nrow(counts) > 0L) {
    counts <- counts[order(match(counts$severity, report_severity_levels)), ]
    number <- rowsum(counts$count, counts$severity, reorder = FALSE)
    return(lapply(seq_along(number), function(i) {
      severity <- rownames(number)[[i]]
      htmltools::tags$div(
        class = paste0("smr-sevtext smr-sevtext-", severity),
        paste(severity, report_count(number[[i]]))
      )
    }))
  }
  htmltools::tags$span(class = "smr-dim", report_no_finding(verdict))
}

# `verdict` is the row of check_verdicts() for a check without a finding, no row
# for a code the registry does not have. A table that was changed after the run
# or made by hand cannot say more than that.
report_no_finding <- function(verdict) {
  why <- verdict$why
  if (nrow(verdict) == 0L || why %in% c("changed", "evidence")) {
    return("No finding in this table")
  }
  if (identical(why, "ruleset")) {
    return("Not among its rules")
  }
  switch(
    verdict$verdict,
    passed = "No problem",
    partial = "No problem in what was checked",
    `not-applicable` = "Does not apply",
    "Not checked"
  )
}

# ---- checks ------------------------------------------------------------------

# The verdicts of all rulesets as one table: a row per check and outcome, with
# the `rules` that have it. An engine's own check is no row of the others,
# unless no ruleset of the run has it: then it is one that says so.
report_join_verdicts <- function(verdicts) {
  rows <- do.call(rbind, unname(verdicts))
  of <- rep(names(verdicts), vapply(verdicts, nrow, 0L))
  gated <- report_gated(rows)
  keep <- !gated | !rows$code %in% rows$code[!gated]
  rows <- rows[keep, ]
  reasons <- rows[c("missed", "request", "excluded")]
  text <- lapply(reasons, vapply, paste, "", collapse = "; ")
  key <- do.call(
    paste,
    c(rows[c("code", "verdict", "why")], text, sep = "\x1f")
  )
  out <- report_join_rows(rows, key, of[keep], names(verdicts))
  out$rules[report_gated(out)] <- "none of this run"
  out[order(match(out$code, verdicts[[1L]]$code)), ]
}

# Which rows of check_verdicts() are of a check that the ruleset does not have.
report_gated <- function(verdicts) {
  !is.na(verdicts$why) & verdicts$why == "ruleset"
}

# The first of `rows` for each `key`, with the rulesets that have it as `rules`.
# `of` is the ruleset of each row, one of `rulesets`.
report_join_rows <- function(rows, key, of, rulesets) {
  keys <- unique(key)
  under <- lapply(rulesets, function(name) keys %in% key[of == name])
  under <- do.call(cbind, stats::setNames(under, rulesets))
  out <- rows[match(keys, key), ]
  out$rules <- ruleset_marks(under)
  out$rules[rowSums(under) == length(rulesets)] <- "all"
  out
}

# What heads the section for several rulesets, in place of the one-line tally.
report_checks_rulesets_summary <- function(findings, verdicts) {
  htmltools::tagList(
    report_verdict_counts(verdicts),
    report_rules_revision(findings),
    htmltools::tags$p(
      class = "smr-note",
      paste(
        "In the lists below, Rules names those under which a check had this",
        "outcome, or all."
      )
    )
  )
}

# The engines whose rules were not checked, and the call that adds them.
report_checks_engines_note <- function(findings) {
  missing <- setdiff(audit_engines(), report_rulesets(findings))
  if (length(missing) > 0L) {
    htmltools::tags$p(
      class = "smr-note",
      sprintf(
        "Rules not checked: %s. To add them: %s.",
        toString(missing),
        engines_request(findings)
      )
    )
  }
}

# How many checks have each verdict under each ruleset, of those it has.
report_verdict_counts <- function(verdicts) {
  heads <- c(
    "Rules",
    "Checks",
    "Passed",
    "Reported an issue",
    "Partly checked",
    "Did not apply",
    "Not run"
  )
  order <- c("passed", "fired", "partial", "not-applicable", "not-run")
  rows <- lapply(names(verdicts), function(name) {
    own <- verdicts[[name]]
    own <- own$verdict[!report_gated(own)]
    n <- c(length(own), table(factor(own, levels = order)))
    htmltools::tags$tr(
      htmltools::tags$th(scope = "row", name),
      lapply(unname(n), function(x) htmltools::tags$td(report_count(x)))
    )
  })
  report_plain_table(heads, rows, "smr-rules")
}

# The revision of each ruleset, as the run recorded it.
report_rules_revision <- function(findings) {
  revision <- findings_settings(findings)["ruleset_revision"]
  if (!is.null(revision)) {
    htmltools::tags$p(
      class = "smr-note",
      sprintf("Revisions of the rules: %s.", revision)
    )
  }
}

# The checks of each source under every ruleset, a row per outcome with its
# `rules`.
report_join_source_checks <- function(findings, rulesets) {
  parts <- lapply(rulesets, findings_source_checks, findings = findings)
  rows <- do.call(rbind, parts)
  if (is.null(rows)) {
    return(NULL)
  }
  of <- rep(rulesets, vapply(parts, NROW, 0L))
  key <- do.call(
    paste,
    c(rows[c("source", "code", "state", "reason")], sep = "\x1f")
  )
  out <- report_join_rows(rows, key, of, rulesets)
  out[order(match(out$source, rows$source), match(out$code, rows$code)), ]
}

# A table with a `class` of its own is one that compares rulesets, where the
# first cell of a row is its head too.
report_plain_table <- function(heads, rows, class = NULL) {
  scope <- if (!is.null(class)) "col"
  htmltools::tags$div(
    class = "smr-tablewrap",
    htmltools::tags$table(
      class = paste(c("smr-table", class), collapse = " "),
      htmltools::tags$thead(htmltools::tags$tr(
        lapply(heads, htmltools::tags$th, scope = scope)
      )),
      htmltools::tags$tbody(rows)
    )
  )
}
