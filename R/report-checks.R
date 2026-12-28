# Report section: what became of each check (SITE-sftfhtlv, #63).
#
# A report that lists only what FAILED cannot tell "checked and found nothing"
# apart from "never checked at all": a clean sitemap rendered only "No issues
# found.", which is exactly as informative as an empty page. This section closes
# that gap by listing the registry's active checks with their verdict.
#
# The verdicts come from the run manifest (check_verdicts(),
# R/check-verdicts.R). This file only displays them, and works nothing out from
# the rows or the source records.

# Whole numbers with a comma between thousands. format() follows
# `options(OutDec =)` and `options(scipen =)`.
report_count <- function(n) {
  gsub(
    "(?<=[0-9])(?=([0-9]{3})+$)",
    ",",
    sprintf("%.0f", n),
    perl = TRUE
  )
}

# "1 check", "2 checks".
report_checks_label <- function(n, label) {
  sprintf("%s check%s %s", report_count(n), if (n == 1L) "" else "s", label)
}

# The one-line tally above the tables. Names the denominator (the registry's
# active checks) so the numbers are anchored to something a reader can look up.
report_checks_summary <- function(verdicts) {
  n <- table(factor(verdicts$verdict, levels = check_verdict_names))
  htmltools::tags$p(
    class = "smr-note",
    sprintf(
      paste(
        "Of %s registry checks, %s passed, %s reported an issue, %s ran on",
        "part of the input, %s did not apply, and %s did not run."
      ),
      report_count(nrow(verdicts)),
      report_count(n[["passed"]]),
      report_count(n[["fired"]]),
      report_count(n[["partial"]]),
      report_count(n[["not-applicable"]]),
      report_count(n[["not-run"]])
    )
  )
}

# The reader's words for why a check has its verdict, one string per row.
report_check_reasons <- function(verdicts) {
  text <- function(name) {
    vapply(verdicts[[name]], paste, character(1L), collapse = "; ")
  }
  out <- text("missed")
  out[verdicts$verdict == "not-applicable"] <- text("excluded")[
    verdicts$verdict == "not-applicable"
  ]
  why <- verdicts$why
  request <- text("request")
  call <- is_request_call(request)
  request[call] <- sprintf("Not requested. To add it: %s", request[call])
  out[which(why == "request")] <- request[which(why == "request")]
  out[which(why == "ruleset")] <- sprintf(
    "Applies under: %s",
    report_ruleset_label(verdicts$ruleset[which(why == "ruleset")])
  )
  out[which(why == "evidence")] <- "No evidence"
  out[which(why == "changed")] <- "The findings were changed after the run"
  out
}

# One verdict's checks, collapsed by default: the count is the headline and the
# list is for a reader who wants to audit it, so it must not push the findings
# off the screen. `reason` heads the column that explains the verdict; a passed
# check needs none.
report_checks_table <- function(verdicts, label, reason = NULL) {
  if (nrow(verdicts) == 0L) {
    return(NULL)
  }
  rules <- verdicts[["rules"]]
  heads <- c(
    "Check",
    "Layer",
    "Default severity",
    if (!is.null(rules)) "Rules",
    reason
  )
  reasons <- report_check_reasons(verdicts)
  rows <- lapply(seq_len(nrow(verdicts)), function(i) {
    htmltools::tags$tr(
      htmltools::tags$td(
        htmltools::tags$span(class = "smr-code smr-code-info", verdicts$code[i])
      ),
      htmltools::tags$td(class = "smr-dim", verdicts$layer[i]),
      htmltools::tags$td(class = "smr-dim smr-small", verdicts$severity[i]),
      if (!is.null(rules)) htmltools::tags$td(rules[i]),
      if (!is.null(reason)) htmltools::tags$td(reasons[i])
    )
  })
  htmltools::tags$details(
    class = "smr-checks",
    htmltools::tags$summary(report_checks_label(nrow(verdicts), label)),
    report_plain_table(heads, rows)
  )
}

# The checks the call did not ask for, and the call that does. In plain sight,
# because the reader can act on it.
report_checks_request_note <- function(verdicts) {
  requests <- check_requests(verdicts)
  if (nrow(requests) == 0L) {
    return(NULL)
  }
  items <- sprintf(
    "%s (%s): %s",
    requests$layer,
    report_count(requests$n),
    requests$request
  )
  htmltools::tags$p(
    class = "smr-note",
    "Not requested, by layer, with the call that adds them: ",
    paste0(paste(items, collapse = "; "), ".")
  )
}

# How a gating `ruleset` value reads to someone who does not know the column:
# an engine name is already the name they would pass, the `overlay` tier is
# every engine at once.
report_ruleset_label <- function(ruleset) {
  ifelse(ruleset == "overlay", "any engine", ruleset)
}

# The checks this run's RULESET could not reach, and the call that adds them.
report_checks_ruleset_note <- function(verdicts, run, request = NULL) {
  gated <- verdicts[which(verdicts$why == "ruleset"), , drop = FALSE]
  if (nrow(gated) == 0L) {
    return(NULL)
  }
  selected <- if (length(run) == 0L) {
    "sitemaps.org baseline"
  } else {
    paste(toString(run), if (length(run) > 1L) "rulesets" else "ruleset")
  }
  labels <- unique(report_ruleset_label(gated$ruleset))
  htmltools::tags$p(
    class = "smr-note",
    sprintf(
      paste(
        "Gated on a ruleset this run did not select (%s, applying under: %s).",
        "This run used the %s."
      ),
      report_count(nrow(gated)),
      toString(sort(labels, method = "radix")),
      selected
    ),
    if (!is.null(request)) sprintf("To add them: %s.", request)
  )
}

report_source_check_states <- c(
  passed = "Checked and passed",
  fired = "Reported an issue",
  `not-applicable` = "Not applicable",
  `missing-context` = "Missing context",
  blocked = "Blocked"
)

# The rows of that table as one string. An index can have 50,000 children with
# four checks each, and a tag per cell took minutes to build and write.
report_source_check_rows <- function(checks) {
  cell <- function(text) {
    sprintf("<td>%s</td>", htmltools::htmlEscape(enc2utf8(text)))
  }
  reason <- checks$reason
  reason[is.na(reason)] <- ""
  rules <- if (is.null(checks[["rules"]])) "" else cell(checks$rules)
  rows <- paste0(
    "<tr>",
    cell(checks$source),
    cell(checks$code),
    cell(unname(report_source_check_states[checks$state])),
    cell(reason),
    rules,
    "</tr>",
    recycle0 = TRUE
  )
  htmltools::HTML(paste(rows, collapse = "\n"))
}

report_source_checks <- function(findings) {
  rulesets <- report_rulesets(findings)
  checks <- if (is.null(rulesets)) {
    findings_source_checks(findings, findings_first_ruleset(findings))
  } else {
    report_join_source_checks(findings, rulesets)
  }
  if (is.null(checks) || !findings_unchanged(findings)) {
    return(htmltools::tags$p(
      class = "smr-note",
      "Page scope and lastmod checks have no per-source evidence."
    ))
  }
  heads <- c("Source", "Check", "Outcome", "Reason")
  htmltools::tags$details(
    htmltools::tags$summary("Page scope and lastmod by source"),
    report_plain_table(
      c(heads, if (!is.null(rulesets)) "Rules"),
      report_source_check_rows(checks)
    )
  )
}

# `all` has the check_verdicts() of each ruleset of the run (report_verdicts()).
report_checks_section <- function(findings, all = report_verdicts(findings)) {
  several <- !is.null(names(all))
  verdicts <- if (several) report_join_verdicts(all) else all[[1L]]
  pick <- function(name) verdicts[verdicts$verdict == name, , drop = FALSE]
  fired <- pick("fired")
  htmltools::tags$section(
    class = "smr-section",
    htmltools::tags$h2("Checks"),
    if (several) {
      report_checks_rulesets_summary(findings, all)
    } else {
      report_checks_summary(verdicts)
    },
    report_checks_request_note(verdicts),
    if (several) {
      report_checks_engines_note(findings)
    } else {
      report_checks_ruleset_note(
        verdicts,
        findings_ruleset_run(findings),
        engines_request(findings)
      )
    },
    report_source_checks(findings),
    report_checks_table(pick("passed"), "passed"),
    report_checks_table(
      fired[lengths(fired$missed) > 0L, , drop = FALSE],
      "reported an issue, but ran on part of the input",
      "What was missed"
    ),
    report_checks_table(
      pick("partial"),
      "partly checked, with nothing found",
      "What was missed"
    ),
    report_checks_table(pick("not-applicable"), "not applicable", "Reason"),
    report_checks_table(pick("not-run"), "not run", "Reason")
  )
}
