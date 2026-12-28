# The report of an audit that checked several rulesets (#84).

skip_on_cran()

skip_if_not_installed("httr2")

# `sources` share a bad date (all engines), an address that is too long for
# Yandex alone, and bad priorities, which Yandex rates higher.
rr_sources <- op_url(c("deep/bad.xml", "deep/long.xml"))

rr_audit <- function(checks = NULL, sources = rr_sources, ...) {
  op_serve(rs_pages())
  op_quiet(audit_sitemap(sources, checks = checks, ...))
}

rr_page <- function(audit) {
  xml2::read_html(as.character(report_sitemap("a site", audit = audit)))
}

rr_text <- function(page, xpath) {
  trimws(xml2::xml_text(xml2::xml_find_all(page, xpath)))
}

# The section under a heading, by the start of its text.
rr_section <- function(page, heading) {
  sprintf("//section[h2[starts-with(., '%s')]]", heading)
}

# The cells of the first table of a section: a row per check, by name.
rr_table <- function(page, xpath) {
  rows <- xml2::xml_find_all(page, paste0("(", xpath, "//table)[1]//tr"))
  cells <- lapply(rows, function(row) {
    trimws(xml2::xml_text(xml2::xml_find_all(row, "./th|./td")))
  })
  stats::setNames(lapply(cells, `[`, -1L), vapply(cells, `[`, "", 1L))
}

rr_total <- function(page) {
  heading <- rr_text(page, "//h2[starts-with(., 'Findings')]")
  as.integer(gsub("^.*, ([0-9]+) total.*$", "\\1", heading))
}

# An audit whose table was edited: without the rows `drop`.
rr_without <- function(audit, drop) {
  audit$findings <- audit$findings[!drop, ]
  audit
}

# The problems that the views of an audit have between them.
rr_problems <- function(audit) {
  names <- findings_rulesets(audit_findings(audit))
  found <- lapply(names, function(name) {
    view <- audit_findings(audit, name)
    paste(view$code, view$subject_ref, view$message)
  })
  length(unique(unlist(found)))
}

test_that("a default audit's report has nothing about several rulesets", {
  audit <- rr_audit()
  page <- rr_page(audit)
  expect_length(rr_text(page, "//h2[.='Where the rules differ']"), 0L)
  expect_length(rr_text(page, "//span[contains(@class, 'smr-ruleset')]"), 0L)
  expect_length(rr_text(page, "//th[.='Rules']"), 0L)
  expect_identical(rr_total(page), nrow(audit_findings(audit)))
  notes <- rr_text(page, sprintf("%s/p", rr_section(page, "Checks")))
  add <- 'To add them: audit_sitemap(checks = c("google", "bing", "yandex")).'
  expect_match(notes, add, fixed = TRUE, all = FALSE)
  add <- 'audit_sitemap(checks = "robots")'
  expect_match(notes, add, fixed = TRUE, all = FALSE)
})

test_that("a report shows where the engines disagree", {
  skip_if_no_robots_check()
  for (checks in list("yandex", "all")) {
    audit <- rr_audit(checks)
    page <- rr_page(audit)
    rules <- findings_rulesets(audit_findings(audit))
    expect_in(
      paste("Rules:", toString(rules)),
      rr_text(page, "//section[@class='smr-hero']//span")
    )
    table <- rr_table(page, rr_section(page, "Where the rules differ"))
    expect_identical(table$Check, rules)
    # Shared by all, so not in this table.
    expect_false("PROTOCOL_LASTMOD_INVALID" %in% names(table))
    expect_in("PROTOCOL_LASTMOD_INVALID", audit_findings(audit)$code)
    # Rated differently, and only among the rules of one.
    others <- length(rules) - 1L
    expect_identical(
      table$PROTOCOL_PRIORITY_OUT_OF_RANGE,
      c(rep("info 4", others), "warning 4")
    )
    expect_identical(
      table$PROTOCOL_URL_DECODED_TOO_LONG,
      c(rep("Not among its rules", others), "error 1")
    )
  }
})

test_that("a problem counts once, whatever the number of engines", {
  audit <- rr_audit(c("google", "bing", "yandex"))
  page <- rr_page(audit)
  total <- rr_total(page)
  expect_identical(total, rr_problems(audit))
  # Yandex rates four bad priorities and one more schema finding differently.
  expect_lt(total, nrow(audit_findings(audit)))
  tiles <- as.integer(rr_text(page, "//div[@class='smr-sev-num']"))
  expect_identical(sum(tiles), total)
  expect_match(
    rr_text(page, sprintf("%s/p", rr_section(page, "Severity"))),
    "counted once",
    fixed = TRUE
  )
  # The cap leaves out rows, not problems.
  withr::local_options(sitemapr.max_findings_per_code = 1)
  capped <- rr_audit(c("google", "bing", "yandex"))
  expect_lt(nrow(audit_findings(capped)), nrow(audit_findings(audit)))
  page <- rr_page(capped)
  # The note on the cap is a finding of its own.
  expect_identical(rr_total(page), total + 1L)
  table <- rr_table(page, rr_section(page, "Where the rules differ"))
  expect_identical(
    table$PROTOCOL_PRIORITY_OUT_OF_RANGE,
    c("info 4", "info 4", "info 4", "warning 4")
  )
  expect_false("REPORT_TRUNCATED" %in% names(table))
})

test_that("each finding names its rules", {
  file <- op_file(rs_urls(
    op_url("a"),
    extra = "<changefreq>often</changefreq><priority>2</priority>"
  ))
  audit <- audit_sitemap(file, checks = c("google", "yandex"))
  page <- rr_page(audit)
  row <- function(code, severity) {
    at <- sprintf(
      "//tr[td[1][.='%s'] and td[2]/span[1][.='%s']]//span[%s]",
      severity,
      code,
      "contains(@class, 'smr-ruleset')"
    )
    rr_text(page, at)
  }
  priority <- "PROTOCOL_PRIORITY_OUT_OF_RANGE"
  expect_identical(row(priority, "info"), c("sitemaps.org", "google"))
  expect_identical(row(priority, "warning"), "yandex")
  # What an engine only advises on says so.
  expect_identical(
    row("PROTOCOL_CHANGEFREQ_INVALID", "info"),
    c("sitemaps.org", "google", "yandex: advisory (diagnostic)")
  )
})

test_that("the status names the engines that have the errors", {
  page <- rr_page(rr_audit("yandex", op_url("deep/long.xml")))
  status <- "//div[@class='smr-hero-stats']/span[1]"
  expect_match(rr_text(page, status), "Issues found under yandex", fixed = TRUE)
  page <- rr_page(rr_audit("google", op_url("deep/long.xml")))
  expect_match(rr_text(page, status), "No errors", fixed = TRUE)
  # One that all have needs no names.
  page <- rr_page(rr_audit("yandex", op_url("gone.xml")))
  expect_match(rr_text(page, status), "Issues found$")
})

test_that("an engine's own check is not run only where it was not selected", {
  own <- "PROTOCOL_URL_DECODED_TOO_LONG"
  counts <- function(page) rr_table(page, rr_section(page, "Checks"))
  not_run <- function(page) {
    rows <- "//details[contains(summary, 'not run')]//tr[contains(td[1], '%s')]"
    rr_text(page, sprintf("%s/td", sprintf(rows, own)))
  }
  clean <- op_url("deep/clean.xml")
  page <- rr_page(rr_audit(c("google", "yandex"), clean))
  expect_length(not_run(page), 0L)
  passed <- "//details[contains(summary, 'passed')]//tr[contains(td[1], '%s')]"
  cells <- rr_text(page, sprintf("%s/td", sprintf(passed, own)))
  expect_identical(cells[[4L]], "yandex")
  shared <- sprintf(passed, "PROTOCOL_URL_OUT_OF_SCOPE")
  expect_identical(rr_text(page, sprintf("%s/td", shared))[[4L]], "all")

  page <- rr_page(rr_audit("google", clean))
  expect_identical(
    not_run(page)[4:5],
    c("none of this run", "Applies under: yandex")
  )
  notes <- rr_text(page, sprintf("%s/p", rr_section(page, "Checks")))
  add <- paste(
    "Rules not checked: bing, yandex. To add them:",
    'audit_sitemap(checks = c("google", "bing", "yandex")).'
  )
  expect_in(add, notes)

  # Each engine's numbers are those of its own verdicts.
  audit <- rr_audit(c("google", "yandex"), clean)
  counts <- counts(rr_page(audit))
  for (name in c("sitemaps.org", "google", "yandex")) {
    verdicts <- check_verdicts(audit_findings(audit, name))
    verdicts <- verdicts$verdict[!report_gated(verdicts)]
    states <- c("passed", "fired", "partial", "not-applicable", "not-run")
    want <- c(length(verdicts), table(factor(verdicts, states)))
    expect_identical(as.integer(counts[[name]]), unname(want))
  }
})

test_that("the checks of a source name the rules of each outcome", {
  audit <- rr_audit(
    "google",
    op_url("deep/bad.xml"),
    ruleset_context = ruleset_context(submission_channel = "search_console_api")
  )
  rows <- rr_text(
    rr_page(audit),
    "//details[contains(summary, 'by source')]//tr"
  )
  scope <- rows[grepl("PROTOCOL_URL_OUT_OF_SCOPE", rows, fixed = TRUE)]
  expect_length(scope, 1L)
  checks <- report_join_source_checks(
    audit_findings(audit),
    c("sitemaps.org", "google")
  )
  expect_identical(unique(checks$rules), "all")
  # Where the outcomes differ, each has a row, next to the other.
  findings <- audit_findings(audit)
  manifest <- findings_manifest(findings)
  state <- manifest$rulesets$google$checks$state
  state[[1L]] <- "passed"
  manifest$rulesets$google$checks$state <- state
  attr(findings, "run_manifest") <- manifest
  checks <- report_join_source_checks(findings, c("sitemaps.org", "google"))
  expect_identical(checks$rules[1:3], c("sitemaps.org", "google", "all"))
})

test_that("engines that agree are said to agree", {
  page <- rr_page(rr_audit(c("google", "bing"), op_url("deep/bad.xml")))
  section <- rr_section(page, "Where the rules differ")
  expect_match(
    rr_text(page, sprintf("%s/p", section)),
    "the same under all rules"
  )
  # Nothing to compare without a finding.
  page <- rr_page(rr_audit("google", op_url("deep/clean.xml")))
  expect_length(rr_text(page, section), 0L)
})

test_that("a joined table without a manifest still renders", {
  audit <- rr_audit(c("google", "yandex"))
  attr(audit$findings, "run_manifest") <- NULL
  page <- rr_page(audit)
  table <- rr_table(page, rr_section(page, "Where the rules differ"))
  expect_identical(
    table$PROTOCOL_PRIORITY_OUT_OF_RANGE,
    c("info 4", "info 4", "warning 4")
  )
  expect_match(rr_text(page, "//details/summary"), "not run", all = FALSE)
})

test_that("a table without its most serious rows counts what is left", {
  withr::local_options(sitemapr.max_findings_per_code = 3)
  audit <- rr_audit("yandex", op_url("deep/bad.xml"))
  findings <- audit_findings(audit)
  code <- "PROTOCOL_PRIORITY_OUT_OF_RANGE"
  counts <- function(keep) {
    left <- findings[keep, ]
    out <- report_level_counts(left, findings_precap_levels(left))
    out <- out[out$code == code, ]
    stats::setNames(out$problems, out$severity)
  }
  all <- rep(TRUE, nrow(findings))
  expect_identical(counts(all), c(warning = 4L, info = 0L))
  expect_identical(counts(findings$rulesets != "yandex"), c(info = 4L))
  expect_identical(counts(findings$severity != "info"), c(warning = 4L))
  # The rows the cap kept are not all there, so only they count.
  one <- which(findings$code == code & findings$severity == "warning")[[1L]]
  expect_identical(counts(one), c(warning = 1L))
  page <- rr_page(rr_without(audit, findings$rulesets == "yandex"))
  tiles <- as.integer(rr_text(page, "//div[@class='smr-sev-num']"))
  expect_identical(sum(tiles), rr_total(page))
  expect_length(rr_text(page, "//p[contains(., 'counted once')]"), 0L)
})

test_that("equal rows are as many problems, whatever the rulesets", {
  findings <- audit_findings(rr_audit("yandex"))
  counted <- sum(findings_counted(findings))
  expect_lt(counted, nrow(findings))
  twice <- rbind(findings, findings)
  expect_identical(sum(findings_counted(twice)), 2L * counted)
})

test_that("a capped audit of an older version still has a report", {
  withr::local_options(sitemapr.max_findings_per_code = 1)
  audit <- rr_audit()
  total <- rr_total(rr_page(audit))
  manifest <- findings_manifest(audit$findings)
  expect_gt(NROW(manifest$levels), 0L)
  manifest$levels$problems <- NULL
  attr(audit$findings, "run_manifest") <- manifest
  expect_identical(rr_total(rr_page(audit)), total)
})

test_that("a changed table does not say that a check did not run", {
  audit <- rr_audit("yandex")
  findings <- audit_findings(audit)
  page <- rr_page(rr_without(audit, findings$severity == "info"))
  table <- rr_table(page, rr_section(page, "Where the rules differ"))
  expect_identical(
    table$PROTOCOL_PRIORITY_OUT_OF_RANGE,
    c("No finding in this table", "warning 4")
  )
  expect_identical(
    table$PROTOCOL_URL_DECODED_TOO_LONG,
    c("Not among its rules", "error 1")
  )
  # Each ruleset still has the number of checks that it had.
  checks <- function(page) {
    vapply(rr_table(page, rr_section(page, "Checks")), `[[`, "", 1L)
  }
  expect_identical(checks(page), checks(rr_page(audit)))
})

test_that("rows without rulesets fall under the sitemap's own rules", {
  audit <- rr_audit("yandex")
  baseline <- audit$findings$rulesets == "sitemaps.org"
  expect_true(any(baseline))
  want <- rr_page(rr_without(audit, FALSE))
  audit$findings$rulesets[baseline] <- NA
  page <- rr_page(rr_without(audit, FALSE))
  expect_identical(rr_text(page, "//td"), rr_text(want, "//td"))
  expect_identical(rr_total(page), rr_total(want))
})

test_that("the call that adds the robots.txt check keeps the engines", {
  notes <- function(page) {
    text <- rr_text(page, sprintf("%s/p", rr_section(page, "Checks")))
    text[startsWith(text, "Not requested")]
  }
  clean <- op_url("deep/clean.xml")
  call <- 'robots (4): audit_sitemap(checks = c("google", "robots"))'
  audit <- rr_audit("google", clean)
  expect_match(notes(rr_page(audit)), call, fixed = TRUE)
  printed <- paste(utils::capture.output(print(audit)), collapse = "\n")
  added <- 'robots: audit_sitemap(checks = c("google", "robots"))'
  expect_match(printed, added, fixed = TRUE)
  # As that of a validation with one engine, and for all of them.
  op_serve(rs_pages())
  findings <- op_quiet(validate_sitemap_ruleset(clean, "google"))
  page <- report_sitemap("x", urls = audit$urls, findings = findings)
  expect_match(
    notes(xml2::read_html(as.character(page))),
    call,
    fixed = TRUE
  )
  expect_match(
    notes(rr_page(rr_audit(c("google", "bing", "yandex"), clean))),
    'robots (4): audit_sitemap(checks = "all")',
    fixed = TRUE
  )
})
