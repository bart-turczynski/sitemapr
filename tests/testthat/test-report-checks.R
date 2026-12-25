# Unit tests for the report's checks section (R/report-checks.R). What each
# verdict rests on is in test-check-verdicts.R; the section only displays it.

checks_section <- function(findings) {
  as.character(report_checks_section(findings))
}

# The table of the checks whose heading matches `label`, "" if there is none.
checks_block <- function(html, label) {
  blocks <- strsplit(html, "<details class=\"smr-checks\">", fixed = TRUE)[[1L]]
  blocks <- sub("</details>.*$", "", blocks[-1L])
  paste(grep(label, blocks, fixed = TRUE, value = TRUE), collapse = "")
}

test_that("a clean local run shows what passed and what did not run", {
  html <- render_string(core_fixture())

  expect_match(html, "<h2>Checks</h2>", fixed = TRUE)
  expect_match(html, "0 reported an issue", fixed = TRUE)
  passed <- checks_block(html, "checks passed")
  expect_match(passed, "PROTOCOL_URL_USERINFO", fixed = TRUE)
  expect_no_match(passed, "PAGE_CANONICAL_MISSING", fixed = TRUE)

  # What did not run is listed with its reason and how to ask for it.
  skipped <- checks_block(html, "checks not run")
  expect_match(
    skipped,
    "PAGE_CANONICAL_MISSING.*validate_sitemap\\(inspect_pages = TRUE\\)"
  )
  expect_match(
    html,
    "Not requested, by layer, with the call that adds them: ",
    fixed = TRUE
  )
  expect_match(
    html,
    "page (11): validate_sitemap(inspect_pages = TRUE); robots (3): ",
    fixed = TRUE
  )
  # What the file has nothing for.
  expect_match(
    checks_block(html, "checks not applicable"),
    "FETCH_FAILED.*Local file"
  )
})

test_that("the summary counts every check under one verdict", {
  section <- checks_section(validate_sitemap(findings_fixture()))
  text <- sub(".*(Of [0-9]+ registry checks[^<]*)<.*", "\\1", section)
  n <- as.integer(regmatches(text, gregexpr("[0-9]+", text))[[1L]])
  expect_length(n, 6L)
  expect_identical(n[[1L]], nrow(findings_active_codes()))
  expect_identical(sum(n[-1L]), n[[1L]])
  expect_identical(n[[3L]], 2L)
})

test_that("a fired code is counted as reported, not as passed", {
  findings <- validate_sitemap(findings_fixture())
  expect_true("PROTOCOL_PRIORITY_OUT_OF_RANGE" %in% findings$code)

  html <- render_string(findings_fixture())
  expect_match(html, "2 reported an issue", fixed = TRUE)
  expect_no_match(
    checks_block(html, "checks passed"),
    "PROTOCOL_PRIORITY_OUT_OF_RANGE",
    fixed = TRUE
  )
})

test_that("a gap is named beside a clean check and beside a finding", {
  bad <- withr::local_tempfile(fileext = ".xml")
  writeLines("<urlset", bad)
  html <- checks_section(validate_sitemaps(c(findings_fixture(), bad)))

  expect_match(
    checks_block(html, "partly checked, with nothing found"),
    "PROTOCOL_URL_FRAGMENT.*>UNSUPPORTED_FORMAT</td>"
  )
  expect_match(
    checks_block(html, "reported an issue, but ran on part of the input"),
    "PROTOCOL_PRIORITY_OUT_OF_RANGE.*>UNSUPPORTED_FORMAT</td>"
  )
})

test_that("findings without a manifest show nothing but what fired", {
  # Built by hand, or saved by an older version.
  findings <- report_findings_fixture(
    "PROTOCOL_URL_FRAGMENT",
    "warning",
    "protocol"
  )
  html <- render_string(
    "hand-built",
    urls = report_urls_fixture("https://ex.com/a"),
    findings = findings
  )
  rest <- nrow(findings_active_codes()) - 1L
  expect_match(html, " 0 passed, 1 reported an issue,", fixed = TRUE)
  expect_match(html, sprintf("%d checks not run", rest), fixed = TRUE)
  expect_match(checks_block(html, "checks not run"), ">No evidence</td>")
  # An empty table is left out. Its class name still appears in the CSS.
  expect_identical(checks_block(html, "passed"), "")
  # Nothing is known about what was asked for either.
  expect_no_match(html, "Not requested", fixed = TRUE)
  expect_no_match(html, "Gated on a ruleset", fixed = TRUE)
})

test_that("the ruleset note names what the run used", {
  path <- test_path("fixtures", "index-simple.xml")
  baseline <- checks_section(validate_sitemap(path, offline = TRUE))
  expect_match(
    baseline,
    "Gated on a ruleset this run did not select",
    fixed = TRUE
  )
  expect_match(baseline, "run used the sitemaps.org baseline", fixed = TRUE)
  expect_match(baseline, "applying under: any engine, yandex", fixed = TRUE)

  google <- validate_sitemap_ruleset(path, "google", offline = TRUE)
  google <- checks_section(google)
  expect_match(google, "This run used the google", fixed = TRUE)
  # Only Yandex's remain gated; the overlay tier is reachable under Google.
  expect_match(google, "applying under: yandex", fixed = TRUE)
})

test_that("a printed audit names the checks nobody asked for", {
  audit <- audit_sitemap(core_fixture())
  out <- capture.output(print(audit))
  expect_true("  not requested, by layer:" %in% out)
  expect_true("    page: validate_sitemap(inspect_pages = TRUE)" %in% out)
  expect_true("    robots: validate_sitemap(check_robots = TRUE)" %in% out)
  expect_true("    discovery: audit_sitemap(from = \"root\")" %in% out)

  # Nothing is known about a table without a manifest.
  attr(audit$findings, "run_manifest") <- NULL
  expect_no_match(capture.output(print(audit)), "requested")
})
