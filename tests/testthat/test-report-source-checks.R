# The checks section lists each source with its page scope and lastmod checks.

skip_on_cran()

sc_checks <- function(source, state = "passed", reason = NA_character_) {
  data.frame(source = source, code = "CODE", state = state, reason = reason)
}
sc_cells <- function(checks) {
  html <- as.character(htmltools::tags$table(report_source_check_rows(checks)))
  rows <- xml2::xml_find_all(xml2::read_html(html, encoding = "UTF-8"), "//tr")
  lapply(rows, function(row) xml2::xml_text(xml2::xml_children(row)))
}

test_that("each check of each source has a row, with its text escaped", {
  sources <- c(
    "https://example.com/a?b=1&c=2",
    "<script>alert(1)</script>",
    "caf\u00e9.xml",
    "\"x'",
    "&amp;"
  )
  states <- names(report_source_check_states)
  checks <- sc_checks(sources, states, c(NA, "a < b", NA, "", "50%"))
  label <- c(
    "Checked and passed",
    "Reported an issue",
    "Not applicable",
    "Missing context",
    "Blocked"
  )
  reason <- c("", "a < b", "", "", "50%")
  expected <- lapply(1:5, \(i) c(sources[i], "CODE", label[i], reason[i]))
  expect_identical(sc_cells(checks), expected)
  expect_identical(sc_cells(sc_checks(NA_character_))[[1L]][[1L]], "NA")
  html <- as.character(report_source_check_rows(checks))
  expect_no_match(html, "<script>", fixed = TRUE)
  expect_length(sc_cells(checks[0L, ]), 0L)
})

test_that("an index with 50,000 children is listed in seconds (#100)", {
  make <- function(n) {
    sc_checks(sprintf("https://example.com/%d.xml", seq_len(n)))
  }
  write <- function(checks) as.character(report_source_check_rows(checks))
  html <- expect_linear_time(write, make, 2e5)
  expect_match(html, "https://example.com/200000.xml</td>", fixed = TRUE)
})
