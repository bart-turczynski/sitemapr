# The verdict on each check (R/check-verdicts.R, #63): one test per row of the
# ticket's table, then whole runs.

# httr2 serves the mocked responses (Suggests).
skip_if_not_installed("httr2")

cv_code <- "PROTOCOL_CHANGEFREQ_INVALID"
cv_stage <- "changefreq"

# Findings of one source whose every stage was checked, but for `stage`.
cv_source <- function(source, ..., stage = cv_stage, ruleset = NULL) {
  sink <- layer_sink_new()
  stages <- setdiff(check_stage_names, stage)
  record_evidence(sink, source, stage_evidence(stages, "checked"), ...)
  run_manifest_stamp(
    empty_findings_contract(),
    run_manifest(ruleset, evidence = sink_evidence(sink, "strict"))
  )
}

cv_checked <- function(source) {
  cv_source(source, stage_evidence(cv_stage, "checked"))
}
cv_excluded <- function(source) {
  cv_source(source, stage_evidence(cv_stage, "excluded", "No values"))
}
cv_missed <- function(source, reason = "FETCH_FAILED") {
  cv_source(source, stage_evidence(cv_stage, "missed", reason))
}

cv_row <- function(..., code = cv_code) {
  parts <- list(...)
  forward <- check_verdicts(combine_findings_contracts(parts))
  # The order of the sources makes no difference.
  backward <- check_verdicts(combine_findings_contracts(rev(parts)))
  expect_identical(forward, backward)
  as.list(forward[forward$code == code, ])
}

test_that("a check passes when each source was checked or has nothing", {
  expect_identical(cv_row(cv_checked("a"))$verdict, "passed")
  row <- cv_row(cv_checked("a"), cv_excluded("b"))
  expect_identical(row$verdict, "passed")
  expect_identical(row$missed, list(character(0)))
})

test_that("a check does not apply when every source has nothing for it", {
  row <- cv_row(cv_excluded("a"), cv_excluded("b"))
  expect_identical(row$verdict, "not-applicable")
  expect_identical(row$excluded, list("No values"))
  expect_identical(row$why, NA_character_)
})

test_that("a clean source beside an unread one is partly checked", {
  row <- cv_row(cv_checked("a"), cv_missed("b"), cv_missed("c", "Cut off"))
  expect_identical(row$verdict, "partial")
  expect_identical(row$missed, list(c("Cut off", "FETCH_FAILED")))
})

test_that("an excluded source beside an unread one did not run", {
  row <- cv_row(cv_excluded("a"), cv_missed("b"))
  expect_identical(row$verdict, "not-run")
  expect_identical(row$why, "missed")
  expect_identical(row$missed, list("FETCH_FAILED"))
})

test_that("a skipped validator is a gap, not a pass or an exclusion", {
  # The source has evidence, but none for this stage.
  silent <- cv_source("b")
  expect_identical(cv_row(silent)$verdict, "not-run")
  expect_identical(cv_row(cv_checked("a"), silent)$verdict, "partial")
  row <- cv_row(cv_excluded("a"), silent)
  expect_identical(row$verdict, "not-run")
  expect_identical(row$missed, list("No evidence"))
})

test_that("a finding fires whatever else is known, and keeps the gap", {
  fire <- function(findings, code = cv_code) {
    row <- report_findings_fixture(code, "warning", "protocol")
    run_manifest_stamp(row, findings_manifest(findings))
  }
  expect_identical(cv_row(fire(cv_checked("a")))$verdict, "fired")
  row <- cv_row(fire(cv_checked("a")), cv_missed("b"))
  expect_identical(row$verdict, "fired")
  expect_identical(row$missed, list("FETCH_FAILED"))
  # Its own code explains nothing.
  expect_identical(
    cv_row(fire(cv_missed("a", cv_code)))$missed,
    list(character(0))
  )
  # Not even a ruleset the run never selected outranks a finding.
  gated <- "PROTOCOL_URL_DECODED_TOO_LONG"
  row <- cv_row(fire(cv_checked("a"), gated), code = gated)
  expect_identical(row$verdict, "fired")
})

test_that("a check nobody asked for names the call that adds it", {
  asked <- stage_evidence(cv_stage, "not-requested", "f(x = TRUE)")
  row <- cv_row(add_call_evidence(cv_missed("a"), call_evidence(asked)))
  expect_identical(row$verdict, "not-run")
  expect_identical(row$why, "request")
  expect_identical(row$request, list("f(x = TRUE)"))
})

test_that("a table without a manifest has no evidence for anything", {
  findings <- report_findings_fixture(cv_code, "warning", "protocol")
  attr(findings, "layers_run") <- c("robots", "schema")
  verdicts <- check_verdicts(findings)
  fired <- verdicts$code == cv_code
  expect_identical(verdicts$verdict[fired], "fired")
  expect_setequal(verdicts$verdict[!fired], "not-run")
  expect_setequal(verdicts$why[!fired], "evidence")
})

test_that("a manifest without evidence proves nothing either", {
  findings <- with_manifest(empty_findings(), layers = c("robots", "schema"))
  verdicts <- check_verdicts(findings)
  expect_setequal(verdicts$verdict, "not-run")
  expect_setequal(verdicts$why, "evidence")
})

test_that("each ruleset of a run has verdicts of its own", {
  yandex <- cv_source(
    "a",
    stage_evidence(cv_stage, "checked"),
    ruleset = "yandex"
  )
  google <- cv_source(
    "a",
    stage_evidence(cv_stage, "missed", "Cut off"),
    ruleset = "google"
  )
  both <- combine_findings_contracts(list(yandex, google))
  verdict <- function(ruleset, code) {
    verdicts <- check_verdicts(both, ruleset)
    verdicts$verdict[verdicts$code == code]
  }
  expect_identical(verdict("yandex", cv_code), "passed")
  expect_identical(verdict("google", cv_code), "not-run")
  gated <- "ENGINE_UNSUPPORTED_SITEMAP_FORMAT"
  expect_identical(verdict("yandex", gated), "passed")
  expect_identical(verdict("google", gated), "not-run")
  # A ruleset the run did not apply has no evidence.
  expect_setequal(check_verdicts(both, "bing")$verdict, "not-run")

  # A finding counts under the ruleset its row names.
  row <- report_findings_fixture(cv_code, "warning", "protocol")
  row$ruleset <- "google"
  both <- run_manifest_stamp(row, findings_manifest(both))
  expect_identical(verdict("google", cv_code), "fired")
  expect_identical(verdict("yandex", cv_code), "passed")
})

test_that("an active code without a stage can never pass", {
  codes <- findings_active_codes()
  codes$code[codes$code == cv_code] <- "NEW_CODE"
  local_mocked_bindings(findings_active_codes = function() codes)
  row <- cv_row(cv_checked("a"), code = "NEW_CODE")
  expect_identical(row$verdict, "not-run")
  expect_identical(row$why, "evidence")
})

test_that("the checks come in one order in every locale (#95)", {
  # "_" sorts after the letters in the C locale and before them in the others.
  order_in <- function(locale) {
    suppressWarnings(withr::local_locale(c(LC_COLLATE = locale)))
    check_verdicts(empty_findings())$code
  }
  expected <- order_in("C")
  expect_identical(order_in("en_US.UTF-8"), expected)
  expect_identical(order_in("tr_TR.UTF-8"), expected)
  pair <- c("PROTOCOL_URL_NOT_ABSOLUTE", "PROTOCOL_URL_NO_HOST")
  expect_identical(intersect(expected, pair), pair)
  # In pipeline order, not registry order.
  layers <- unique(check_verdicts(empty_findings())$layer)
  expect_identical(layers, intersect(report_layer_order, layers))
})

# ---- whole runs --------------------------------------------------------------

cv_file <- function(lines, ext = ".xml", env = parent.frame()) {
  path <- withr::local_tempfile(fileext = ext, .local_envir = env)
  writeLines(lines, path)
  path
}

cv_urlset <- function(...) {
  paste0(
    '<urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">',
    ...,
    "</urlset>"
  )
}

cv_all <- function(findings) {
  verdicts <- check_verdicts(findings)
  stats::setNames(verdicts$verdict, verdicts$code)
}

test_that("one run can show all five verdicts", {
  clean <- cv_file(cv_urlset(
    "<url><loc>https://e.com/a</loc><priority>7</priority></url>"
  ))
  broken <- cv_file("<urlset")
  verdicts <- cv_all(validate_sitemaps(c(clean, broken)))
  expect_setequal(verdicts, check_verdict_names)
  expect_identical(verdicts[["PROTOCOL_PRIORITY_OUT_OF_RANGE"]], "fired")
  expect_identical(verdicts[["UNSUPPORTED_HTML_MASQUERADE"]], "passed")
  # The broken file was never looked at for these.
  expect_identical(verdicts[["PROTOCOL_LOC_MISSING"]], "partial")
  expect_identical(verdicts[["SCHEMA_INVALID"]], "fired")
  # No date in the one file, and the other is unread.
  expect_identical(verdicts[["PROTOCOL_LASTMOD_INVALID"]], "not-run")
  expect_identical(verdicts[["FETCH_FAILED"]], "not-applicable")
  expect_identical(verdicts[["PAGE_FETCH_FAILED"]], "not-run")

  # Alone, the clean file has no dates to check.
  alone <- cv_all(validate_sitemap(clean))
  expect_identical(alone[["PROTOCOL_LASTMOD_INVALID"]], "not-applicable")
  expect_identical(alone[["PROTOCOL_LOC_MISSING"]], "passed")
  expect_false("partial" %in% alone)
})

test_that("a missing sitemap origin leaves the scope check not run", {
  path <- cv_file(cv_urlset("<url><loc>https://e.com/a</loc></url>"))
  verdicts <- check_verdicts(validate_sitemap(path))
  row <- verdicts[verdicts$code == "PROTOCOL_URL_OUT_OF_SCOPE", ]
  expect_identical(row$verdict, "not-run")
  expect_identical(row$missed, list("No sitemap origin"))
})

test_that("a page inspection stopped by its cap is partly checked", {
  entries <- sprintf("<url><loc>https://e.com/%d</loc></url>", 1:3)
  path <- cv_file(cv_urlset(paste(entries, collapse = "")))
  httr2::local_mocked_responses(function(req) {
    httr2::response(
      status_code = 200L,
      url = req$url,
      headers = list("Content-Type" = "text/html"),
      body = charToRaw(sprintf(
        '<html><head><link rel="canonical" href="%s"></head></html>',
        req$url
      ))
    )
  })
  inspect <- function(n) {
    findings <- validate_sitemap(path, inspect_pages = TRUE, page_sample = n)
    verdicts <- check_verdicts(findings)
    as.list(verdicts[verdicts$code == "PAGE_CANONICAL_MISSING", ])
  }
  expect_identical(inspect(3L)$verdict, "passed")
  row <- inspect(1L)
  expect_identical(row$verdict, "partial")
  expect_length(row$missed[[1L]], 1L)
})
