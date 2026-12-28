# One run of the checks for several rulesets (#83, R/ruleset-views.R): each view
# is what a run of its ruleset alone gives.

skip_on_cran()

skip_if_not_installed("httr2")

rv_flags <- function(...) {
  cbind(a = c(...)[c(TRUE, FALSE)], b = c(...)[c(FALSE, TRUE)])
}

test_that("a mark names the rulesets of a finding", {
  marks <- c(NA, "google", "sitemaps.org, bing", "google, yandex")
  expect_identical(marks_ruleset(marks, "google"), c(FALSE, TRUE, FALSE, TRUE))
  expect_identical(marks_ruleset(marks, "bing"), c(FALSE, FALSE, TRUE, FALSE))
  expect_identical(marks_ruleset(character(0), "bing"), logical(0))
})

test_that("rows that every ruleset flags have no mark", {
  # No matrix is a rule that is the same for all.
  expect_null(flag_marks(c(TRUE, FALSE), 1L))
  flags <- rv_flags(TRUE, TRUE, TRUE, FALSE, FALSE, TRUE, FALSE, FALSE)
  expect_null(flag_marks(flags, 1L))
  expect_identical(flag_marks(flags, 1:3), c(NA, "a", "b"))
  expect_identical(flag_marks(flags, c(3L, 1L, 3L)), c("b", NA, "b"))
})

test_that("a ruleset gets its own findings and those of all", {
  found <- build_findings(
    layer = "protocol",
    code = "X",
    severity = "info",
    subject_type = "entry",
    subject_ref = "r",
    message = c("all", "one", "both")
  )
  expect_identical(findings_for_ruleset(found, "google"), found)
  marked <- found
  marked$rulesets <- c(NA, "google", "google, bing")
  expect_identical(findings_for_ruleset(marked, "google"), found)
  expect_identical(findings_for_ruleset(marked, "bing"), found[c(1L, 3L), ])
  expect_identical(findings_for_ruleset(marked, "yandex"), found[1L, ])
})

test_that("one ruleset leaves no mark on a finding", {
  rows <- sitemap_rows(
    loc = c(op_url("a"), paste0(rs_other, "b")),
    lastmod = strrep("1", 200L)
  )
  for (name in sitemap_rulesets()) {
    out <- validate_protocol(
      rows,
      sitemap_url = op_url("s.xml"),
      rulesets = ruleset_specs(name)
    )
    expect_in("PROTOCOL_URL_OUT_OF_SCOPE", out$code)
    expect_null(out[["rulesets"]])
  }
})

# The views of one source, as an audit makes them.
rv_run <- function(url, rulesets, stream = FALSE, mode = "strict") {
  run <- source_run(
    default_user_agent(),
    fetch_limits(),
    index_limits(),
    request_policy(),
    rows = TRUE,
    checks = list(mode = mode, rulesets = rulesets),
    delivery = if (stream) stream_delivery(NULL)
  )
  seen <- op_serve(rs_pages())
  source <- sitemap_public_source_records(url)
  views <- op_quiet(audit_one_source(source, run))$findings
  list(views = views, requests = seen$urls)
}

test_that("a run of all rulesets gives the views of four runs", {
  contexts <- list(
    ruleset_context(),
    ruleset_context(submission_channel = "search_console_api")
  )
  fired <- character()
  for (url in c(rs_sources(), op_url("gone.xml"))) {
    for (context in contexts) {
      rulesets <- ruleset_specs(sitemap_rulesets(), context)
      together <- rv_run(url, rulesets)
      expect_named(together$views, sitemap_rulesets())
      streamed <- rv_run(url, rulesets, stream = TRUE)
      # The attributes too: each view has the run manifest of its ruleset.
      expect_identical(streamed, together)
      for (name in sitemap_rulesets()) {
        alone <- rv_run(url, rulesets[name])
        expect_identical(alone$views[[name]], together$views[[name]])
        expect_identical(alone$requests, together$requests)
        checks <- findings_source_checks(alone$views[[name]])
        fired <- c(fired, paste(name, checks$code[checks$state == "fired"]))
      }
    }
  }
  # The set is one on which the rulesets differ in the state of a check, too.
  scope <- "PROTOCOL_URL_OUT_OF_SCOPE"
  expect_in(paste(sitemap_rulesets(), scope), fired)
  expect_lt(
    sum(fired == paste("google", scope)),
    sum(fired == paste("bing", scope))
  )
})

test_that("a mode without strict checks has the same views", {
  rulesets <- ruleset_specs(sitemap_rulesets())
  url <- op_url("deep/index.xml")
  together <- rv_run(url, rulesets, mode = "non-strict")
  for (name in sitemap_rulesets()) {
    alone <- rv_run(url, rulesets[name], mode = "non-strict")
    expect_identical(
      alone,
      list(
        views = together$views[name],
        requests = together$requests
      )
    )
  }
})
