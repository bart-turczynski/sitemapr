sm_url <- "https://example.com/sitemap.xml"

rows_for <- function(loc) sitemap_rows(loc = loc)

codes_for <- function(loc, sitemap_url = NA_character_) {
  validate_protocol(rows_for(loc), sitemap_url = sitemap_url)$code
}

# --- Scope -----------------------------------------------------------------

test_that("a different-host loc produces PROTOCOL_URL_OUT_OF_SCOPE", {
  cc <- codes_for("https://other.com/a", sm_url)
  expect_true("PROTOCOL_URL_OUT_OF_SCOPE" %in% cc)
})

test_that("a loc above the sitemap's directory is out of scope", {
  out <- validate_protocol(
    rows_for("https://example.com/page"),
    sitemap_url = "https://example.com/deep/sitemap.xml"
  )
  expect_true("PROTOCOL_URL_OUT_OF_SCOPE" %in% out$code)
})

test_that("a loc at or below the sitemap's directory is in scope", {
  out <- validate_protocol(
    rows_for(c("https://example.com/deep/a", "https://example.com/deep/sub/b")),
    sitemap_url = "https://example.com/deep/sitemap.xml"
  )
  expect_false("PROTOCOL_URL_OUT_OF_SCOPE" %in% out$code)
})

test_that("scope is not checked when the sitemap URL is unknown", {
  cc <- codes_for("https://other.com/a")
  expect_false("PROTOCOL_URL_OUT_OF_SCOPE" %in% cc)
})

test_that("google + search_console_api waives the directory restriction", {
  out <- validate_protocol(
    rows_for("https://example.com/page"),
    sitemap_url = "https://example.com/deep/sitemap.xml",
    rulesets = ruleset_specs(
      "google",
      ruleset_context(submission_channel = "search_console_api")
    )
  )
  expect_false("PROTOCOL_URL_OUT_OF_SCOPE" %in% out$code)
})

test_that("google + search_console_api keeps the same-host restriction", {
  out <- validate_protocol(
    rows_for("https://other.com/a"),
    sitemap_url = sm_url,
    rulesets = ruleset_specs(
      "google",
      ruleset_context(submission_channel = "search_console_api")
    )
  )
  expect_true("PROTOCOL_URL_OUT_OF_SCOPE" %in% out$code)
})

test_that("google without the API channel does not waive the directory", {
  out <- validate_protocol(
    rows_for("https://example.com/page"),
    sitemap_url = "https://example.com/deep/sitemap.xml",
    rulesets = ruleset_specs("google")
  )
  expect_true("PROTOCOL_URL_OUT_OF_SCOPE" %in% out$code)
})

test_that("yandex keeps the baseline same-or-lower directory mechanics", {
  out <- validate_protocol(
    rows_for("https://example.com/page"),
    sitemap_url = "https://example.com/deep/sitemap.xml",
    rulesets = ruleset_specs("yandex")
  )
  expect_true("PROTOCOL_URL_OUT_OF_SCOPE" %in% out$code)
})

# --- Authority combining (a)+(c) (§12.2c) ---

test_that("google verified cross-submission suppresses out-of-scope", {
  out <- validate_protocol(
    rows_for("https://other.com/a"),
    sitemap_url = sm_url,
    rulesets = ruleset_specs(
      "google",
      ruleset_context(
        submission_channel = "search_console_api",
        property_scope = "https://other.com/",
        authority_evidence = "verified_property_set"
      )
    )
  )
  expect_false("PROTOCOL_URL_OUT_OF_SCOPE" %in% out$code)
})

test_that("a verified property covers only its bound host", {
  out <- validate_protocol(
    rows_for("https://evil.com/a"),
    sitemap_url = sm_url,
    rulesets = ruleset_specs(
      "google",
      ruleset_context(
        submission_channel = "search_console_api",
        property_scope = "https://other.com/",
        authority_evidence = "verified_property_set"
      )
    )
  )
  expect_true("PROTOCOL_URL_OUT_OF_SCOPE" %in% out$code)
})

test_that("google target-host robots.txt reference suppresses out-of-scope", {
  out <- validate_protocol(
    rows_for("https://other.com/a"),
    sitemap_url = sm_url,
    rulesets = ruleset_specs(
      "google",
      ruleset_context(authority_evidence = "target_host_robots_reference")
    )
  )
  expect_false("PROTOCOL_URL_OUT_OF_SCOPE" %in% out$code)
})

test_that("a robots.txt reference does not lift the folder rule", {
  # "Unless you submit your sitemap through Search Console, a sitemap affects
  # only descendants of the parent directory" (Google, build-sitemap; #121).
  scope <- function(context) {
    out <- validate_protocol(
      rows_for(c(
        "https://example.com/deep/a",
        "https://example.com/up",
        "https://other.com/up",
        "http://example.com/up"
      )),
      sitemap_url = "https://example.com/deep/sitemap.xml",
      rulesets = ruleset_specs("google", context)
    )
    out$subject_ref[out$code == "PROTOCOL_URL_OUT_OF_SCOPE"]
  }
  entry <- paste0("https://example.com/deep/sitemap.xml#entry:", 1:4)
  expect_identical(scope(ruleset_context()), entry[2:4])
  # Another scheme is another site, with a robots.txt of its own (RFC 9309
  # section 2.3).
  expect_identical(scope(robots_cross_submission()), entry[[2L]])
  # Search Console lifts it.
  expect_identical(scope(gsc_submission("https://example.com/")), entry[3:4])
})

test_that("yandex never suppresses a cross-site out-of-scope", {
  out <- validate_protocol(
    rows_for("https://other.com/a"),
    sitemap_url = sm_url,
    rulesets = ruleset_specs(
      "yandex",
      ruleset_context(
        submission_channel = "search_console_api",
        property_scope = "https://other.com/",
        authority_evidence = "verified_property_set"
      )
    )
  )
  expect_true("PROTOCOL_URL_OUT_OF_SCOPE" %in% out$code)
})

test_that("bing never suppresses a cross-site out-of-scope", {
  out <- validate_protocol(
    rows_for("https://other.com/a"),
    sitemap_url = sm_url,
    rulesets = ruleset_specs(
      "bing",
      ruleset_context(authority_evidence = "target_host_robots_reference")
    )
  )
  expect_true("PROTOCOL_URL_OUT_OF_SCOPE" %in% out$code)
})

test_that("absent authority under google keeps the out-of-scope finding", {
  out <- validate_protocol(
    rows_for("https://other.com/a"),
    sitemap_url = sm_url,
    rulesets = ruleset_specs("google")
  )
  expect_true("PROTOCOL_URL_OUT_OF_SCOPE" %in% out$code)
})

test_that("the baseline establishes authority from its own evidence set", {
  # sitemaps.org accepts the cross-submit mechanisms; the google arm is tested
  # separately because it additionally gates on the submission channel.
  spec <- list(
    ruleset = "sitemaps.org",
    context = list(authority_evidence = "same_location_default")
  )
  expect_true(loc_authority_established(spec))
  # The robots.txt of another site vouches for that site's pages alone ("you
  # have implicitly proven that you own www.host1.com"), and the location of the
  # sitemap for none. No call reaches this: the baseline has no context.
  pages <- parse_url_adapter(c("https://a.example/", "https://b.example/"))
  covers <- function() {
    loc_authority_covers(spec, pages, own = "https://a.example")
  }
  expect_identical(covers(), c(FALSE, FALSE))
  spec$context$authority_evidence <- "target_host_robots_reference"
  expect_identical(covers(), c(FALSE, TRUE))
})

test_that("a verified property set with no scope covers nothing", {
  # Authority is established, but without a bound property there is no host to
  # compare against, so coverage is withheld rather than assumed.
  spec <- list(
    ruleset = "google",
    context = list(
      authority_evidence = "verified_property_set",
      submission_channel = "search_console_api",
      property_scope = NA_character_
    )
  )
  expect_identical(
    loc_authority_covers(
      spec,
      parse_url_adapter(c("https://a.example/", "https://b.example/")),
      own = "https://a.example"
    ),
    c(FALSE, FALSE)
  )
})
