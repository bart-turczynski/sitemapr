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
  expect_identical(scope(ruleset_context_robots()), entry[[2L]])
  # Search Console lifts it.
  expect_identical(
    scope(ruleset_context_gsc("https://example.com/")),
    entry[3:4]
  )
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

# --- What differs, and what helps (#154) -----------------------------------

# The out-of-scope findings on `loc`, one for each, with the message from the
# reason on.
scope_said <- function(loc, sitemap_url, rulesets = ruleset_specs()) {
  out <- validate_protocol(
    rows_for(loc),
    sitemap_url = sitemap_url,
    rulesets = rulesets
  )
  out <- out[out$code == "PROTOCOL_URL_OUT_OF_SCOPE", ]
  start <- sprintf(
    "<loc> '%s' is outside the scope of the sitemap %s: ",
    loc,
    sitemap_url
  )
  expect_true(all(startsWith(out$message, start)))
  list(
    reason = substring(out$message, nchar(start) + 1L),
    hint = out$remediation_hint
  )
}

test_that("an out-of-scope loc is told which part of it differs", {
  said <- scope_said(
    c(
      "http://ex.test/deep/x",
      "https://www.ex.test/deep/x",
      "https://ex.test:8443/deep/x",
      "https://ex.test/x"
    ),
    "https://ex.test/deep/sitemap.xml"
  )
  expect_identical(
    said$reason,
    c(
      "its scheme is http, not https.",
      "its host is www.ex.test, not ex.test.",
      "its port is 8443, not 443.",
      "it is not in the sitemap's folder, /deep/, or below it."
    )
  )
  expect_match(said$hint[[1L]], "^Use https for the sitemap and for its pages")
  expect_match(said$hint[[2L]], "in a sitemap on its own host", fixed = TRUE)
  expect_match(said$hint[[3L]], "^Use the same port for the sitemap")
  expect_match(said$hint[[4L]], "^Move the sitemap to the page's folder")
  # Only for a folder does it help to move the sitemap, and there no robots.txt
  # does (#121).
  expect_identical(
    grepl("Move the sitemap", said$hint, fixed = TRUE),
    c(FALSE, FALSE, FALSE, TRUE)
  )
  expect_identical(
    grepl("robots.txt", said$hint, fixed = TRUE),
    c(TRUE, TRUE, TRUE, FALSE)
  )
  expect_match(said$hint, "Search Console", fixed = TRUE, all = TRUE)
})

test_that("several differences are all named", {
  said <- scope_said(
    c(
      "http://ex.test:8080/x",
      "http://other.test/x",
      "http://ex.test:443/deep/x"
    ),
    "https://ex.test/deep/sitemap.xml"
  )
  expect_identical(
    said$reason,
    c(
      paste0(
        "its scheme is http, not https; its port is 8080, not 443; it is ",
        "not in the sitemap's folder, /deep/, or below it."
      ),
      paste0(
        "its scheme is http, not https; its host is other.test, not ex.test; ",
        "it is not in the sitemap's folder, /deep/, or below it."
      ),
      # Port 443 is what https has without one.
      "its scheme is http, not https."
    )
  )
  # Each part has its advice.
  expect_match(said$hint[[1L]], "Use https", fixed = TRUE)
  expect_match(said$hint[[1L]], "Use the same port", fixed = TRUE)
  expect_match(said$hint[[1L]], "Move the sitemap", fixed = TRUE)
  # For a page of another host, that depends on where it gets listed.
  expect_no_match(said$hint[[2L]], "Use https|Move the sitemap")
  expect_match(said$hint[[2L]], "in the page's folder", fixed = TRUE)
})

test_that("a ruleset checked alone has the text of a run of them all", {
  # Google lifts the folder rule for a sitemap submitted in Search Console. The
  # reason still states the fact, and the advice says what Google makes of it.
  submitted <- ruleset_context(submission_channel = "search_console_api")
  said <- lapply(
    list("google", sitemap_rulesets()),
    function(names) {
      scope_said(
        c("https://other.test/x", "http://ex.test/x"),
        "https://ex.test/deep/sitemap.xml",
        ruleset_specs(names, submitted)
      )
    }
  )
  expect_identical(said[[1L]], said[[2L]])
  expect_match(said[[1L]]$reason, "not in the sitemap's folder", all = TRUE)
  expect_match(
    said[[1L]]$hint,
    "The folder doesn't matter to Google for a sitemap submitted in Search",
    fixed = TRUE,
    all = TRUE
  )
})

test_that("a line of a text sitemap has the same reason", {
  out <- validate_loc_urls(
    rows_for("http://ex.test/x"),
    "https://ex.test/sitemap.txt",
    base = "https://ex.test/sitemap.txt",
    text = TRUE
  )
  expect_identical(
    out$message,
    paste(
      "Line 1: 'http://ex.test/x' is outside the scope of the sitemap",
      "https://ex.test/sitemap.txt: its scheme is http, not https."
    )
  )
  expect_match(out$remediation_hint, "Use https", fixed = TRUE)
})
