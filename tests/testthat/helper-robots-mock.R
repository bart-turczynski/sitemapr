# The shared mocked robots.txt transport. Lives in a helper because two test
# files drive it: the producer tests (test-robots-validate.R) and the
# robots-aware entry-point tests (test-validate-sitemap-robots.R).
#
# A mocked robots.txt transport. Each origin's /robots.txt gets a deterministic
# response keyed on its host: `disallow.example` blocks `/private`,
# `allow.example` serves a body that allows everything, `missing.example` 404s
# (allow-all), and `boom.example` 500s (indeterminate).
mock_robots <- function(req) {
  host <- httr2::url_parse(req$url)$hostname
  if (identical(host, "disallow.example")) {
    return(httr2::response(
      status_code = 200L,
      url = req$url,
      body = charToRaw("User-agent: *\nDisallow: /private\n")
    ))
  }
  if (identical(host, "allow.example")) {
    return(httr2::response(
      status_code = 200L,
      url = req$url,
      body = charToRaw("User-agent: *\nDisallow: /other\n")
    ))
  }
  if (identical(host, "missing.example")) {
    return(httr2::response(status_code = 404L, url = req$url, body = raw(0)))
  }
  httr2::response(status_code = 503L, url = req$url, body = raw(0))
}

with_robots <- function(code) {
  testthat::skip_if_not_installed("httr2")
  httr2::with_mocked_responses(mock_robots, code)
}

# With a robotstxtr that takes no safety settings (0.3.1), sitemapr makes no
# request through it (seor ADR 0016 §2), so a test of the check skips.
skip_if_no_robots_check <- function() {
  testthat::skip_if_not_installed("robotstxtr")
  testthat::skip_if_not(
    robotstxtr_takes_settings(),
    "robotstxtr takes the safety settings"
  )
}

# robotstxtr as a build without a matcher for the engine answers: what the
# status of robots.txt settles stays, and no rule is applied to a URL. Every
# engine has a matcher since robotstxtr 0.4.0, so a test has to take it away.
local_no_matcher <- function(env = parent.frame()) {
  without <- function(decide) {
    # Before the mock takes its name.
    force(decide)
    function(...) {
      out <- decide(...)
      at <- which(out$results$matcher_status == "evaluated")
      out$results$matcher_status[at] <- "capability_unavailable"
      out$results$reason[at] <- "matcher_capability_unavailable"
      out$results$url_decision[at] <- NA_character_
      out$results$matched_line[at] <- NA_integer_
      out$results$matched_rule_type[at] <- "unknown"
      out$results$matched_rule_value[at] <- NA_character_
      out
    }
  }
  testthat::local_mocked_bindings(
    robots_engine_decisions = without(robots_engine_decisions),
    robots_engine_text = without(robots_engine_text),
    .env = env
  )
}
