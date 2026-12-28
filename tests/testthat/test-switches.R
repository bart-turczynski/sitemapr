# A switch must be TRUE or FALSE (#111). Anything else once counted as FALSE,
# so the caller believed that a check ran and found nothing.

test_that("a switch that is not TRUE or FALSE stops a call before any fetch", {
  seen <- op_serve(list("a.xml" = op_urlset("1")))
  page <- op_url("a.xml")
  calls <- list(
    check_robots = function(x) validate_sitemap(page, check_robots = x),
    check_robots.engine = function(x) {
      validate_sitemap_ruleset(page, "google", check_robots = x)
    },
    inspect_pages = function(x) validate_sitemaps(page, inspect_pages = x),
    inspect_pages.robots = function(x) {
      validate_sitemap_robots(page, inspect_pages = x)
    },
    collect = function(x) audit_sitemap(page, collect = x),
    use_robots = function(x) {
      audit_sitemap(op_site, from = "root", use_robots = x)
    },
    use_robots.tree = function(x) {
      discover_sitemaps(op_site, use_robots = x, robots_txt = "Sitemap: /a.xml")
    },
    use_known_paths = function(x) {
      audit_sitemap(op_site, from = "root", use_known_paths = x)
    },
    use_known_paths.tree = function(x) {
      discover_sitemaps(op_site, use_known_paths = x)
    }
  )
  switch <- sub("[.].*$", "", names(calls))
  for (i in seq_along(calls)) {
    for (bad in list("TRUE", 1, NA, NULL, c(TRUE, TRUE))) {
      expect_error(
        calls[[i]](bad),
        sprintf("`%s` must be TRUE or FALSE.", switch[[i]]),
        fixed = TRUE,
        class = "sitemapr_bad_input"
      )
    }
  }
  expect_length(seen$urls, 0L)
  for (bad in list("TRUE", 1, NA, NULL, c(TRUE, TRUE))) {
    expect_error(
      request_retry(retry_on_failure = bad),
      "`retry_on_failure` must be TRUE or FALSE.",
      fixed = TRUE
    )
  }
})

test_that("a named TRUE is TRUE, and does not change what a refusal says", {
  path <- op_file(op_urlset("1"))
  expect_error(
    validate_sitemap(path, check_robots = c(a = TRUE), offline = TRUE),
    "`offline = TRUE` cannot be combined with `check_robots`,",
    fixed = TRUE
  )
})
