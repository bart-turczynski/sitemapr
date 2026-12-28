# Unit tests for the discovery candidate builder (R/discovery.R).

test_that("candidates carry the documented column contract", {
  cand <- discovery_candidates("https://example.com")
  expect_s3_class(cand, "tbl_df")
  expect_named(
    cand,
    c("candidate_url", "catalog_path", "kind", "source", "loc_key")
  )
})

test_that("candidate URLs join the catalog paths to the root origin", {
  cand <- discovery_candidates("https://example.com")
  expect_true("https://example.com/sitemap.xml" %in% cand$candidate_url)
  expect_true("https://example.com/wp-sitemap.xml" %in% cand$candidate_url)
})

test_that("candidates are tried in catalog order (generic before CMS)", {
  cand <- discovery_candidates("https://example.com")
  last_generic <- max(which(cand$kind == "generic"))
  first_cms <- min(which(cand$kind == "cms"))
  expect_lt(last_generic, first_cms)
  # The very first candidate is the first generic guess.
  expect_identical(cand$candidate_url[[1L]], "https://example.com/sitemap.xml")
})

test_that("a duplicate URL (Shopify == generic /sitemap.xml) is collapsed", {
  cand <- discovery_candidates("https://example.com")
  expect_identical(
    sum(cand$candidate_url == "https://example.com/sitemap.xml"),
    1L
  )
  # The surviving row is the first (generic) occurrence, not the CMS one.
  keep <- cand[cand$candidate_url == "https://example.com/sitemap.xml", ]
  expect_identical(keep$kind, "generic")
})

test_that("the dedup count is the catalog minus the one URL collision", {
  cand <- discovery_candidates("https://example.com")
  cat_rows <- nrow(discovery_catalog())
  # Exactly one URL collision (Shopify /sitemap.xml) is removed.
  expect_identical(nrow(cand), cat_rows - 1L)
})

test_that("a bare-host root is normalized to an https origin", {
  cand <- discovery_candidates("example.com")
  expect_true("https://example.com/sitemap.xml" %in% cand$candidate_url)
})

test_that("a root with a path is reduced to its origin before joining", {
  cand <- discovery_candidates("https://example.com/blog/index.html")
  expect_true("https://example.com/sitemap.xml" %in% cand$candidate_url)
  expect_false(any(grepl("/blog/", cand$candidate_url, fixed = TRUE)))
})

test_that("an explicit non-default port is preserved in candidate URLs", {
  cand <- discovery_candidates("https://example.com:8443")
  expect_true(
    "https://example.com:8443/sitemap.xml" %in% cand$candidate_url
  )
})

test_that("empty or non-scalar root input is rejected", {
  expect_error(discovery_candidates(""), class = "sitemapr_bad_input")
  expect_error(
    discovery_candidates(c("https://a.com", "https://b.com")),
    class = "sitemapr_bad_input"
  )
})

test_that("a robots.txt with many lines is parsed in a few calls (#151)", {
  log <- new.env()
  log$calls <- 0L
  parse <- parse_url_adapter
  local_mocked_bindings(parse_url_adapter = function(...) {
    log$calls <- log$calls + 1L
    parse(...)
  })
  urls <- sprintf("https://a.test/%d.xml", 1:500)
  text <- paste("Sitemap:", rep(urls, 2L), collapse = "\n")
  expect_identical(parse_robots_sitemaps(text), urls)
  one <- log$calls
  expect_identical(
    nrow(robots_candidates("https://a.test", robots_txt = text)),
    500L
  )
  expect_lte(log$calls, one + 3L)
  expect_lte(one, 3L)
})

test_that("many unusable Sitemap: lines give a short warning (#151)", {
  text <- paste("Sitemap:", sprintf("/%d.xml", 1:2000), collapse = "\n")
  warned <- expect_warning(
    parse_robots_sitemaps(text),
    class = "sitemapr_robots_bad_directive"
  )
  shown <- conditionMessage(warned)
  expect_lt(nchar(shown), 500L)
  expect_match(shown, "Skipped 2000", fixed = TRUE)
  expect_match(shown, "/5.xml and 1995 more", fixed = TRUE)
})
