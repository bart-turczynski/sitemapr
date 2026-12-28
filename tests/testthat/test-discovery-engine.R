# Unit tests for the discovery engine (R/discovery.R, discover_candidates()).
# Offline: candidate fetches go through httr2::local_mocked_responses, so the
# real network is never hit (CRAN-safe).

# httr2 serves the mocked responses (Suggests).
skip_if_not_installed("httr2")

urlset_doc <- function(...) {
  urls <- paste0("<url><loc>", c(...), "</loc></url>", collapse = "")
  paste0(
    '<urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">',
    urls,
    "</urlset>"
  )
}

# A mock dispatcher over a named URL->status map. Bodies default to a small
# urlset for 200s. Every requested URL is recorded in `log_env$urls`.
mock_server <- function(status_map, log_env, body_map = list()) {
  function(req) {
    log_env$urls <- c(log_env$urls, req$url)
    status <- status_map[[req$url]]
    if (is.null(status)) {
      status <- 404L
    }
    body <- body_map[[req$url]]
    if (is.null(body)) {
      body <- urlset_doc("https://x/1")
    }
    httr2::response(
      status_code = status,
      url = req$url,
      headers = list("Content-Type" = "application/xml"),
      body = charToRaw(body)
    )
  }
}

test_that("a 200 promotes a candidate to accepted with a catalog reason", {
  log_env <- new.env()
  httr2::local_mocked_responses(
    mock_server(list("https://example.com/sitemap.xml" = 200L), log_env)
  )
  res <- discover_candidates("https://example.com")
  row <- res[res$candidate_url == "https://example.com/sitemap.xml", ]
  expect_identical(row$status, "accepted")
  expect_identical(row$reason, "catalog-generic")
  expect_identical(row$http_status, 200L)
})

test_that("a CMS hit records the CMS source in the reason", {
  log_env <- new.env()
  httr2::local_mocked_responses(
    mock_server(list("https://example.com/wp-sitemap.xml" = 200L), log_env)
  )
  res <- discover_candidates("https://example.com")
  row <- res[res$candidate_url == "https://example.com/wp-sitemap.xml", ]
  expect_identical(row$status, "accepted")
  expect_identical(row$reason, "catalog-wordpress")
})

test_that("a 404 produces a rejected not-found candidate, never an error", {
  log_env <- new.env()
  httr2::local_mocked_responses(mock_server(list(), log_env)) # all 404
  expect_no_error(res <- discover_candidates("https://example.com"))
  expect_true(all(res$status == "rejected"))
  expect_true(all(res$reason == "not-found"))
})

test_that("the expected non-2xx warning is suppressed during discovery", {
  log_env <- new.env()
  httr2::local_mocked_responses(mock_server(list(), log_env))
  expect_no_warning(discover_candidates("https://example.com"))
})

test_that("a non-404 HTTP error rejects with an http-<status> reason", {
  log_env <- new.env()
  httr2::local_mocked_responses(
    mock_server(list("https://example.com/sitemap.xml" = 500L), log_env)
  )
  res <- discover_candidates("https://example.com")
  row <- res[res$candidate_url == "https://example.com/sitemap.xml", ]
  expect_identical(row$status, "rejected")
  expect_identical(row$reason, "http-500")
})

test_that("a mixed server yields both accepted and rejected rows", {
  log_env <- new.env()
  httr2::local_mocked_responses(
    mock_server(list("https://example.com/sitemap.xml" = 200L), log_env)
  )
  res <- discover_candidates("https://example.com")
  expect_true(any(res$status == "accepted"))
  expect_true(any(res$status == "rejected"))
})

test_that("every candidate row carries guessed-path provenance", {
  log_env <- new.env()
  httr2::local_mocked_responses(mock_server(list(), log_env))
  res <- discover_candidates("https://example.com")
  expect_true(all(res$provenance == "guessed-path"))
})

test_that("each candidate is handed on with its body, and kept without", {
  log_env <- new.env()
  httr2::local_mocked_responses(
    mock_server(list("https://example.com/sitemap.xml" = 200L), log_env)
  )
  log_env$got <- list()
  res <- discover_candidates("https://example.com", read = function(one) {
    body <- if (!is.null(one$rec)) attr(one$rec, "body")
    # One candidate is read before the next one is asked for.
    asked <- utils::tail(log_env$urls, 1L)
    log_env$got <- c(log_env$got, list(list(one$candidate_url, asked, body)))
    if (one$status == "accepted") list(page_count = 7L)
  })
  got <- log_env$got
  expect_identical(vapply(got, `[[`, "", 1L), res$candidate_url)
  expect_identical(vapply(got, `[[`, "", 2L), res$candidate_url)
  hit <- which(res$candidate_url == "https://example.com/sitemap.xml")
  expect_gt(length(got[[hit]][[3L]]), 0L)
  expect_identical(which(res$page_count == 7L), hit)
  records <- attr(res, "records")
  expect_length(records, nrow(res))
  expect_true(all(vapply(records, function(x) is.null(attr(x, "body")), NA)))
})

test_that("robots.txt is requested during discovery by default", {
  log_env <- new.env()
  httr2::local_mocked_responses(mock_server(list(), log_env))
  discover_candidates("https://example.com")
  expect_true(any(grepl("/robots.txt", log_env$urls, fixed = TRUE)))
})

test_that("use_robots = FALSE suppresses the robots.txt request", {
  log_env <- new.env()
  httr2::local_mocked_responses(mock_server(list(), log_env))
  discover_candidates("https://example.com", use_robots = FALSE)
  expect_false(any(grepl("/robots.txt", log_env$urls, fixed = TRUE)))
})

test_that("an SSRF block becomes a rejected 'blocked' candidate", {
  testthat::local_mocked_bindings(
    fetch_source = function(...) {
      rlang::abort("blocked", class = "sitemapr_ssrf_blocked")
    }
  )
  res <- discover_candidates("https://example.com")
  expect_true(all(res$status == "rejected"))
  expect_true(all(res$reason == "blocked"))
  expect_true(all(is.na(res$http_status)))
})

test_that("a transport abort becomes a rejected unreachable candidate", {
  testthat::local_mocked_bindings(
    fetch_source = function(...) {
      rlang::abort("timed out", class = "sitemapr_timeout")
    }
  )
  res <- discover_candidates("https://example.com")
  expect_true(all(res$status == "rejected"))
  expect_true(all(res$reason == "unreachable"))
})

test_that("a body over the limit keeps the status of its answer (#173)", {
  httr2::local_mocked_responses(
    function(req) httr2::response(url = req$url, body = raw(3000L))
  )
  limits <- fetch_limits(max_bytes = 2000)
  res <- discover_candidates("https://example.com", net_limits = limits)
  expect_identical(unique(res$reason), "unreachable")
  expect_identical(unique(res$http_status), 200L)
  # The status is no reason: the audit says what went wrong.
  said <- function(robots_txt, ...) {
    audit <- audit_sitemap(
      "https://example.com",
      from = "root",
      limits = limits,
      robots_txt = robots_txt,
      ...
    )
    message <- audit_findings(audit)$message
    expect_match(message, "larger than the limit", all = FALSE)
    expect_no_match(message, "HTTP 200")
    message
  }
  expect_match(said("User-agent: *"), "No sitemap of", all = FALSE)
  declared <- said(
    "Sitemap: https://example.com/s.xml",
    use_known_paths = FALSE
  )
  expect_match(declared, "s.xml, declared in", all = FALSE)
})

test_that("classify_candidate marks a statusless errored record unreachable", {
  # A fetch record that carries an error_class but no HTTP status (e.g. a
  # connection-level failure surfaced as a record rather than an abort) is a
  # rejected, unreachable candidate.
  rec <- list(error_class = "sitemapr_timeout", status = NA_integer_)
  out <- classify_candidate("generic", "robots", rec)
  expect_identical(out$status, "rejected")
  expect_identical(out$reason, "unreachable")
  expect_true(is.na(out$http_status))
})

# ---- request order through discover_sitemaps() (from discovery.feature) ---
# local_index_server() (helper-concurrency.R) 404s every URL and logs
# each request, so these pin the order discover_sitemaps() fetches the guessed
# paths in.

test_that("discover_sitemaps requests the guessed paths in catalog order", {
  root <- "https://example.com"
  server <- local_index_server(list())
  tree <- discover_sitemaps(root, use_robots = FALSE)
  expect_true(any(endsWith(tree$sitemap_url, "/sitemap.xml")))
  expect_true(any(endsWith(tree$sitemap_url, "/sitemap_index.xml")))
  expect_identical(server$urls, discovery_candidates(root)$candidate_url)
})

test_that("with robots.txt on, the guessed paths keep catalog order", {
  root <- "https://example.com"
  server <- local_index_server(list())
  discover_sitemaps(root)
  robots <- "https://example.com/robots.txt"
  expect_identical(sum(server$urls == robots), 1L)
  expect_identical(
    server$urls[server$urls != robots],
    discovery_candidates(root)$candidate_url
  )
})
