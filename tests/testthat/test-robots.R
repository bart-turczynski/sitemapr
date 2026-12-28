# Unit tests for robots.txt Sitemap: directive discovery (R/robots.R) and its
# integration into discover_sitemaps(). Offline: fetches go through
# httr2::local_mocked_responses (CRAN-safe).

# httr2 serves the mocked responses (Suggests).
skip_if_not_installed("httr2")

robots_urlset <- function(...) {
  urls <- paste0("<url><loc>", c(...), "</loc></url>", collapse = "")
  paste0(
    '<urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">',
    urls,
    "</urlset>"
  )
}

robots_mock <- function(body_map) {
  function(req) {
    body <- body_map[[req$url]]
    if (is.null(body)) {
      return(httr2::response(status_code = 404L, url = req$url))
    }
    ct <- if (grepl("robots\\.txt$", req$url)) {
      "text/plain"
    } else {
      "application/xml"
    }
    httr2::response(
      status_code = 200L,
      url = req$url,
      headers = list("Content-Type" = ct),
      body = charToRaw(body)
    )
  }
}

# ---- parse_robots_sitemaps(): pure directive extraction ----------------------

test_that("parse_robots_sitemaps extracts Sitemap directives in order", {
  txt <- paste(
    "User-agent: *",
    "Disallow: /admin",
    "Sitemap: https://ex.com/a.xml",
    "Sitemap: https://ex.com/b.xml",
    sep = "\n"
  )
  expect_identical(
    parse_robots_sitemaps(txt),
    c("https://ex.com/a.xml", "https://ex.com/b.xml")
  )
})

test_that("parse_robots_sitemaps is case-insensitive, misspelling-ok", {
  txt <- paste(
    "SITEMAP: https://ex.com/a.xml",
    "site-map: https://ex.com/b.xml",
    "  sitemap:   https://ex.com/c.xml  ",
    sep = "\n"
  )
  expect_identical(
    parse_robots_sitemaps(txt),
    c("https://ex.com/a.xml", "https://ex.com/b.xml", "https://ex.com/c.xml")
  )
})

test_that("parse_robots_sitemaps dedups on the full-URL identity key", {
  txt <- paste(
    "Sitemap: https://ex.com/a.xml",
    "Sitemap: https://ex.com/a.xml",
    sep = "\n"
  )
  expect_identical(parse_robots_sitemaps(txt), "https://ex.com/a.xml")
})

test_that("parse_robots_sitemaps skips non-http directives with a warning", {
  txt <- paste(
    "Sitemap: /relative/sitemap.xml",
    "Sitemap: ftp://ex.com/s.xml",
    "Sitemap: https://ex.com/ok.xml",
    sep = "\n"
  )
  expect_warning(
    out <- parse_robots_sitemaps(txt),
    class = "sitemapr_robots_bad_directive"
  )
  expect_identical(out, "https://ex.com/ok.xml")
})

test_that("a comment after a sitemap's address is no part of it", {
  txt <- paste(
    "Sitemap: https://ex.com/a.xml # main",
    "Sitemap: https://ex.com/b.xml#frag",
    "Sitemap: # none",
    sep = "\n"
  )
  expect_no_warning(out <- parse_robots_sitemaps(txt))
  expect_identical(out, c("https://ex.com/a.xml", "https://ex.com/b.xml"))
})

test_that("a directive on a host rurl warns about is kept", {
  # SITE-xuhfmlvu: warning-invalid-tld is a usable parse, not a bad directive.
  expect_no_warning(
    out <- parse_robots_sitemaps("Sitemap: https://example.test/a%41")
  )
  expect_length(out, 1L)
})

test_that("a directive with a bad port is skipped with a true warning", {
  expect_warning(
    out <- parse_robots_sitemaps(
      "Sitemap: https://a.com:99999/s.xml\nSitemap: https://a.com/ok.xml"
    ),
    "not usable absolute http\\(s\\) URLs: https://a.com:99999/s.xml",
    class = "sitemapr_robots_bad_directive"
  )
  expect_identical(out, "https://a.com/ok.xml")
})

test_that("parse_robots_sitemaps returns empty for only invalid directives", {
  expect_warning(
    out <- parse_robots_sitemaps("Sitemap: /relative/sitemap.xml"),
    class = "sitemapr_robots_bad_directive"
  )

  expect_identical(out, character(0))
})

test_that("parse_robots_sitemaps returns empty when there are no directives", {
  expect_identical(
    parse_robots_sitemaps("User-agent: *\nDisallow: /"),
    character(0)
  )
})

# ---- discover_robots_sitemaps(): fetch + parse -------------------------------

test_that("discover_robots_sitemaps returns URLs from a fetched robots.txt", {
  httr2::local_mocked_responses(robots_mock(list(
    "https://ex.com/robots.txt" = "Sitemap: https://ex.com/a.xml"
  )))
  urls <- discover_robots_sitemaps("https://ex.com")
  expect_identical(as.character(urls), "https://ex.com/a.xml")
  # The file the directives came from rides along for root audits.
  expect_identical(attr(urls, "robots_url"), "https://ex.com/robots.txt")
})

test_that("discover_robots_sitemaps returns empty on a missing robots.txt", {
  httr2::local_mocked_responses(robots_mock(list())) # 404
  expect_identical(discover_robots_sitemaps("https://ex.com"), character(0))
})

test_that("discover_robots_sitemaps swallows a transport failure", {
  httr2::local_mocked_responses(function(req) op_unreachable())
  expect_identical(discover_robots_sitemaps("https://ex.com"), character(0))
})

test_that("discover_robots_sitemaps returns empty for an empty robots body", {
  httr2::local_mocked_responses(function(req) {
    httr2::response(
      status_code = 200L,
      url = req$url,
      headers = list("Content-Type" = "text/plain"),
      body = raw(0L)
    )
  })

  expect_identical(discover_robots_sitemaps("https://ex.com"), character(0))
})

# ---- SITE-udiqjraa: an undecodable robots.txt body degrades ------------------

# A 200 text/plain response whose body is binary: ZIP magic, then a NUL
# followed by a non-NUL, which is exactly what makes rawToChar() raise.
binary_robots_mock <- function(req) {
  httr2::response(
    status_code = 200L,
    url = req$url,
    headers = list("Content-Type" = "text/plain"),
    body = as.raw(c(0x50, 0x4B, 0x03, 0x04, 0x00, 0x61, 0x00, 0x61))
  )
}

test_that("a binary robots.txt body yields no directives, not an error", {
  # Regression: this raised a bare simpleError ("embedded nul in string"),
  # which violates the classed-conditions contract and aborted the caller.
  httr2::local_mocked_responses(binary_robots_mock)
  expect_no_error(out <- discover_robots_sitemaps("https://ex.com"))
  expect_identical(out, character(0))
})

test_that("discovery completes over an origin with a binary robots.txt", {
  # The public entry point is where the bare error used to surface. Discovery
  # must fall back to the guessed catalog paths rather than abort the walk.
  httr2::local_mocked_responses(binary_robots_mock)
  expect_no_error(tree <- discover_sitemaps("https://ex.com"))
  expect_gt(nrow(tree), 0L)
})

test_that("a UTF-16 robots.txt degrades rather than aborting", {
  # The other realistic NUL-bearing body: a mis-encoded robots.txt. Its BOM is
  # not UTF-8, so the decode is refused and no directive is recoverable.
  httr2::local_mocked_responses(function(req) {
    utf16 <- iconv(
      "Sitemap: https://ex.com/a.xml",
      "UTF-8",
      "UTF-16LE",
      toRaw = TRUE
    )[[1L]]
    httr2::response(
      status_code = 200L,
      url = req$url,
      headers = list("Content-Type" = "text/plain"),
      body = c(as.raw(c(0xFF, 0xFE)), utf16)
    )
  })
  expect_identical(discover_robots_sitemaps("https://ex.com"), character(0))
})

test_that("a UTF-8 BOM does not hide a first-line Sitemap directive", {
  # Sharing text_as_string()'s BOM strip fixes this too: U+FEFF is not
  # whitespace, so a bare decode left it glued to the directive name.
  httr2::local_mocked_responses(function(req) {
    httr2::response(
      status_code = 200L,
      url = req$url,
      headers = list("Content-Type" = "text/plain"),
      body = c(
        as.raw(c(0xEF, 0xBB, 0xBF)),
        charToRaw("Sitemap: https://ex.com/a.xml")
      )
    )
  })
  urls <- discover_robots_sitemaps("https://ex.com")
  expect_identical(as.character(urls), "https://ex.com/a.xml")
  # The file the directives came from rides along for root audits.
  expect_identical(attr(urls, "robots_url"), "https://ex.com/robots.txt")
})

test_that("an undecodable robots.txt line leaves the other directives (#54)", {
  httr2::local_mocked_responses(function(req) {
    httr2::response(
      status_code = 200L,
      url = req$url,
      headers = list("Content-Type" = "text/plain"),
      body = c(
        charToRaw("Sitemap: https://ex.com/a.xml\n# caf"),
        as.raw(0xE9),
        charToRaw("\nSitemap: https://ex.com/b.xml\n")
      )
    )
  })
  expect_no_warning(urls <- discover_robots_sitemaps("https://ex.com"))
  expect_identical(
    as.character(urls),
    c("https://ex.com/a.xml", "https://ex.com/b.xml")
  )
})

test_that("decode_text_or_null degrades where text_as_string aborts", {
  expect_identical(decode_text_or_null(charToRaw("ok")), "ok")
  expect_null(decode_text_or_null(as.raw(c(0x00, 0x61))))
  expect_null(decode_text_or_null(as.raw(c(0xFF, 0xFE, 0x61, 0x00))))
  # The strict sibling still aborts on the same bytes, classed.
  expect_error(
    text_as_string(as.raw(c(0x00, 0x61))),
    class = "sitemapr_text_parse_error"
  )
})

# ---- discover_sitemaps() integration ---

test_that("discovery finds a non-catalog sitemap listed in robots.txt", {
  httr2::local_mocked_responses(robots_mock(list(
    "https://ex.com/robots.txt" = "Sitemap: https://ex.com/custom/deep.xml",
    "https://ex.com/custom/deep.xml" = robots_urlset(
      "https://ex.com/1",
      "https://ex.com/2"
    )
  )))
  tree <- discover_sitemaps("https://ex.com")
  row <- tree[tree$sitemap_url == "https://ex.com/custom/deep.xml", ]
  expect_identical(nrow(row), 1L)
  expect_identical(row$status, "accepted")
  expect_identical(row$provenance, "robots")
  expect_identical(row$reason, "robots")
  expect_identical(row$page_count, 2L)
})

test_that("a URL in both robots.txt and the catalog dedups to robots", {
  # /sitemap.xml is a catalog guess; listing it in robots.txt should yield a
  # single row with robots provenance, not two rows.
  httr2::local_mocked_responses(robots_mock(list(
    "https://ex.com/robots.txt" = "Sitemap: https://ex.com/sitemap.xml",
    "https://ex.com/sitemap.xml" = robots_urlset("https://ex.com/1")
  )))
  tree <- discover_sitemaps("https://ex.com")
  row <- tree[tree$sitemap_url == "https://ex.com/sitemap.xml", ]
  expect_identical(nrow(row), 1L)
  expect_identical(row$provenance, "robots")
})

test_that("use_robots = FALSE ignores robots.txt directives", {
  httr2::local_mocked_responses(robots_mock(list(
    "https://ex.com/robots.txt" = "Sitemap: https://ex.com/custom/deep.xml",
    "https://ex.com/custom/deep.xml" = robots_urlset("https://ex.com/1")
  )))
  tree <- discover_sitemaps("https://ex.com", use_robots = FALSE)
  expect_false("https://ex.com/custom/deep.xml" %in% tree$sitemap_url)
  expect_true(all(tree$provenance == "guessed-path"))
})

test_that("use_known_paths = FALSE keeps only robots rows", {
  httr2::local_mocked_responses(robots_mock(list(
    "https://ex.com/robots.txt" = "Sitemap: https://ex.com/custom/deep.xml",
    "https://ex.com/custom/deep.xml" = robots_urlset("https://ex.com/1")
  )))
  tree <- discover_sitemaps("https://ex.com", use_known_paths = FALSE)
  expect_true(all(tree$provenance == "robots"))
  expect_identical(
    tree$sitemap_url[tree$depth == 0L],
    "https://ex.com/custom/deep.xml"
  )
})

test_that("both sources off yields an empty tree", {
  httr2::local_mocked_responses(robots_mock(list()))
  tree <- discover_sitemaps(
    "https://ex.com",
    use_robots = FALSE,
    use_known_paths = FALSE
  )
  expect_identical(nrow(tree), 0L)
  expect_named(tree, sitemap_tree_cols())
})

test_that("a robots-listed index is expanded like any accepted index", {
  index <- paste0(
    '<sitemapindex xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">',
    "<sitemap><loc>https://ex.com/child.xml</loc></sitemap>",
    "</sitemapindex>"
  )
  httr2::local_mocked_responses(robots_mock(list(
    "https://ex.com/robots.txt" = "Sitemap: https://ex.com/idx.xml",
    "https://ex.com/idx.xml" = index,
    "https://ex.com/child.xml" = robots_urlset(
      "https://ex.com/1",
      "https://ex.com/2"
    )
  )))
  tree <- discover_sitemaps("https://ex.com", use_known_paths = FALSE)
  root <- tree[tree$sitemap_url == "https://ex.com/idx.xml", ]
  child <- tree[tree$sitemap_url == "https://ex.com/child.xml", ]
  expect_identical(root$provenance, "robots")
  expect_identical(child$provenance, "child-of-index")
  expect_identical(child$depth, 1L)
  expect_identical(child$page_count, 2L)
})

# ---- request policy propagation ----------------------------------------------

test_that("discover_robots_sitemaps threads the policy to the robots.txt hop", {
  httr2::local_mocked_responses(robots_mock(list(
    "https://ex.com/robots.txt" = "Sitemap: https://ex.com/a.xml"
  )))
  sink <- local_policy_spy()
  policy <- spy_policy()
  discover_robots_sitemaps("https://ex.com", policy = policy)
  expect_true("https://ex.com/robots.txt" %in% sink$urls)
})

test_that("discovery threads the policy to robots.txt and its candidate", {
  httr2::local_mocked_responses(robots_mock(list(
    "https://ex.com/robots.txt" = "Sitemap: https://ex.com/deep.xml",
    "https://ex.com/deep.xml" = robots_urlset("https://ex.com/1")
  )))
  sink <- local_policy_spy()
  policy <- spy_policy()
  discover_sitemaps("https://ex.com", policy = policy)
  expect_true("https://ex.com/robots.txt" %in% sink$urls)
  expect_true("https://ex.com/deep.xml" %in% sink$urls)
})

# ---- discover_sitemaps(robots_txt = ): supplied robots.txt text ---

test_that("supplied robots_txt yields one row per declared sitemap", {
  # The origin's own robots.txt is never requested: a hit on it fails the test.
  seen <- new.env(parent = emptyenv())
  seen$urls <- character(0)
  served <- robots_mock(list(
    "https://ex.com/robots.txt" = "Sitemap: https://ex.com/deployed.xml",
    "https://ex.com/a.xml" = robots_urlset("https://ex.com/1"),
    "https://ex.com/b.xml" = robots_urlset(
      "https://ex.com/1",
      "https://ex.com/2"
    )
  ))
  httr2::local_mocked_responses(function(req) {
    seen$urls <- c(seen$urls, req$url)
    served(req)
  })
  draft <- paste(
    "User-agent: *",
    "Sitemap: https://ex.com/a.xml",
    "Sitemap: https://ex.com/b.xml",
    "Sitemap: https://ex.com/missing.xml",
    sep = "\n"
  )
  tree <- discover_sitemaps(
    "https://ex.com",
    robots_txt = draft,
    use_known_paths = FALSE
  )
  expect_false("https://ex.com/robots.txt" %in% seen$urls)
  expect_identical(
    tree$sitemap_url,
    c(
      "https://ex.com/a.xml",
      "https://ex.com/b.xml",
      "https://ex.com/missing.xml"
    )
  )
  expect_true(all(tree$provenance == "robots"))
  expect_identical(tree$status, c("accepted", "accepted", "rejected"))
  expect_identical(tree$reason, c("robots", "robots", "not-found"))
  expect_identical(tree$page_count, c(1L, 2L, NA))
})

test_that("supplied robots_txt matches discovery from the fetched file", {
  body <- paste(
    "Sitemap: https://ex.com/custom/deep.xml",
    "Sitemap: https://ex.com/x.xml",
    sep = "\n"
  )
  httr2::local_mocked_responses(robots_mock(list(
    "https://ex.com/robots.txt" = body,
    "https://ex.com/custom/deep.xml" = robots_urlset("https://ex.com/1")
  )))
  expect_identical(
    discover_sitemaps("https://ex.com", robots_txt = body),
    discover_sitemaps("https://ex.com")
  )
})

test_that("supplied robots_txt accepts lines and a leading BOM", {
  httr2::local_mocked_responses(robots_mock(list(
    "https://ex.com/a.xml" = robots_urlset("https://ex.com/1")
  )))
  tree <- discover_sitemaps(
    "https://ex.com",
    robots_txt = c("\ufeffSitemap: https://ex.com/a.xml", "User-agent: *"),
    use_known_paths = FALSE
  )
  expect_identical(tree$sitemap_url, "https://ex.com/a.xml")
  expect_identical(tree$status, "accepted")
})

test_that("a supplied robots-declared index is expanded", {
  index <- paste0(
    '<sitemapindex xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">',
    "<sitemap><loc>https://ex.com/child.xml</loc></sitemap>",
    "</sitemapindex>"
  )
  httr2::local_mocked_responses(robots_mock(list(
    "https://ex.com/idx.xml" = index,
    "https://ex.com/child.xml" = robots_urlset("https://ex.com/1")
  )))
  tree <- discover_sitemaps(
    "https://ex.com",
    robots_txt = "Sitemap: https://ex.com/idx.xml",
    use_known_paths = FALSE
  )
  expect_identical(tree$depth, c(0L, 1L))
  expect_identical(tree$parent_sitemap[[2L]], "https://ex.com/idx.xml")
})

test_that("supplied robots_txt with no directives yields an empty tree", {
  httr2::local_mocked_responses(robots_mock(list()))
  tree <- discover_sitemaps(
    "https://ex.com",
    robots_txt = "User-agent: *\nDisallow: /",
    use_known_paths = FALSE
  )
  expect_identical(nrow(tree), 0L)
  expect_named(tree, sitemap_tree_cols())
})

test_that("robots_txt rejects bad input and contradictory arguments", {
  expect_error(
    discover_sitemaps("https://ex.com", robots_txt = NA_character_),
    class = "sitemapr_bad_input"
  )
  expect_error(
    discover_sitemaps("https://ex.com", robots_txt = 1),
    class = "sitemapr_bad_input"
  )
  expect_error(
    discover_sitemaps(
      "https://ex.com",
      robots_txt = "Sitemap: x",
      use_robots = FALSE
    ),
    class = "sitemapr_bad_input"
  )
  expect_error(
    discover_sitemaps(
      "https://ex.com/sitemap.xml",
      from = "sitemap",
      robots_txt = "Sitemap: https://ex.com/a.xml"
    ),
    class = "sitemapr_bad_input"
  )
})

test_that("non-UTF-8 robots_txt aborts rather than reading empty", {
  latin1 <- "Sitemap: https://ex.com/a.xml\n# caf\xe9"
  Encoding(latin1) <- "bytes"
  expect_error(
    discover_sitemaps("https://ex.com", robots_txt = latin1),
    class = "sitemapr_bad_input"
  )
})
