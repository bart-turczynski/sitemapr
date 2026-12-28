# Unit tests for discover_sitemaps() and its row schema (R/sitemap-tree.R).
# Offline: candidate fetches go through httr2::local_mocked_responses
# (CRAN-safe).

# httr2 serves the mocked responses (Suggests).
skip_if_not_installed("httr2")

tree_urlset <- function(...) {
  urls <- paste0("<url><loc>", c(...), "</loc></url>", collapse = "")
  paste0(
    '<urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">',
    urls,
    "</urlset>"
  )
}

tree_index <- function(...) {
  kids <- paste0("<sitemap><loc>", c(...), "</loc></sitemap>", collapse = "")
  paste0(
    '<sitemapindex xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">',
    kids,
    "</sitemapindex>"
  )
}

# Mock dispatcher: 200 with a mapped body, else 404.
tree_mock <- function(body_map) {
  function(req) {
    body <- body_map[[req$url]]
    if (is.null(body)) {
      return(httr2::response(status_code = 404L, url = req$url))
    }
    if (is.character(body)) {
      body <- charToRaw(body)
    }
    httr2::response(
      status_code = 200L,
      url = req$url,
      headers = list("Content-Type" = "application/xml"),
      body = body
    )
  }
}

test_that("sitemap_tree_cols() is the documented 9-column contract", {
  expect_identical(
    sitemap_tree_cols(),
    c(
      "depth",
      "parent_sitemap",
      "sitemap_url",
      "page_count",
      "gzip",
      "status",
      "reason",
      "reason_code",
      "provenance"
    )
  )
})

test_that("empty_sitemap_tree carries the column contract and types", {
  tree <- empty_sitemap_tree()
  expect_s3_class(tree, "tbl_df")
  expect_identical(nrow(tree), 0L)
  expect_named(tree, sitemap_tree_cols())
  expect_type(tree$depth, "integer")
  expect_type(tree$page_count, "integer")
  expect_type(tree$gzip, "logical")
})

test_that("each result row exposes the documented column contract", {
  httr2::local_mocked_responses(tree_mock(list()))
  tree <- discover_sitemaps("https://example.com")
  expect_named(tree, sitemap_tree_cols())
})

test_that("an accepted candidate row carries status, page_count, and gzip", {
  httr2::local_mocked_responses(tree_mock(list(
    "https://example.com/sitemap.xml" = tree_urlset(
      "https://a/1",
      "https://a/2"
    )
  )))
  tree <- discover_sitemaps("https://example.com")
  row <- tree[tree$sitemap_url == "https://example.com/sitemap.xml", ]
  expect_identical(row$status, "accepted")
  expect_identical(row$page_count, 2L)
  expect_false(row$gzip)
  expect_identical(row$depth, 0L)
  expect_true(is.na(row$parent_sitemap))
  expect_identical(row$provenance, "guessed-path")
})

test_that("a sitemapindex hit counts its child sitemaps as the page_count", {
  httr2::local_mocked_responses(tree_mock(list(
    "https://example.com/sitemap_index.xml" = tree_index(
      "https://example.com/a.xml",
      "https://example.com/b.xml"
    ),
    "https://example.com/a.xml" = tree_urlset("https://a/1"),
    "https://example.com/b.xml" = tree_urlset("https://b/1")
  )))
  tree <- discover_sitemaps("https://example.com")
  row <- tree[tree$sitemap_url == "https://example.com/sitemap_index.xml", ]
  expect_identical(row$status, "accepted")
  expect_identical(row$page_count, 2L)
})

test_that("an accepted index candidate is expanded into depth-1 child rows", {
  httr2::local_mocked_responses(tree_mock(list(
    "https://example.com/sitemap_index.xml" = tree_index(
      "https://example.com/a.xml",
      "https://example.com/b.xml"
    ),
    "https://example.com/a.xml" = tree_urlset("https://a/1"),
    "https://example.com/b.xml" = tree_urlset("https://b/1")
  )))
  tree <- discover_sitemaps("https://example.com")
  kids <- tree[tree$depth == 1L, ]
  expect_setequal(
    kids$sitemap_url,
    c("https://example.com/a.xml", "https://example.com/b.xml")
  )
  expect_true(all(
    kids$parent_sitemap == "https://example.com/sitemap_index.xml"
  ))
  expect_true(all(kids$provenance == "child-of-index"))
  expect_true(all(kids$status == "accepted"))
})

test_that("rejected rows carry status rejected, reason, and NA page_count", {
  httr2::local_mocked_responses(tree_mock(list())) # all 404
  tree <- discover_sitemaps("https://example.com")
  expect_true(all(tree$status == "rejected"))
  expect_true(all(tree$reason == "not-found"))
  expect_true(all(is.na(tree$page_count)))
})

test_that("the tree includes both accepted and rejected candidates", {
  httr2::local_mocked_responses(tree_mock(list(
    "https://example.com/sitemap.xml" = tree_urlset("https://a/1")
  )))
  tree <- discover_sitemaps("https://example.com")
  expect_true(any(tree$status == "accepted"))
  expect_true(any(tree$status == "rejected"))
  # Both an accepted and a rejected URL are present as rows.
  expect_true("https://example.com/sitemap.xml" %in% tree$sitemap_url)
  expect_gt(sum(tree$status == "rejected"), 0L)
})

test_that("all discovery rows are depth 0 with guessed-path provenance", {
  httr2::local_mocked_responses(tree_mock(list()))
  tree <- discover_sitemaps("https://example.com")
  expect_true(all(tree$depth == 0L))
  expect_true(all(is.na(tree$parent_sitemap)))
  expect_true(all(tree$provenance == "guessed-path"))
})

test_that("a candidate whose fetch aborts has no record and no page_count", {
  # A transport failure on one candidate yields a NULL fetch record; the
  # assembler must skip it (no page_count/gzip), not error.
  mock <- function(req) {
    if (grepl("/sitemap\\.xml$", req$url)) {
      op_unreachable()
    }
    httr2::response(status_code = 404L, url = req$url)
  }
  httr2::local_mocked_responses(mock)
  tree <- discover_sitemaps("https://example.com")
  row <- tree[tree$sitemap_url == "https://example.com/sitemap.xml", ]
  expect_identical(row$status, "rejected")
  expect_identical(row$reason, "unreachable")
  expect_true(is.na(row$page_count))
  expect_true(is.na(row$gzip))
})

test_that("a page that is no sitemap is rejected as unparseable", {
  mock <- function(req) {
    if (grepl("/sitemap\\.xml$", req$url)) {
      return(httr2::response(
        status_code = 200L,
        url = req$url,
        headers = list("Content-Type" = "text/html"),
        body = charToRaw(
          "<!DOCTYPE html><html><body>not a sitemap</body></html>"
        )
      ))
    }
    httr2::response(status_code = 404L, url = req$url)
  }
  httr2::local_mocked_responses(mock)
  tree <- discover_sitemaps("https://example.com")
  row <- tree[tree$sitemap_url == "https://example.com/sitemap.xml", ]
  expect_identical(row$status, "rejected")
  expect_identical(row$reason, "unparseable")
  expect_true(is.na(row$page_count))
  expect_false(row$gzip)
})

# ---- request policy propagation ----------------------------------------------

test_that("discovery threads the policy through a candidate redirect hop", {
  candidate <- "https://example.com/sitemap.xml"
  target <- "https://example.com/final.xml"
  mock <- function(req) {
    if (identical(req$url, candidate)) {
      return(httr2::response(
        status_code = 301L,
        url = req$url,
        headers = list(Location = target)
      ))
    }
    if (identical(req$url, target)) {
      return(httr2::response(
        status_code = 200L,
        url = req$url,
        headers = list("Content-Type" = "application/xml"),
        body = charToRaw(tree_urlset("https://a/1"))
      ))
    }
    httr2::response(status_code = 404L, url = req$url)
  }
  httr2::local_mocked_responses(mock)

  sink <- local_policy_spy()
  policy <- spy_policy()
  discover_sitemaps("https://example.com", policy = policy)

  # Both the guessed candidate hop and its redirect target saw the policy.
  expect_true(candidate %in% sink$urls)
  expect_true(target %in% sink$urls)
})

test_that("an index behind a redirect that lists itself is read once (#116)", {
  named <- op_url("sitemap.xml")
  final <- op_url("en/sitemap.xml")
  pages <- list(
    "robots.txt" = sprintf("Sitemap: %s", named),
    "sitemap.xml" = list(status = 301L, headers = list(Location = final)),
    "en/sitemap.xml" = op_index("en/sitemap.xml", "a.xml"),
    "a.xml" = op_urlset("1")
  )
  seen <- op_serve(pages)
  tree <- discover_sitemaps(op_site, use_known_paths = FALSE)
  asked <- seen$urls
  expect_identical(sum(asked == final), 1L)
  expect_identical(tree$sitemap_url, c(named, final, op_url("a.xml")))
  expect_identical(tree$depth, c(0L, 1L, 1L))
  expect_identical(tree$parent_sitemap, c(NA, named, named))
  expect_identical(tree$reason, c("robots", "cycle", NA))
  # An audit makes the same tree of the same requests.
  seen <- op_serve(pages)
  audit <- op_quiet(
    audit_sitemap(op_site, from = "root", use_known_paths = FALSE)
  )
  expect_identical(audit_tree(audit), tree, ignore_attr = TRUE)
  expect_identical(seen$urls, asked)
})

test_that("an index that lists the address it was asked for at is no other", {
  chain <- op_url(c("sitemap.xml", "old/sitemap.xml", "en/sitemap.xml"))
  moved <- function(to) list(status = 301L, headers = list(Location = to))
  for (listed in c("sitemap.xml", "old/sitemap.xml", "en/sitemap.xml")) {
    pages <- list(
      "robots.txt" = sprintf("Sitemap: %s", chain[[1L]]),
      "sitemap.xml" = moved(chain[[2L]]),
      "old/sitemap.xml" = moved(chain[[3L]]),
      "en/sitemap.xml" = op_index(listed, "a.xml"),
      "a.xml" = op_urlset("1")
    )
    run <- function(call, ...) {
      seen <- op_serve(pages)
      out <- op_quiet(call(...))
      urls <- setdiff(chain, op_url("robots.txt"))
      # Every address once: the index was not read again.
      expect_identical(sum(seen$urls %in% urls), 3L)
      expect_identical(sum(seen$urls == op_url("a.xml")), 1L)
      out
    }
    expect_tree <- function(tree, root) {
      expect_identical(tree$sitemap_url, c(root, op_url(c(listed, "a.xml"))))
      expect_identical(tree$depth, c(0L, 1L, 1L))
      expect_identical(tree$reason[2:3], c("cycle", NA))
    }
    root <- run(discover_sitemaps, op_site, use_known_paths = FALSE)
    expect_tree(root, chain[[1L]])
    expect_tree(
      run(discover_sitemaps, chain[[1L]], from = "sitemap"),
      chain[[3L]]
    )
    audit <- run(audit_sitemap, op_site, from = "root", use_known_paths = FALSE)
    expect_identical(audit_tree(audit), root, ignore_attr = TRUE)
    codes <- audit_findings(run(audit_sitemap, chain[[1L]]))$code
    expect_identical(sum(codes == "INDEX_CYCLE_DETECTED"), 1L)
    expect_false("SITEMAP_INDEX_NESTED" %in% codes)
  }
})
