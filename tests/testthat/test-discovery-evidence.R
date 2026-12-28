test_that("index and discovery retain clean siblings and one refusal", {
  root <- "https://example.com/index.xml"
  clean <- "https://example.com/map.xml"
  refused <- "https://:sample@example.com/map.xml"
  page <- "https://example.com/page"
  for (pair in list(c(clean, refused), c(refused, clean))) {
    server <- local_index_server(setNames(
      list(index_xml(pair[1], pair[2]), urlset_xml(page)),
      c(root, clean)
    ))
    a <- audit_sitemap(root)
    expect_identical(server$urls, c(root, clean))
    expect_identical(audit_urls(a)$loc, page)
    expect_equal(sum(audit_findings(a)$code == "FETCH_SSRF_BLOCKED"), 1L)
    expect_false(any(grepl("sample", a$problems$message, fixed = TRUE)))

    for (declared in list(pair, c(root, refused))) {
      server$urls <- character()
      b <- audit_sitemap(
        "https://example.com/",
        from = "root",
        robots_txt = paste("Sitemap:", declared, collapse = "\n"),
        use_known_paths = FALSE
      )
      expected <- if (root %in% declared) c(root, clean) else clean
      expect_identical(server$urls, expected)
      f <- audit_findings(b)
      block <- f[f$code == "FETCH_SSRF_BLOCKED", ]
      expect_equal(nrow(block), 1L)
      expect_match(block$message, "supplied robots_txt", fixed = TRUE)
      expect_false(any(grepl("sample", block$message, fixed = TRUE)))
      refs <- attr(f, "source_checks")$source
      expect_false(any(grepl("sample", refs, fixed = TRUE)))
    }
  }
})

test_that("a sitemap past the depth limit is shown without its login", {
  root <- "https://example.com/index.xml"
  nested <- "https://example.com/nested.xml"
  clean <- "https://example.com/map.xml"
  refused <- "https://:sample@example.com/map.xml"
  server <- local_index_server(setNames(
    list(index_xml(nested), index_xml(clean, refused)),
    c(root, nested)
  ))
  a <- audit_sitemap(root, index_limits = index_limits(max_depth = 1L))
  expect_identical(server$urls, c(root, nested))
  shown <- "https://redacted:@example.com/map.xml"
  expect_identical(a$tree$sitemap_url, c(nested, clean, shown))
  f <- audit_findings(a)
  refs <- attr(f, "source_checks")$source
  expect_false(any(grepl("sample", refs, fixed = TRUE)))
  expect_false(any(grepl("sample", a$problems$message, fixed = TRUE)))
  expect_false(any(grepl("sample", f$message, fixed = TRUE)))
})

test_that("refused declarations that differ in their login look the same", {
  urls <- c(
    "https://:sample@example.com/map.xml",
    "https://reader@example.com/map.xml"
  )
  server <- local_index_server(list())
  a <- audit_sitemap(
    "https://example.com/",
    from = "root",
    robots_txt = paste("Sitemap:", urls, collapse = "\n"),
    use_known_paths = FALSE
  )
  expect_length(server$urls, 0L)
  f <- audit_findings(a)
  shown <- "https://redacted:@example.com/map.xml"
  expect_identical(audit_tree(a)$sitemap_url, c(shown, shown))
  expect_setequal(f$subject_ref[f$code == "FETCH_SSRF_BLOCKED"], shown)
  expect_setequal(attr(f, "source_checks")$source, shown)
})

test_that("a partial robots response cannot prove URL loss", {
  skip_if_not_installed("httr2")
  site <- "https://example.com/"
  robots <- paste0(site, "robots.txt")
  leaf <- paste0(site, "map.xml")
  status <- 200L
  pages <- urlset_xml(paste0(site, "one"), paste0(site, "two"))
  seen <- new.env(parent = emptyenv())
  seen$urls <- character()
  httr2::local_mocked_responses(function(req) {
    seen$urls <- c(seen$urls, req$url)
    stopifnot(req$url %in% c(robots, leaf))
    directive <- req$url == robots
    httr2::response(
      status_code = if (directive) status else 200L,
      url = req$url,
      body = charToRaw(if (directive) paste("Sitemap:", leaf) else pages)
    )
  })
  capture <- function() {
    audit_sitemap(site, from = "root", use_known_paths = FALSE, coverage = TRUE)
  }
  old <- capture()
  pages <- urlset_xml(paste0(site, "one"))
  status <- 206L
  partial <- capture()
  status <- 200L
  full <- capture()
  compare <- function(x) compare_sitemap_audits(old, x, coverage = TRUE)
  expect_identical(compare(partial)$missing_urls$status, "unobserved")
  expect_identical(compare(full)$missing_urls$status, "confirmed_absent")
  expect_identical(seen$urls, rep(c(robots, leaf), 3L))
})
