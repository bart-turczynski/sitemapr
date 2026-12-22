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
