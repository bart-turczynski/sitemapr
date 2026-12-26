skip_if_not_installed("httr2")

# The suite bridge still runs ssrfr's URL checks before calling this mock.
record_fetches <- function(
  locs = "https://example.com/page",
  env = parent.frame()
) {
  seen <- new.env(parent = emptyenv())
  seen$urls <- character()
  httr2::local_mocked_responses(
    function(req) {
      seen$urls <- c(seen$urls, req$url)
      httr2::response(
        status_code = 200L,
        url = req$url,
        body = charToRaw(paste(locs, collapse = "\n"))
      )
    },
    env = env
  )
  seen
}

test_that("submitted URLs retain the guard's userinfo refusal", {
  seen <- record_fetches()
  for (url in c(
    "https://:sample@example.com/map.txt",
    ":sample@example.com/map.txt",
    "https://%00:sample@example.com/map.txt",
    "https://reader:sample@example.com/map.txt",
    "https://sample@example.com/map.txt"
  )) {
    cnd <- rlang::catch_cnd(read_sitemap(url))
    expect_s3_class(cnd, "sitemapr_ssrf_blocked")
    expect_identical(cnd$reason, "userinfo")
    expect_false(grepl("sample", conditionMessage(cnd), fixed = TRUE))
    expect_identical(sitemap_tree(url, from = "sitemap")$reason, "blocked")
    expect_identical(unique(sitemap_tree(url)$reason), "blocked")
    probe <- probe_url(url)
    expect_identical(probe$detected_type, "fetch_error")
    expect_false(grepl("sample", probe$final_url, fixed = TRUE))
  }
  expect_length(seen$urls, 0L)
})

test_that("a refused source never masks a clean source or borrows its rows", {
  seen <- record_fetches()
  clean <- "https://example.com/map.txt"
  refused <- "https://:sample@example.com/map.txt"
  for (pair in list(c(clean, refused), c(refused, clean))) {
    seen$urls <- character()
    urls <- c(pair, paste0(clean, "#duplicate"), refused)
    rec <- create_source_records(urls)
    expect_identical(rec$original_input, pair)
    expect_false(any(grepl("sample", rec$loc_key, fixed = TRUE)))
    audit <- audit_sitemap(urls)
    expect_identical(audit_urls(audit)$loc, "https://example.com/page")
    expect_identical(seen$urls, clean)
    for (out in list(audit_findings(audit), validate_sitemaps(urls))) {
      blocked <- out[out$code == "FETCH_SSRF_BLOCKED", ]
      expect_equal(nrow(blocked), 1L)
      expect_false(any(grepl("sample", blocked$message, fixed = TRUE)))
      expect_false(sitemap_subject_ref(clean) %in% blocked$subject_ref)
    }
    expect_identical(seen$urls, rep(clean, 2L))
  }
})

test_that("refused pages count as attempts with no HTTP hops", {
  seen <- record_fetches()
  urls <- c("https://:sample@example.com/p", "https://redacted@example.com/p")
  run <- page_inspection_run(urls, mode = "full")
  expect_length(seen$urls, 0L)
  expect_equal(run$coverage$failed, 2L)
  expect_equal(run$coverage$requests, 0L)
  for (entry in run$artifacts) {
    expect_identical(entry$artifact$outcome, "safety_refused")
    expect_false(grepl("sample", entry$artifact$requested_url, fixed = TRUE))
  }
  capped <- page_inspection_run(
    urls,
    budget = page_inspection_budget(max_pages = 1L)
  )
  expect_equal(capped$coverage$attempted, 1L)
  expect_equal(capped$coverage$skipped, 1L)
  expect_identical(capped$coverage$caps_hit, "max_pages")
  expect_length(seen$urls, 0L)
})

test_that("a username that decodes to empty still gets a page refusal", {
  seen <- record_fetches()
  url <- "https://%00:sample@example.com/p"
  run <- page_inspection_run(url)
  expect_length(seen$urls, 0L)
  expect_identical(run$artifacts[[1L]]$artifact$outcome, "safety_refused")
  expect_identical(page_transport_findings(run)$code, "PAGE_SSRF_BLOCKED")
})

test_that("a refused source also listed by an index is one fetch failure", {
  index <- "https://example.com/index.xml"
  child <- "https://:sample@example.com/map.txt"
  seen <- record_fetches(paste0(
    '<sitemapindex xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">',
    "<sitemap><loc>",
    child,
    "</loc></sitemap></sitemapindex>"
  ))
  for (urls in list(c(index, child), c(child, index))) {
    for (out in list(
      validate_sitemaps(urls),
      audit_findings(audit_sitemap(urls))
    )) {
      blocked <- out[out$code == "FETCH_SSRF_BLOCKED", ]
      expect_identical(
        blocked$subject_ref,
        create_source_records(child)$loc_key
      )
      expect_false(any(grepl("sample", blocked$message, fixed = TRUE)))
    }
  }
  expect_identical(seen$urls, rep(index, 4L))
})

test_that("page inspection isolates refusals in either advertising order", {
  source <- "https://example.com/map.txt"
  clean <- "https://example.com/p@th?to=a@b"
  refused <- "https://:sample@example.com/p@th?to=a@b"
  for (pair in list(c(clean, refused), c(refused, clean))) {
    seen <- record_fetches(c(pair, paste0(clean, "#fragment")))
    out <- validate_sitemap(source, inspect_pages = TRUE, page_mode = "full")
    expect_identical(seen$urls, c(source, clean))
    coverage <- attr(out, "page_coverage")
    expect_equal(coverage$deduplicated, 2L)
    expect_equal(coverage$attempted, 2L)
    expect_equal(coverage$failed, 1L)
    expect_equal(coverage$requests, 1L)
    blocked <- out[out$code == "PAGE_SSRF_BLOCKED", ]
    expect_identical(
      blocked$subject_ref,
      page_url_subject_ref(sitemap_subject_ref(source), refused)
    )
    expect_false(any(grepl("sample", blocked$message, fixed = TRUE)))
  }
})
