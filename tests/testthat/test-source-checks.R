check_xml <- function(loc, lastmod = NULL) {
  paste0(
    '<urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">',
    "<url><loc>",
    loc,
    "</loc>",
    if (!is.null(lastmod)) paste0("<lastmod>", lastmod, "</lastmod>"),
    "</url></urlset>"
  )
}

check_mock <- function(bodies) {
  function(req) {
    body <- bodies[[req$url]]
    if (is.null(body)) {
      return(httr2::response(status_code = 404L, url = req$url))
    }
    httr2::response(
      status_code = 200L,
      url = req$url,
      headers = list("Content-Type" = "application/xml"),
      body = charToRaw(body)
    )
  }
}

source_outcome <- function(x, code, source = NULL) {
  rows <- attr(x, "source_checks")
  if (!is.null(source)) {
    rows <- rows[rows$source == source, ]
  }
  rows[rows$code == paste0("PROTOCOL_", code), ]
}

overall_outcome <- function(audit, code) {
  states <- report_check_states(
    audit_urls(audit),
    audit_sources(audit),
    audit_findings(audit)
  )
  states$state[states$code == paste0("PROTOCOL_", code)]
}

test_that("a local origin is missing and an absent date is inapplicable", {
  path <- withr::local_tempfile(fileext = ".xml")
  writeLines(check_xml("https://example.com/a"), path)
  audit <- audit_sitemap(path)
  f <- audit_findings(audit)
  expect_identical(f, validate_sitemap(path))
  expect_named(f, names(empty_findings_contract()))
  expect_identical(attr(f, "layers_run"), "schema")
  scope <- source_outcome(f, "URL_OUT_OF_SCOPE")
  expect_identical(scope$source, path)
  expect_false(scope$complete)
  expect_identical(scope$state, "missing-context")
  expect_identical(overall_outcome(audit, "URL_OUT_OF_SCOPE"), "not-run")
  expect_identical(source_outcome(f, "LASTMOD_INVALID")$state, "not-applicable")
  html <- render_string(path, audit = audit)
  expect_match(html, "No sitemap origin")
  expect_match(html, "Not applicable")
  expect_match(html, "Missing context")
})

test_that("scope is observed for eligible pages under the fetched origin", {
  skip_if_not_installed("httr2")
  a <- "https://example.com/dir/a.xml"
  b <- "https://example.com/dir/b.xml"
  c <- "https://example.com/dir/c.xml"
  bodies <- list()
  bodies[[a]] <- check_xml("https://example.com/dir/page", "2024-02-29")
  bodies[[b]] <- check_xml("https://example.com/page", "2024-02-28")
  bodies[[c]] <- check_xml("relative")
  httr2::local_mocked_responses(check_mock(bodies))
  audit <- audit_sitemap(c(a, b, c))
  f <- audit_findings(audit)
  expect_identical(f, validate_sitemaps(c(a, b, c)))
  scope <- source_outcome(f, "URL_OUT_OF_SCOPE")
  expect_identical(scope$source, c(a, b, c))
  expect_identical(scope$state, c("passed", "fired", "not-applicable"))
  expect_identical(overall_outcome(audit, "URL_OUT_OF_SCOPE"), "fired")
  expect_identical(
    overall_outcome(audit_sitemap(a), "URL_OUT_OF_SCOPE"),
    "passed"
  )
  expect_identical(source_outcome(f, "LASTMOD_INVALID", a)$state, "passed")
  loose <- validate_sitemap(a, mode = "non-strict")
  expect_identical(
    source_outcome(loose, "LASTMOD_DATE_ONLY")$state,
    "not-applicable"
  )
  html <- render_string(a, audit = audit)
  expect_match(html, "Checked and passed")
  expect_match(html, "Reported an issue")
  f <- edit_manifest(f, "checks", NULL)
  states <- report_check_states(audit_urls(audit), audit_sources(audit), f)
  expect_identical(
    states$state[states$code == "PROTOCOL_LASTMOD_INVALID"],
    "not-run"
  )
})

test_that("an unread child blocks a blanket pass even in streamed audits", {
  skip_if_not_installed("httr2")
  root <- "https://example.com/index.xml"
  ok <- "https://example.com/good.xml"
  bad <- "https://example.com/broken.xml"
  bodies <- list()
  bodies[[root]] <- paste0(
    '<sitemapindex xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">',
    "<sitemap><loc>",
    ok,
    "</loc></sitemap>",
    "<sitemap><loc>",
    bad,
    "</loc></sitemap></sitemapindex>"
  )
  bodies[[ok]] <- check_xml("https://example.com/page", "2024-02-29")
  httr2::local_mocked_responses(check_mock(bodies))
  expect_warning(audit <- audit_sitemap(root), "HTTP 404")
  f <- audit_findings(audit)
  expect_warning(validated <- validate_sitemap(root), "HTTP 404")
  expect_warning(streamed <- audit_sitemap(root, collect = FALSE), "HTTP 404")
  expect_identical(f, validated)
  expect_identical(f, audit_findings(streamed))
  for (code in c("URL_OUT_OF_SCOPE", "LASTMOD_INVALID")) {
    expect_identical(source_outcome(f, code, ok)$state, "passed")
    failed <- source_outcome(f, code, bad)
    expect_false(failed$complete)
    expect_identical(failed$state, "blocked")
    expect_identical(failed$reason, "http-error")
    expect_identical(overall_outcome(audit, code), "not-run")
  }
  html <- render_string(root, audit = audit)
  expect_match(html, "Blocked")
  expect_match(html, "http-error")
  expect_match(html, bad, fixed = TRUE)
  mixed <- audit_sitemap(c(bad, ok))
  expect_identical(overall_outcome(mixed, "URL_OUT_OF_SCOPE"), "not-run")
  expect_identical(audit_findings(mixed), validate_sitemaps(c(bad, ok)))
})

test_that("date guidance joins on document and field and escapes the value", {
  path <- withr::local_tempfile(fileext = ".xml")
  for (value in c("2025-02-29", "&lt;script&gt;bad&lt;/script&gt;")) {
    writeLines(check_xml("https://example.com/page", value), path)
    audit <- audit_sitemap(path)
    f <- audit_findings(audit)
    expect_identical(f$code, c("SCHEMA_INVALID", "PROTOCOL_LASTMOD_INVALID"))
    expect_true(is.na(audit_urls(audit)$lastmod))
    expect_identical(source_outcome(f, "LASTMOD_INVALID")$state, "fired")
    html <- render_string(path, audit = audit)
    expect_match(html, "SCHEMA_INVALID and PROTOCOL_LASTMOD_INVALID")
    expect_match(html, "#entry:1", fixed = TRUE)
    expect_match(html, value, fixed = TRUE)
    expect_match(html, "YYYY-MM-DD")
    expect_no_match(html, "<script>bad</script>", fixed = TRUE)
    expect_no_match(html, "None of the 1 URLs")
    expect_identical(audit_findings(audit), validate_sitemap(path))
    f$subject_ref[1L] <- "other.xml#field:lastmod"
    expect_length(report_rec_invalid_dates(f), 0L)
    f$subject_ref[1L] <- paste0(path, "#field:priority")
    expect_length(report_rec_invalid_dates(f), 0L)
  }
})

test_that("two valid dates exercise the corpus check, not the retired one", {
  path <- withr::local_tempfile(fileext = ".xml")
  writeLines(
    c(
      '<urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">',
      "<url><loc>https://ex.org/a</loc><lastmod>2024-02-29</lastmod></url>",
      "<url><loc>https://ex.org/b</loc><lastmod>2024-03-01</lastmod></url>",
      "</urlset>"
    ),
    path
  )
  f <- validate_sitemap(path)
  expect_identical(source_outcome(f, "LASTMOD_ALL_IDENTICAL")$state, "passed")
  # LOOKS_GENERATED needed a fetch time no caller had (#71).
  html <- render_string(path)
  expect_no_match(html, "PROTOCOL_LASTMOD_LOOKS_GENERATED", fixed = TRUE)
  expect_no_match(html, "No fetch time", fixed = TRUE)
})

check_index <- function(urls, dates = "") {
  paste0(
    '<sitemapindex xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">',
    paste0(
      "<sitemap><loc>",
      urls,
      "</loc>",
      dates,
      "</sitemap>",
      collapse = ""
    ),
    "</sitemapindex>"
  )
}

test_that("a feed date alone gets no sitemap-specific correction", {
  path <- withr::local_tempfile(fileext = ".xml")
  writeLines(
    c(
      '<rss version="2.0"><channel><item>',
      "<link>https://example.com/a</link>",
      "<pubDate>Mon, 06 Sep 2010 16:45:00 +0000</pubDate>",
      "</item></channel></rss>"
    ),
    path
  )
  f <- validate_sitemap(path)
  expect_true("PROTOCOL_LASTMOD_INVALID" %in% f$code)
  expect_length(report_rec_invalid_dates(f), 0L)
  expect_no_match(render_string(path), "Correct the lastmod date")
})

test_that("unread archive members prevent an archive-wide date pass", {
  dir <- withr::local_tempdir()
  path <- file.path(dir, "bundle.tar.gz")
  writeLines(
    check_xml("https://example.com/a", "2024-02-29"),
    file.path(dir, "good.xml")
  )
  writeLines("<urlset><url>", file.path(dir, "bad.xml"))
  withr::with_dir(
    dir,
    utils::tar(
      path,
      files = c("good.xml", "bad.xml"),
      compression = "gzip",
      tar = "internal"
    )
  )
  audit <- audit_sitemap(path)
  f <- audit_findings(audit)
  expect_equal(nrow(audit_urls(audit)), 1L)
  bad <- paste0(path, "#archive-member:bad.xml")
  expect_identical(source_outcome(f, "LASTMOD_INVALID", bad)$state, "blocked")
  expect_identical(overall_outcome(audit, "LASTMOD_INVALID"), "not-run")
})

test_that("nested indexes and traversal gaps have distinct evidence", {
  skip_if_not_installed("httr2")
  root <- "https://example.com/root.xml"
  nested <- "https://example.com/nested.xml"
  leaf <- "https://example.com/leaf.xml"
  bodies <- list()
  bodies[[root]] <- check_index(nested, "<lastmod>2025-02-29</lastmod>")
  bodies[[nested]] <- check_index(leaf)
  bodies[[leaf]] <- check_xml("https://example.com/page")
  httr2::local_mocked_responses(check_mock(bodies))
  audit <- audit_sitemap(root)
  f <- audit_findings(audit)
  scope <- source_outcome(f, "URL_OUT_OF_SCOPE", nested)
  expect_identical(scope$state, "not-applicable")
  expect_identical(overall_outcome(audit, "URL_OUT_OF_SCOPE"), "passed")
  expect_false(source_outcome(f, "LASTMOD_INVALID", nested)$complete)
  html <- render_string(root, audit = audit)
  expect_match(html, "SCHEMA_INVALID and PROTOCOL_LASTMOD_INVALID")
  expect_match(html, "Add &lt;lastmod&gt; to your URLs", fixed = TRUE)
  limited <- audit_sitemap(
    root,
    index_limits = index_limits(max_total_sitemaps = 1L)
  )
  lf <- audit_findings(limited)
  expect_identical(source_outcome(lf, "LASTMOD_INVALID", root)$state, "fired")
  gap <- source_outcome(lf, "LASTMOD_INVALID", index_budget_subject_ref(root))
  expect_identical(gap$state, "blocked")
  expect_identical(gap$reason, "INDEX_TOTAL_SITEMAPS_EXCEEDED")
})

test_that("converging redirects never imply two dates in a single visit", {
  skip_if_not_installed("httr2")
  root <- "https://example.com/root.xml"
  children <- paste0("https://example.com/", 1:2, ".xml")
  final <- "https://example.com/final.xml"
  bodies <- list()
  bodies[[root]] <- check_index(children)
  bodies[[children[1L]]] <- check_xml("https://example.com/a", "2024-01-01")
  bodies[[children[2L]]] <- check_xml("https://example.com/b", "2024-01-02")
  httr2::local_mocked_responses(check_mock(bodies))
  fetch <- sitemapr_test_internal("fetch_child_source")
  local_mocked_bindings(fetch_child_source = function(...) {
    result <- fetch(...)
    result$final_url <- final
    result
  })
  kept <- audit_findings(audit_sitemap(root))
  streamed <- audit_findings(audit_sitemap(root, collect = FALSE))
  # Raw strict date-only ordinals follow the original producer grouping.
  # Only the new evidence groups visits consistently by final URL.
  expect_identical(attr(kept, "source_checks"), attr(streamed, "source_checks"))
  expect_identical(kept$code, streamed$code)
  expect_identical(kept$subject_ref, paste0(final, "#entry:", 1:2))
  expect_identical(streamed$subject_ref, rep(paste0(final, "#entry:1"), 2L))
  expect_identical(
    source_outcome(kept, "URL_OUT_OF_SCOPE", final)$state,
    "passed"
  )
  corpus <- source_outcome(kept, "LASTMOD_ALL_IDENTICAL", final)
  expect_identical(corpus$state, "blocked")
})
