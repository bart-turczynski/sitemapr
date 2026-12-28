# Unit tests for the read_sitemap() entry point (R/read-sitemap.R). Offline:
# local sources use tempfiles; URL sources use httr2::local_mocked_responses,
# so the real network is never hit (CRAN-safe).

# httr2 serves the mocked responses (Suggests).
skip_if_not_installed("httr2")

urlset_xml <- function(...) {
  urls <- paste0("<url><loc>", c(...), "</loc></url>", collapse = "")
  paste0(
    '<urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">',
    urls,
    "</urlset>"
  )
}

write_tempfile <- function(bytes, ext) {
  path <- withr::local_tempfile(fileext = ext, .local_envir = parent.frame())
  if (is.character(bytes)) {
    bytes <- charToRaw(bytes)
  }
  writeBin(bytes, path)
  path
}

gz_of <- function(text) {
  gz_of_raw(charToRaw(text))
}

gz_of_raw <- function(bytes) {
  tf <- withr::local_tempfile(fileext = ".gz")
  con <- gzfile(tf, "wb")
  writeBin(bytes, con)
  close(con)
  readBin(tf, what = "raw", n = file.info(tf)$size)
}

# Build a mock that dispatches on the request URL via a named map of bodies.
mock_by_url <- function(map, status = 200L, content_type = "application/xml") {
  function(req) {
    body <- map[[req$url]]
    if (is.null(body)) {
      return(httr2::response(status_code = 404L, url = req$url))
    }
    if (is.character(body)) {
      body <- charToRaw(body)
    }
    httr2::response(
      status_code = status,
      url = req$url,
      headers = list("Content-Type" = content_type),
      body = body
    )
  }
}

# ---- local sources -----------------------------------------------------------

test_that("a local XML urlset file yields rows and a sources attribute", {
  path <- write_tempfile(urlset_xml("https://a/1", "https://a/2"), ".xml")
  res <- read_sitemap(path)
  expect_s3_class(res, "tbl_df")
  expect_identical(res$loc, c("https://a/1", "https://a/2"))
  expect_identical(res$source_sitemap, rep(path, 2L))
  expect_false(is.null(attr(res, "sources")))
  expect_identical(attr(res, "sources")$format, "xml-urlset")
  expect_identical(nrow(attr(res, "problems")), 0L)
})

test_that("a local text sitemap file yields rows", {
  path <- write_tempfile("https://a/\nhttps://b/\n", ".txt")
  expect_identical(read_sitemap(path)$loc, c("https://a/", "https://b/"))
})

test_that("a text read reports each undecodable line and keeps its neighbors", {
  bytes <- c(
    as.raw(c(0xef, 0xbb, 0xbf)),
    charToRaw(" https://a/\u00e9 \r\n\rhttps://a/"),
    as.raw(c(0xff, 0xff)),
    charToRaw("\nhttps://a/b\rhttps://a/"),
    as.raw(0xc3)
  )
  path <- write_tempfile(bytes, ".txt")
  expect_no_warning(rows <- read_sitemap(path))
  expect_identical(rows$loc, c("https://a/\u00e9", "https://a/b"))
  expect_identical(rows$source_sitemap, rep(path, 2L))
  problems <- attr(rows, "problems")
  expect_identical(problems$subject_ref, paste0(path, "#line:", c(3, 5)))
  expect_identical(problems$category, rep("classification", 2L))
  expect_identical(problems$severity, rep("warning", 2L))
  expect_match(problems$message, "UTF-8")
  expect_identical(audit_problems(audit_sitemap(path)), problems)
  expect_identical(probe_text_url_count(bytes), 2L)
})

test_that("reading and validation both report a code point above U+10FFFF", {
  path <- write_tempfile(
    c(charToRaw("https://a/\nhttps://b/"), as.raw(c(0xf4, 0x90, 0x80, 0x80))),
    ".txt"
  )
  rows <- read_sitemap(path)
  expect_identical(rows$loc, "https://a/")
  expect_identical(
    attr(rows, "problems")$subject_ref,
    paste0(path, "#line:2")
  )
  expect_identical(validate_sitemap(path)$code, "ENCODING_NOT_UTF8")
  findings <- audit_findings(audit_sitemap(path))
  expect_identical(findings$code, "ENCODING_NOT_UTF8")
})

test_that("optional checks see the trimmed URL beside a rejected line", {
  skip_if_no_robots_check()
  url <- "https://disallow.example/private/x"
  path <- write_tempfile(
    c(charToRaw(paste0(" ", url, " \nhttps://a/")), as.raw(0xff)),
    ".txt"
  )
  robots <- with_robots(validate_sitemap(path, check_robots = TRUE))
  expect_true("ROBOTS_DISALLOWED" %in% robots$code)

  httr2::local_mocked_responses(mock_by_url(setNames(list(""), url), 404L))
  pages <- validate_sitemap(path, inspect_pages = TRUE)
  expect_identical(attr(pages, "page_coverage")$eligible, 1L)
  expect_true("PAGE_STATUS_ERROR" %in% pages$code)
})

test_that("an all-invalid source contributes problems but no rows to a batch", {
  bad <- write_tempfile(c(charToRaw("https://a/"), as.raw(0xff)), ".txt")
  good <- write_tempfile("https://b/", ".txt")
  rows <- read_sitemaps(c(bad, good))
  expect_identical(rows$loc, "https://b/")
  expect_identical(attr(rows, "problems")$subject_ref, paste0(bad, "#line:1"))
})

test_that("a gzipped text URL keeps line numbers after an invalid line", {
  url <- "https://example.org/map.txt.gz"
  bytes <- c(charToRaw("https://a/"), as.raw(0xff), charToRaw("\nrelative"))
  httr2::local_mocked_responses(
    mock_by_url(
      setNames(list(gz_of_raw(bytes)), url),
      content_type = "application/gzip"
    )
  )
  rows <- read_sitemap(url)
  expect_identical(rows$loc, "relative")
  expect_identical(attr(rows, "problems")$subject_ref, paste0(url, "#line:1"))
  findings <- validate_sitemap(url)
  expect_identical(
    findings$subject_ref[findings$code == "PROTOCOL_URL_NOT_ABSOLUTE"],
    paste0(url, "#line:2")
  )
})

test_that("a local RSS/Atom feed yields one row per item, with format", {
  res <- read_sitemap(test_path("fixtures", "feed-rss2.xml"))
  expect_identical(
    res$loc,
    c(
      "https://example.com/posts/1",
      "https://example.com/posts/2",
      "https://example.com/posts/3"
    )
  )
  expect_identical(attr(res, "sources")$format, "feed")
})

test_that("a local gzipped XML sitemap is decompressed transparently", {
  path <- write_tempfile(gz_of(urlset_xml("https://g/1")), ".xml.gz")
  res <- read_sitemap(path)
  expect_identical(res$loc, "https://g/1")
})

test_that("a submitted-list read combines deduplicated local sources", {
  p1 <- write_tempfile(urlset_xml("https://a/1"), ".xml")
  p2 <- write_tempfile(urlset_xml("https://b/1"), ".xml")

  res <- read_sitemaps(c(p1, p2, p1))

  expect_identical(res$loc, c("https://a/1", "https://b/1"))
  expect_identical(res$source_sitemap, c(p1, p2))
  expect_identical(nrow(attr(res, "sources")), 2L)
  expect_identical(nrow(attr(res, "problems")), 0L)
})

test_that("a submitted-list read records partial failures as problems", {
  good <- write_tempfile(urlset_xml("https://ok/1"), ".xml")
  bad <- write_tempfile("<html><body>not a sitemap</body></html>", ".html")

  res <- read_sitemaps(c(good, bad))

  expect_identical(res$loc, "https://ok/1")
  problems <- attr(res, "problems")
  expect_identical(nrow(problems), 1L)
  expect_identical(problems$category, "classification")
  expect_identical(problems$subject_ref, bad)
})

test_that("a missing single local file aborts with sitemapr_local_read_error", {
  # SITE-mrwvuchg: the same classed condition validate_sitemap() raises, not
  # base R's bare "cannot open the connection" plus a leaked file() warning.
  # The drive-letter path reaches the read layer on every platform
  # (SITE-oexcvvbn).
  for (missing in c(
    "/sitemapr-no-such-dir/missing-sitemap.xml",
    "C:/sitemapr-no-such-dir/missing-sitemap.xml"
  )) {
    expect_no_warning(
      cnd <- expect_error(
        read_sitemap(missing),
        class = "sitemapr_local_read_error"
      )
    )
    expect_identical(cnd$path, missing)
    expect_identical(
      conditionMessage(cnd),
      sprintf(
        "Local sitemap file %s does not exist or is not readable.",
        missing
      )
    )
  }
})

test_that("a local directory aborts with sitemapr_local_read_error", {
  # A directory passes file.access(mode = 4) and would then fail in readBin().
  dir <- withr::local_tempdir()
  expect_no_warning(
    cnd <- expect_error(
      read_sitemap(dir),
      class = "sitemapr_local_read_error"
    )
  )
  expect_identical(cnd$path, dir)
  expect_identical(
    conditionMessage(cnd),
    sprintf("Local sitemap file %s is a directory, not a file.", dir)
  )
})

test_that("the columns are exactly the parse contract, with no findings code", {
  path <- write_tempfile(urlset_xml("https://a/1"), ".xml")
  res <- read_sitemap(path)
  expect_named(
    res,
    c(
      "loc",
      "lastmod",
      "changefreq",
      "priority",
      "images",
      "video",
      "news",
      "alternates",
      "source_sitemap"
    )
  )
  expect_false("code" %in% names(res)) # never a findings tibble
})

test_that("combining no source metadata preserves the source schema", {
  out <- combine_source_metadata(list(NULL))

  expect_s3_class(out, "data.frame")
  expect_identical(nrow(out), 0L)
  expect_named(out, names(source_metadata()))
})

test_that("read_sitemap_batch handles an empty source table", {
  empty_sources <- create_source_records(
    "https://example.com/sitemap.xml"
  )[0L, ]

  run <- source_run(
    default_user_agent(),
    fetch_limits(),
    index_limits(),
    request_policy(),
    rows = TRUE
  )
  out <- read_sitemap_batch(empty_sources, run)

  expect_identical(nrow(out$rows), 0L)
  expect_named(out$rows, names(empty_sitemap_rows()))
  expect_identical(nrow(out$sources), 0L)
  expect_identical(nrow(out$problems), 0L)
})

test_that("source failure problems classify decompression and fetch errors", {
  source <- create_source_records("https://example.com/sitemap.xml")
  gzip_error <- rlang::error_cnd(
    "sitemapr_decompression_error",
    message = "bad gzip"
  )
  fetch_error <- rlang::error_cnd(
    "sitemapr_timeout",
    message = "timed out"
  )

  decompression <- read_source_failure_problem(source, gzip_error)
  fetch <- read_source_failure_problem(source, fetch_error)

  expect_identical(decompression$category, "decompression")
  expect_identical(fetch$category, "fetch")
})

test_that("source failure problems classify parse-side failures", {
  source <- create_source_records("https://example.com/sitemap.xml")
  category_of <- function(class) {
    cnd <- rlang::error_cnd(class, message = "parse failed")
    read_source_failure_problem(source, cnd)$category
  }

  expect_identical(category_of("sitemapr_xml_parse_error"), "classification")
  expect_identical(category_of("sitemapr_unsupported_root"), "classification")
  expect_identical(category_of("sitemapr_text_parse_error"), "classification")
  expect_identical(category_of("sitemapr_empty_archive"), "decompression")
  expect_identical(category_of("sitemapr_local_read_error"), "fetch")
  expect_identical(category_of("sitemapr_timeout"), "fetch")
})

test_that("a not-well-formed source in a batch is a classification problem", {
  good <- write_tempfile(urlset_xml("https://ok/1"), ".xml")
  bad <- write_tempfile("<urlset><oops", ".xml")

  res <- read_sitemaps(c(bad, good))

  expect_identical(res$loc, "https://ok/1")
  problems <- attr(res, "problems")
  expect_identical(nrow(problems), 1L)
  expect_identical(problems$category, "classification")
  expect_identical(problems$subject_ref, bad)
})

test_that("a missing source in a batch stays a fetch problem", {
  good <- write_tempfile(urlset_xml("https://ok/1"), ".xml")
  missing <- withr::local_tempfile(fileext = ".xml")

  res <- read_sitemaps(c(missing, good))

  expect_identical(res$loc, "https://ok/1")
  problems <- attr(res, "problems")
  expect_identical(nrow(problems), 1L)
  expect_identical(problems$category, "fetch")
})

# ---- URL sources -------------------------------------------------------------

test_that("a fetched urlset is parsed with provenance from the final URL", {
  url <- "https://example.com/sitemap.xml"
  httr2::local_mocked_responses(
    mock_by_url(setNames(list(urlset_xml("https://a/1", "https://a/2")), url))
  )
  res <- read_sitemap(url)
  expect_identical(res$loc, c("https://a/1", "https://a/2"))
  expect_identical(unique(res$source_sitemap), url)
  expect_identical(attr(res, "sources")$final_url, url)
})

test_that("an entry-point 500 raises a classed error naming URL and status", {
  url <- "https://example.com/sitemap.xml"
  httr2::local_mocked_responses(function(req) {
    httr2::response(status_code = 500L, url = req$url)
  })
  err <- tryCatch(
    suppressWarnings(read_sitemap(url)),
    error = function(e) e
  )
  expect_s3_class(err, "sitemapr_http_error")
  expect_identical(err$status, 500L)
  expect_identical(err$url, url)
})

test_that("unsupported content raises sitemapr_unsupported_format", {
  url <- "https://example.com/page.html"
  httr2::local_mocked_responses(
    mock_by_url(
      setNames(list("<html><body>hi</body></html>"), url),
      content_type = "text/html"
    )
  )
  expect_error(
    read_sitemap(url),
    class = "sitemapr_unsupported_format"
  )
})

test_that("a gzip-wrapped tar fetched over the network is rejected", {
  # tar.gz is local-only (PRD §1): a fetched archive whose inner stream is tar
  # must abort as unsupported, never be parsed over the network.
  block <- raw(512L)
  block[258:262] <- charToRaw("ustar") # ustar magic at offset 257 (0-based)
  url <- "https://example.com/sitemap.tar.gz"
  httr2::local_mocked_responses(
    mock_by_url(
      setNames(list(gz_of_raw(block)), url),
      content_type = "application/octet-stream"
    )
  )
  expect_error(
    read_sitemap(url),
    class = "sitemapr_unsupported_format"
  )
})

test_that("a tar.gz that an index lists gets the same reason", {
  block <- raw(512L)
  block[258:262] <- charToRaw("ustar") # as above
  tar <- net_answer(type = "application/gzip")
  tar$body <- gz_of_raw(block)
  scripted_net(list(
    "https://a.test/ix.xml" = net_answer(
      index_xml("https://a.test/s.tar.gz"),
      "application/xml"
    ),
    "https://a.test/s.tar.gz" = tar
  ))
  findings <- suppressWarnings(validate_sitemap("https://a.test/ix.xml"))
  expect_match(
    findings$message[findings$code == "UNSUPPORTED_FORMAT"],
    "tar.gz archives are supported only as local files",
    fixed = TRUE
  )
})

# ---- index expansion ---------------------------------------------------------
# Recursive bounded expansion lives in R/index-expansion.R (and is unit-tested
# in test-index-expansion.R); these cases cover read_sitemap()'s integration of
# it for the common single-level index.

test_that("a sitemap index expands one level, attributing rows to children", {
  index_url <- "https://example.com/sitemap_index.xml"
  c1 <- "https://example.com/s1.xml"
  c2 <- "https://example.com/s2.xml"
  index_xml <- paste0(
    '<sitemapindex xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">',
    "<sitemap><loc>",
    c1,
    "</loc></sitemap>",
    "<sitemap><loc>",
    c2,
    "</loc></sitemap>",
    "</sitemapindex>"
  )
  httr2::local_mocked_responses(mock_by_url(setNames(
    list(index_xml, urlset_xml("https://a/1"), urlset_xml("https://b/1")),
    c(index_url, c1, c2)
  )))

  res <- read_sitemap(index_url)
  expect_setequal(res$loc, c("https://a/1", "https://b/1"))
  expect_identical(
    res$source_sitemap[res$loc == "https://a/1"],
    c1
  )
  expect_identical(
    res$source_sitemap[res$loc == "https://b/1"],
    c2
  )
  # sources attribute records the index plus both children.
  expect_identical(nrow(attr(res, "sources")), 3L)
})

test_that("an unfetchable index child becomes a warning problem", {
  index_url <- "https://example.com/sitemap_index.xml"
  c1 <- "https://example.com/s1.xml"
  c2 <- "https://example.com/missing.xml"
  index_xml <- paste0(
    '<sitemapindex xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">',
    "<sitemap><loc>",
    c1,
    "</loc></sitemap>",
    "<sitemap><loc>",
    c2,
    "</loc></sitemap>",
    "</sitemapindex>"
  )
  # c2 is absent from the map -> mock returns 404.
  httr2::local_mocked_responses(mock_by_url(setNames(
    list(index_xml, urlset_xml("https://a/1")),
    c(index_url, c1)
  )))

  res <- suppressWarnings(read_sitemap(index_url))
  expect_identical(res$loc, "https://a/1") # partial result
  problems <- attr(res, "problems")
  expect_identical(nrow(problems), 1L)
  expect_identical(problems$severity, "warning")
  expect_match(problems$subject_ref, "missing.xml", fixed = TRUE)
})

# ---- input validation --------------------------------------------------------

test_that("an invalid input raises sitemapr_bad_input", {
  expect_error(read_sitemap(character(0)), class = "sitemapr_bad_input")
  expect_error(read_sitemap(NA_character_), class = "sitemapr_bad_input")
  expect_error(read_sitemap(""), class = "sitemapr_bad_input")
  expect_error(read_sitemap(42), class = "sitemapr_bad_input")
})

# ---- fetch body exposure -----------------------------------------------------

test_that("fetch_source attaches the raw body as an attribute", {
  url <- "https://example.com/sitemap.xml"
  body <- urlset_xml("https://a/1")
  httr2::local_mocked_responses(mock_by_url(setNames(list(body), url)))
  rec <- fetch_source(url)
  expect_identical(attr(rec, "body"), charToRaw(body))
})

# ---- request policy propagation ----------------------------------------------

test_that("read_sitemap threads the policy to the root and index children", {
  index_url <- "https://example.com/sitemap_index.xml"
  child <- "https://example.com/child.xml"
  index_xml <- paste0(
    '<sitemapindex xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">',
    "<sitemap><loc>",
    child,
    "</loc></sitemap></sitemapindex>"
  )
  httr2::local_mocked_responses(mock_by_url(setNames(
    list(index_xml, urlset_xml("https://a/1")),
    c(index_url, child)
  )))

  sink <- local_policy_spy()
  read_sitemap(index_url, policy = spy_policy())

  # The policy reached both the root index fetch and the recursive child fetch.
  expect_true(index_url %in% sink$urls)
  expect_true(child %in% sink$urls)
})

test_that("read_sitemap default call matches an explicit no-op policy", {
  url <- "https://example.com/sitemap.xml"
  httr2::local_mocked_responses(
    mock_by_url(setNames(list(urlset_xml("https://a/1", "https://a/2")), url))
  )
  default <- read_sitemap(url)
  explicit <- read_sitemap(url, policy = request_policy())
  expect_identical(default$loc, explicit$loc)
})

test_that("a read lets go of the index before it fetches the children", {
  read_xml <- read_sitemap_xml
  seen <- new.env()
  seen$freed <- 0L
  local_mocked_bindings(read_sitemap_xml = function(...) {
    doc <- read_xml(...)
    reg.finalizer(doc$doc, function(e) seen$freed <- seen$freed + 1L)
    doc
  })
  op_serve(list(
    "index.xml" = op_index("a.xml"),
    "a.xml" = function() {
      gc()
      seen$at_child <- seen$freed
      list(body = op_urlset("a1"))
    }
  ))
  expect_identical(read_sitemap(op_url("index.xml"))$loc, op_url("a1"))
  expect_identical(seen$at_child, 1L)
})
