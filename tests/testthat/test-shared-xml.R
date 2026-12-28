test_that("each urlset call reads and extracts once, including gzip", {
  read_xml <- sitemapr_test_internal("read_sitemap_xml")
  extract <- sitemapr_test_internal("parse_urlset")
  calls <- new.env(parent = emptyenv())
  local_mocked_bindings(
    read_sitemap_xml = function(...) {
      calls$read <- calls$read + 1L
      read_xml(...)
    },
    parse_urlset = function(...) {
      calls$extract <- calls$extract + 1L
      extract(...)
    }
  )
  files <- c(
    test_path("fixtures", "corpus", "xml", "valid-core.xml"),
    test_path("fixtures", "corpus", "compressed", "valid.xml.gz")
  )
  for (path in files) {
    for (run in list(read_sitemap, validate_sitemap, audit_sitemap)) {
      calls$read <- 0L
      calls$extract <- 0L
      result <- run(path)
      expect_identical(c(calls$read, calls$extract), c(1L, 1L))
      if (inherits(result, "sitemap_audit")) {
        expect_equal(nrow(audit_urls(result)), 4L)
        result <- audit_findings(result)
      }
      if ("code" %in% names(result)) {
        expect_identical(attr(result, "layers_run"), "schema")
        expect_equal(nrow(result), 0L)
      } else {
        expect_equal(nrow(result), 4L)
      }
    }
  }
})

test_that("schema mutation cannot change raw evidence or typed rows", {
  path <- withr::local_tempfile(fileext = ".xml")
  writeLines(
    paste0(
      '<urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">',
      "<url><loc>https://example.org/a</loc><lastmod>bogus</lastmod>",
      "<priority>2.00</priority></url></urlset>"
    ),
    path
  )
  read <- read_sitemap(path)
  expect_s3_class(read$lastmod, "POSIXct")
  expect_true(is.na(read$lastmod))
  expect_identical(read$priority, 2)
  before <- validate_sitemap(path)
  expected <- audit_sitemap(path)
  expect_identical(audit_findings(expected), before)
  expect_identical(audit_urls(expected)$source_sitemap, read$source_sitemap)
  expect_identical(audit_urls(expected)$lastmod, read$lastmod)
  expect_identical(audit_urls(expected)$priority, read$priority)
  expect_identical(
    before$code,
    c(
      "SCHEMA_INVALID",
      "SCHEMA_INVALID",
      "PROTOCOL_LASTMOD_INVALID",
      "PROTOCOL_PRIORITY_OUT_OF_RANGE"
    )
  )
  expect_identical(before$evidence[[3L]]$excerpt, "bogus")
  expect_identical(before$evidence[[4L]]$excerpt, "2.00")

  schema <- sitemapr_test_internal("validate_schema")
  local_mocked_bindings(
    validate_schema = function(doc, ...) {
      findings <- schema(doc, ...)
      xml2::xml_remove(xml2::xml_children(xml2::xml_root(doc)))
      expect_length(xml2::xml_children(xml2::xml_root(doc)), 0L)
      findings
    }
  )
  expect_identical(validate_sitemap(path), before)
  expect_identical(audit_sitemap(path), expected)
})

test_that("parser warnings come once, before those of schema validation", {
  path <- test_path("fixtures", "corpus", "xml", "valid-core.xml")
  read_xml <- sitemapr_test_internal("read_sitemap_xml")
  schema <- sitemapr_test_internal("validate_schema")
  local_mocked_bindings(
    read_sitemap_xml = function(...) {
      warning("first")
      warning("second")
      read_xml(...)
    },
    validate_schema = function(...) {
      warning("schema")
      schema(...)
    }
  )
  pair <- c("first", "second")
  expect_identical(capture_warnings(read_sitemap(path)), pair)
  expect_identical(
    capture_warnings(validate_sitemap(path)),
    c(pair, "schema")
  )
  expect_identical(capture_warnings(audit_sitemap(path)), c(pair, "schema"))
})

test_that("malformed XML remains a read error and an audit problem", {
  path <- test_path("fixtures", "corpus", "xml", "malformed.xml")
  expect_error(read_sitemap(path), class = "sitemapr_xml_parse_error")
  findings <- validate_sitemap(path)
  audit <- audit_sitemap(path)
  expect_identical(findings$code, "UNSUPPORTED_FORMAT")
  expect_null(attr(findings, "layers_run"))
  expect_identical(audit_findings(audit), findings)
  expect_identical(audit$problems$category, "classification")
  expect_equal(nrow(audit_urls(audit)), 0L)
})

test_that("indexes read offline keep document checks without expansion", {
  path <- test_path("fixtures", "corpus", "xml", "valid-index.xml")
  local_mocked_bindings(expand_index = function(...) stop("unexpected fetch"))
  rows <- read_sitemap(path, offline = TRUE)
  expect_equal(nrow(rows), 0L)
  findings <- validate_sitemap(path, offline = TRUE)
  audit <- audit_sitemap(path, offline = TRUE)
  expect_identical(attr(findings, "layers_run"), "schema")
  expect_identical(findings$code, "INDEX_CHILDREN_NOT_READ")
  expect_identical(audit_findings(audit), findings)
  expect_equal(nrow(audit_urls(audit)), 0L)
  expect_equal(nrow(audit$tree), 0L)
  # Its children were not read, and the audit says so as the read does.
  expect_identical(audit$problems$category, "index-expansion")
  expect_identical(audit$problems, sitemap_problems(rows))
})
