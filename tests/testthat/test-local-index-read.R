test_that("a local index reports skipped children once without reading them", {
  path <- withr::local_tempfile(fileext = ".xml")
  child <- withr::local_tempfile(pattern = "a&b", fileext = ".xml")
  writeLines(urlset_xml("https://example.org/page"), child)
  writeLines(
    index_xml(schema_xml_escape(child), "https://example.org/child.xml"),
    path
  )
  read_xml <- sitemapr_test_internal("read_sitemap_xml")
  calls <- new.env(parent = emptyenv())
  calls$reads <- 0L
  local_mocked_bindings(
    fetch_source = function(...) stop("unexpected fetch"),
    read_sitemap_xml = function(...) {
      calls$reads <- calls$reads + 1L
      read_xml(...)
    }
  )

  expect_silent(rows <- read_sitemap(path))
  expect_identical(calls$reads, 1L)
  expect_equal(nrow(rows), 0L)
  expect_identical(sources(rows)$final_url, path)
  p <- problems(rows)
  expect_named(p, c("severity", "category", "subject_ref", "message"))
  expect_identical(p$severity, "warning")
  expect_identical(p$category, "index-expansion")
  expect_identical(p$subject_ref, path)
  expect_match(p$message, "child sitemaps were not read", fixed = TRUE)
})

test_that("an empty local index has no skipped children", {
  path <- withr::local_tempfile(fileext = ".xml")
  writeLines(
    '<sitemapindex xmlns="http://www.sitemaps.org/schemas/sitemap/0.9"/>',
    path
  )
  rows <- read_sitemap(path)
  expect_equal(nrow(rows), 0L)
  expect_equal(nrow(problems(rows)), 0L)
})

test_that("only the remote index expands in a mixed read", {
  path <- withr::local_tempfile(fileext = ".xml.gz")
  con <- gzfile(path, "wb")
  writeLines(index_xml("https://example.org/skip.xml"), con)
  close(con)
  root <- "https://example.org/index.xml"
  child <- "https://example.org/child.xml"
  page <- "https://example.org/page"
  server <- local_index_server(setNames(
    list(index_xml(child), urlset_xml(page)),
    c(root, child)
  ))

  rows <- read_sitemaps(c(path, root))
  expect_identical(server$urls, c(root, child))
  expect_identical(rows$loc, page)
  expect_identical(rows$source_sitemap, child)
  expect_identical(sources(rows)$final_url, c(path, root, child))
  expect_identical(problems(rows)$subject_ref, path)
  expect_identical(problems(rows)$category, "index-expansion")
})
