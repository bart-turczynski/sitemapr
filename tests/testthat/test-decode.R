# The shared decoder (R/decode.R, #66).

dc_gz <- function(bytes) {
  path <- withr::local_tempfile()
  con <- gzfile(path, "wb")
  writeBin(bytes, con)
  close(con)
  readBin(path, "raw", file.size(path))
}

dc_urlset <- charToRaw(urlset_xml("https://ex.com/a", "https://ex.com/b"))
dc_index <- charToRaw(index_xml("https://ex.com/a.xml", ""))
dc_bodies <- list(
  urlset = dc_urlset,
  sitemapindex = dc_index,
  text = charToRaw("https://ex.com/a\n"),
  feed = charToRaw(paste0(
    '<rss version="2.0"><channel><item><link>https://ex.com/a</link></item>',
    "</channel></rss>"
  ))
)
dc_broken <- list(
  "not-well-formed" = head(dc_urlset, -12L),
  "undecodable-text" = c(as.raw(c(0xfe, 0xff)), charToRaw("https://ex.com/")),
  "unsupported-root" = charToRaw("<foo/>"),
  "unsupported-feed" = charToRaw('<feed xmlns="urn:x"/>'),
  "html-page" = charToRaw("<!doctype html><html><body>x</body></html>"),
  "other-format" = as.raw(0:31)
)

# How often `code` parses XML and inflates.
dc_work <- function(code) {
  read_xml <- read_sitemap_xml
  inflate <- gzip_decompress
  seen <- list2env(list(parsed = 0L, inflated = 0L))
  local_mocked_bindings(
    read_sitemap_xml = function(...) {
      seen$parsed <- seen$parsed + 1L
      read_xml(...)
    },
    gzip_decompress = function(...) {
      seen$inflated <- seen$inflated + 1L
      inflate(...)
    }
  )
  force(code)
  c(parsed = seen$parsed, inflated = seen$inflated)
}

test_that("every kind of sitemap decodes to its kind, compressed or not", {
  for (kind in names(dc_bodies)) {
    body <- dc_bodies[[kind]]
    plain <- decode_document(body, "https://ex.com/s")
    packed <- decode_document(dc_gz(body), "https://ex.com/s")
    expect_null(plain$failure, label = kind)
    expect_identical(plain$kind, kind)
    expect_identical(c(plain$gzip, packed$gzip), c(FALSE, TRUE))
    expect_identical(packed$outer, "gzip")
    expect_identical(packed$stored, as.numeric(length(dc_gz(body))))
    # The size is that of the document, however it was sent.
    expect_identical(packed$size, as.numeric(length(body)))
    for (field in c("format", "size", "bytes", "rows", "children")) {
      expect_identical(packed[[field]], plain[[field]], label = field)
    }
  }
})

test_that("every reason a file cannot be read comes back as data", {
  gz <- dc_gz(dc_urlset)
  broken <- c(list("malformed-gzip" = head(gz, -9L)), dc_broken)
  expect_setequal(names(broken), decode_failures)
  for (failure in names(broken)) {
    decoded <- decode_document(broken[[failure]], "https://ex.com/s")
    expect_identical(decoded$failure, failure)
    expect_error(parse_dispatch(decoded))
  }
  # A tree that was read is there for validation, whatever its root.
  expect_identical(decode_document(charToRaw("<foo/>"), NA)$root, "foo")
  expect_false(is.null(decode_document(dc_broken[[4L]], NA)$doc))
  # Index expansion has an outcome for each.
  expect_true(all(decode_failures %in% index_outcome_kinds$kind))
})

test_that("passing the decompression ceiling is an error at once", {
  withr::local_options(sitemapr.max_decompressed = 10)
  expect_error(
    decode_document(dc_gz(dc_urlset), NA),
    class = "sitemapr_body_ceiling"
  )
})

test_that("the first step parses nothing", {
  path <- withr::local_tempfile(fileext = ".txt.gz")
  writeBin(dc_gz(dc_bodies$text), path)
  expect_identical(
    dc_work(probe_url(path)),
    c(parsed = 0L, inflated = 1L)
  )
})

test_that("parser warnings are kept when the parse then fails", {
  # A byte-order mark the declaration contradicts, then a broken document.
  body <- c(
    as.raw(c(0xef, 0xbb, 0xbf)),
    charToRaw('<?xml version="1.0" encoding="ISO-8859-1"?><urlset><url>')
  )
  expect_warning(decoded <- decode_document(body, NA), "auto-detected")
  expect_identical(decoded$failure, "not-well-formed")
  expect_warning(replay_xml_warnings(decoded), "auto-detected")
})

test_that("an index child is inflated and parsed once, whatever it is", {
  root <- "https://ex.com/i.xml"
  child <- "https://ex.com/c"
  serve <- function(body) {
    httr2::local_mocked_responses(
      function(req) {
        body <- if (req$url == root) charToRaw(index_xml(child)) else body
        httr2::response(200L, url = req$url, body = body)
      },
      env = parent.frame()
    )
  }
  parsed <- c(
    urlset = 1L,
    text = 0L,
    feed = 1L,
    "not-well-formed" = 1L,
    "undecodable-text" = 0L,
    "unsupported-root" = 1L,
    "unsupported-feed" = 1L,
    "html-page" = 0L,
    # For the reason in its finding.
    "other-format" = 1L
  )
  bodies <- c(dc_bodies, dc_broken)[names(parsed)]
  for (name in names(parsed)) {
    serve(dc_gz(bodies[[name]]))
    # One parse more, for the root.
    expect_identical(
      dc_work(suppressWarnings(read_sitemap(root))),
      c(parsed = parsed[[name]] + 1L, inflated = 1L),
      label = name
    )
  }
  # A nested index with an empty loc is parsed once more, for the copy its
  # schema finding is compared with.
  serve(dc_gz(dc_index))
  work <- dc_work(suppressWarnings(
    read_sitemap(root, index_limits = index_limits(max_depth = 1L))
  ))
  expect_identical(work, c(parsed = 3L, inflated = 1L))
})

test_that("an index child's tree and bytes are released before the next step", {
  root <- "https://ex.com/i.xml"
  httr2::local_mocked_responses(function(req) {
    body <- switch(
      basename(req$url),
      i.xml = charToRaw(index_xml("https://ex.com/n.xml")),
      n.xml = charToRaw(index_xml("https://ex.com/a.xml")),
      dc_urlset
    )
    httr2::response(200L, url = req$url, body = body)
  })
  seen <- new.env()
  leaf <- add_leaf_index_child
  nested <- add_nested_index_child
  local_mocked_bindings(
    add_leaf_index_child = function(child, crec, decoded, gzip, acc) {
      seen$leaf <- names(decoded)
      leaf(child, crec, decoded, gzip, acc)
    },
    add_nested_index_child = function(child, crec, decoded, gzip, acc) {
      seen$nested <- names(decoded)
      nested(child, crec, decoded, gzip, acc)
    }
  )
  suppressWarnings(read_sitemap(root))
  expect_named(seen, c("nested", "leaf"), ignore.order = TRUE)
  for (fields in as.list(seen)) {
    expect_true("rows" %in% fields)
    expect_false(any(c("doc", "bytes") %in% fields))
  }
})

test_that("an audit lists the URLs of a file compressed twice", {
  path <- withr::local_tempfile(fileext = ".xml.gz")
  writeBin(dc_gz(dc_gz(dc_bodies$urlset)), path)
  expect_error(read_sitemap(path), class = "sitemapr_unsupported_format")
  audit <- audit_sitemap(path)
  expect_identical(
    audit$urls,
    parse_dispatch(decode_document(dc_bodies$urlset, path))$rows,
    ignore_attr = TRUE
  )
  expect_true("UNSUPPORTED_FORMAT" %in% audit$findings$code)
  expect_identical(nrow(audit$problems), 0L)
})
