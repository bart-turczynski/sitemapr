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
      seen$bodies <- lapply(acc$sources, attr, "body")
      leaf(child, crec, decoded, gzip, acc)
    },
    add_nested_index_child = function(child, crec, decoded, gzip, acc) {
      seen$nested <- names(decoded)
      nested(child, crec, decoded, gzip, acc)
    }
  )
  suppressWarnings(read_sitemap(root))
  # Nor does the list of fetched sources keep a body.
  expect_identical(seen$bodies, list(NULL, NULL))
  for (fields in list(seen$nested, seen$leaf)) {
    expect_true("rows" %in% fields)
    expect_false(any(c("doc", "bytes") %in% fields))
  }
})

test_that("validation takes only the lines of a text sitemap", {
  bad <- c(charToRaw("https://ex.com/a\n"), as.raw(0xff))
  decoded <- decode_opened(open_document(bad), "https://ex.com/s")
  expect_identical(nrow(decoded$rows), 1L)
  expect_identical(nrow(decoded$problems), 1L)
  lines <- decode_opened(
    open_document(bad),
    "https://ex.com/s",
    lines_only = TRUE
  )
  expect_identical(lines$lines, decoded$lines)
  expect_null(lines$rows)
  expect_null(lines$problems)
})

test_that("an audit names a fetched tar.gz by its content", {
  tar <- charToRaw(strrep("x", 512))
  tar[258:262] <- charToRaw("ustar")
  body <- dc_gz(c(tar, raw(1024)))
  httr2::local_mocked_responses(function(req) {
    httr2::response(200L, url = req$url, body = body)
  })
  audit <- audit_sitemap("https://ex.com/s.tar.gz")
  expect_match(audit$problems$message, "sniffed format: tar", fixed = TRUE)
})

test_that("an audit lists the URLs of a file compressed twice", {
  path <- withr::local_tempfile(fileext = ".xml.gz")
  writeBin(dc_gz(dc_gz(dc_bodies$urlset)), path)
  expect_error(read_sitemap(path), class = "sitemapr_unsupported_format")
  audit <- audit_sitemap(path)
  expect_identical(
    audit$urls,
    project_typed_rows(
      parse_dispatch(decode_document(dc_bodies$urlset, path))$rows
    )
  )
  expect_true("UNSUPPORTED_FORMAT" %in% audit$findings$code)
  expect_identical(nrow(audit$problems), 0L)
})

# The stages from `namespace` on: what a sitemap says, which a source that was
# not read cannot answer.
dc_later <- check_source_stages[
  match("namespace", check_source_stages):length(check_source_stages)
]

# A source that stopped early misses each of them, and none counts as checked.
expect_stopped <- function(findings, source, label) {
  rows <- findings_evidence(findings)
  rows <- rows[rows$source %in% source, ]
  missed <- rows$stage[rows$state == "missed"]
  # What a call does not ask for has a state of its own.
  asked <- setdiff(dc_later, rows$stage[rows$state == "not-requested"])
  expect_identical(setdiff(asked, missed), character(), label = label)
  checked <- rows$stage[rows$state == "checked"]
  expect_identical(intersect(asked, checked), character(), label = label)
}

test_that("a file that cannot be read is never shown as checked", {
  broken <- c(dc_broken, list("malformed-gzip" = head(dc_gz(dc_urlset), -9L)))
  expect_setequal(names(broken), decode_failures)
  root <- "https://ex.com/i.xml"
  url <- "https://ex.com/s"
  index <- charToRaw(index_xml(url, "https://ex.com/ok.xml"))
  for (kind in names(broken)) {
    body <- broken[[kind]]
    bodies <- list(body, if (kind != "malformed-gzip") dc_gz(body))
    for (bytes in Filter(Negate(is.null), bodies)) {
      path <- withr::local_tempfile()
      writeBin(bytes, path)
      httr2::local_mocked_responses(function(req) {
        body <- switch(basename(req$url), s = bytes, i.xml = index, dc_urlset)
        httr2::response(200L, url = req$url, body = body)
      })
      for (run in list(validate_sitemap, function(x) {
        audit_sitemap(x)$findings
      })) {
        # In a batch: validation of one text file that is not UTF-8 raises.
        # The sitemap beside it does not speak for it.
        ok <- "https://ex.com/ok.xml"
        expect_stopped(suppressWarnings(run(c(path, ok))), path, kind)
        expect_stopped(suppressWarnings(run(c(url, ok))), url, kind)
        expect_stopped(suppressWarnings(run(root)), url, kind)
      }
    }
  }
})

test_that("a child over the decompression ceiling is never shown as checked", {
  root <- "https://ex.com/i.xml"
  url <- "https://ex.com/s"
  httr2::local_mocked_responses(function(req) {
    body <- if (req$url == root) charToRaw(index_xml(url)) else dc_gz(dc_urlset)
    httr2::response(200L, url = req$url, body = body)
  })
  withr::local_options(sitemapr.max_decompressed = 10)
  expect_stopped(suppressWarnings(validate_sitemap(root)), url, "ceiling")
})

test_that("an archive member that cannot be read is never shown as checked", {
  bad <- list(
    "cut.xml" = dc_broken[["not-well-formed"]],
    "late.txt" = c(
      charToRaw(strrep("https://ex.com/a\n", 300)),
      raw(1),
      as.raw(1)
    )
  )
  for (name in names(bad)) {
    path <- withr::local_tempfile(fileext = ".tar.gz")
    withr::with_tempdir({
      writeBin(dc_urlset, "ok.xml")
      writeBin(bad[[name]], name)
      utils::tar(path, c("ok.xml", name), "gzip", tar = "internal")
    })
    for (run in list(validate_sitemap, function(x) audit_sitemap(x)$findings)) {
      f <- run(path)
      expect_true("UNSUPPORTED_FORMAT" %in% f$code, label = name)
      expect_stopped(f, paste0(path, "#archive-member:", name), name)
    }
  }
  # A corrupt gzip member fails the whole archive.
  path <- withr::local_tempfile(fileext = ".tar.gz")
  withr::with_tempdir({
    writeBin(dc_urlset, "ok.xml")
    writeBin(head(dc_gz(dc_urlset), -9L), "cut.xml.gz")
    utils::tar(path, c("ok.xml", "cut.xml.gz"), "gzip", tar = "internal")
  })
  expect_stopped(validate_sitemap(path), path, "inner gzip")
})
