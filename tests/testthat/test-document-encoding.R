# The XML parser reads a document in the encoding that the package finds for it
# (#152): a byte-order mark, then the XML declaration, then the charset of the
# HTTP header, then UTF-8 (docs/sitemap-spec.md §3). libxml2 2.9 shows a parse
# that goes without it, as it follows the declaration there.

de_url <- "https://example.com/caf\u00e9"

de_doc <- function(encoding = NULL, path = "caf\u00e9", before = 0L) {
  declared <- if (!is.null(encoding)) {
    sprintf('<?xml version="1.0" encoding="%s"?>\n', encoding)
  }
  filler <- paste0(op_url(seq_len(before)), recycle0 = TRUE)
  locs <- c(filler, op_url(path))
  enc2utf8(paste0(
    declared,
    "<urlset ",
    op_ns,
    ">",
    paste0("<url><loc>", locs, "</loc></url>", collapse = "\n"),
    "</urlset>"
  ))
}

de_bytes <- function(text, encoding = "UTF-8", mark = NULL) {
  c(as.raw(mark), iconv(text, "UTF-8", encoding, toRaw = TRUE)[[1L]])
}

de_mark <- list(
  "UTF-8" = c(0xef, 0xbb, 0xbf),
  "UTF-16LE" = c(0xff, 0xfe),
  "UTF-16BE" = c(0xfe, 0xff)
)

de_latin <- function(type = "text/xml; charset=ISO-8859-1", ...) {
  list(
    body = de_bytes(de_doc(...), "ISO-8859-1"),
    headers = list("Content-Type" = type)
  )
}

test_that("a byte-order mark wins over the XML declaration", {
  for (marked in names(de_mark)) {
    for (declared in c("ISO-8859-1", "UTF-8", "UTF-16", "windows-1250")) {
      text <- de_doc(declared)
      path <- op_file(de_bytes(text, marked, de_mark[[marked]]))
      about <- paste(marked, "mark,", declared, "declared")
      expect_no_warning(out <- read_sitemap(path))
      expect_identical(out$loc, de_url, info = about)
      expect_equal(nrow(sitemap_problems(out)), 0L, info = about)
    }
  }
})

test_that("a mark holds for the whole of a long document", {
  # The parser reads in blocks of 4,000 bytes.
  text <- de_doc("ISO-8859-1", before = 3000L)
  for (marked in names(de_mark)) {
    path <- op_file(de_bytes(text, marked, de_mark[[marked]]))
    out <- read_sitemap(path)
    expect_equal(nrow(out), 3001L, info = marked)
    expect_identical(out$loc[[3001L]], de_url, info = marked)
  }
})

test_that("a mark wins in an index, its children and an archive", {
  body <- de_bytes(de_doc("ISO-8859-1"), mark = de_mark[["UTF-8"]])
  index <- sub(
    "<sitemapindex",
    '<?xml version="1.0" encoding="ISO-8859-1"?><sitemapindex',
    op_index("caf\u00e9.xml"),
    fixed = TRUE
  )
  index <- de_bytes(enc2utf8(index), mark = de_mark[["UTF-8"]])
  children <- decode_document(index, NA)$children
  expect_identical(children$loc, paste0(de_url, ".xml"))

  op_serve(list("index.xml" = op_index("a.xml"), "a.xml" = body))
  expect_identical(read_sitemap(op_url("index.xml"))$loc, de_url)

  tar <- op_file(op_gzip(op_tar(list("a.xml" = body))), ".tar.gz")
  expect_identical(read_sitemap(tar)$loc, de_url)
})

test_that("the second looks at a document use its encoding", {
  # An undeclared prefix makes the parser warn, and the document is then tried
  # for its end and for what follows it (read_sitemap_xml()).
  extra <- "<x:y/></urlset>"
  text <- sub("</urlset>", extra, de_doc("UTF-16"), fixed = TRUE)
  whole <- de_bytes(text, mark = de_mark[["UTF-8"]])
  out <- op_quiet(read_sitemap(op_file(whole)))
  expect_identical(out$loc, de_url)
  for (tail in c("<a/>", "text")) {
    longer <- op_file(c(whole, charToRaw(tail)))
    expect_error(
      op_quiet(read_sitemap(longer)),
      class = "sitemapr_xml_parse_error"
    )
  }
  cut <- op_file(utils::head(whole, -9L))
  expect_error(op_quiet(read_sitemap(cut)), class = "sitemapr_xml_parse_error")
})

test_that("the charset of the header counts where nothing in the file does", {
  op_serve(list(
    "latin.xml" = de_latin(),
    "polish.xml" = list(
      body = de_bytes(de_doc(path = "\u0142\u00f3d\u017a"), "ISO-8859-2"),
      headers = list("Content-Type" = "text/xml; charset=\"iso-8859-2\"")
    ),
    "latin.xml.gz" = list(
      body = op_gzip(de_latin()$body),
      headers = list("Content-Type" = "text/xml; charset=ISO-8859-1")
    ),
    "index.xml" = op_index("latin.xml", "polish.xml", "latin.xml.gz")
  ))
  polish <- "https://example.com/\u0142\u00f3d\u017a"
  expect_identical(read_sitemap(op_url("latin.xml"))$loc, de_url)
  expect_identical(read_sitemap(op_url("polish.xml"))$loc, polish)
  expect_identical(read_sitemap(op_url("latin.xml.gz"))$loc, de_url)
  for (active in c(1L, 3L)) {
    policy <- request_policy(max_active = active)
    out <- read_sitemap(op_url("index.xml"), policy = policy)
    expect_identical(out$loc, c(de_url, polish, de_url))
  }

  found <- validate_sitemap(op_url("latin.xml"))
  expect_false(any(found$severity == "error"))
  expect_true("ENCODING_NOT_UTF8" %in% found$code)

  probed <- probe_url(op_url("latin.xml"))
  expect_identical(probed$detected_type, "sitemap")
  expect_identical(probed$child_count, 1L)
  tree <- discover_sitemaps(op_url("latin.xml"), from = "sitemap")
  expect_identical(tree$page_count, 1L)
})

test_that("a DOCTYPE does not hide what the header says", {
  # The parser names the root behind a DOCTYPE that the sniffer cannot read.
  odd <- "<!DOCTYPE rss [<!ENTITY a '[\u00e9]'>]>"
  feed <- paste0(
    odd,
    "<rss version='2.0'><channel><item><link>",
    de_url,
    "</link></item></channel></rss>"
  )
  op_serve(list(
    "feed.xml" = list(
      body = de_bytes(enc2utf8(feed), "ISO-8859-1"),
      headers = list("Content-Type" = "text/xml; charset=ISO-8859-1")
    )
  ))
  expect_identical(op_quiet(read_sitemap(op_url("feed.xml")))$loc, de_url)
})

test_that("a header does not garble a file that is UTF-8", {
  # Apache's AddDefaultCharset puts one charset on every file.
  utf8 <- de_bytes(de_doc())
  latin <- de_latin(encoding = "ISO-8859-1")$body
  type <- function(charset) {
    list("Content-Type" = paste0("text/xml; charset=", charset))
  }
  op_serve(list(
    "a.xml" = list(body = utf8, headers = type("ISO-8859-1")),
    "b.xml" = list(body = utf8, headers = type("us-ascii")),
    # The declaration comes before the header.
    "c.xml" = list(body = latin, headers = type("windows-1250")),
    # Unless the header says UTF-8, and the bytes are (#152).
    "f.xml" = list(
      body = de_bytes(de_doc("ISO-8859-1")),
      headers = type("UTF-8")
    ),
    "g.xml" = list(body = latin, headers = type("UTF-8")),
    # A charset of a container says nothing about the document in it.
    "d.xml.gz" = list(
      body = op_gzip(de_latin()$body),
      headers = list("Content-Type" = "application/gzip; charset=ISO-8859-1")
    ),
    "e.xml" = list(body = de_latin()$body, headers = type("no-such-charset"))
  ))
  for (path in paste0(c("a", "b", "c", "f", "g"), ".xml")) {
    expect_identical(read_sitemap(op_url(path))$loc, de_url, info = path)
  }
  for (path in c("d.xml.gz", "e.xml")) {
    expect_error(
      op_quiet(read_sitemap(op_url(path))),
      class = "sitemapr_xml_parse_error"
    )
  }
})

test_that("an index entry without an address is found in such a file too", {
  # expand_index() parses an index again to leave out such entries.
  index <- sub(
    "</sitemapindex>",
    "<sitemap><lastmod>2024-01-01</lastmod></sitemap></sitemapindex>",
    op_index("a.xml?caf\u00e9"),
    fixed = TRUE
  )
  op_serve(list(
    "index.xml" = list(
      body = de_bytes(enc2utf8(index), "ISO-8859-1"),
      headers = list("Content-Type" = "text/xml; charset=ISO-8859-1")
    ),
    "a.xml?caf%C3%A9" = op_urlset("1")
  ))
  found <- op_quiet(validate_sitemap(op_url("index.xml")))
  expect_true("PROTOCOL_LOC_MISSING" %in% found$code)
  expect_false("UNSUPPORTED_FORMAT" %in% found$code)
})
