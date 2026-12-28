# Text in front of the markup (#152): the notice of a PHP page, a second
# byte-order mark or a no-break space. No parser takes such a document, and it
# is no text sitemap, so it is refused on every route like one with a blank line
# in front of its declaration.

skip_on_cran()

lt_document <- function(locs = "1") {
  paste0("<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n", op_urlset(locs), "\n")
}

lt_bom <- as.raw(c(0xEF, 0xBB, 0xBF))

lt_bodies <- function() {
  document <- charToRaw(lt_document())
  notice <- "Notice: Undefined variable $x in /var/www/a.php on line 3"
  list(
    blank = c(charToRaw("\n"), document),
    notice = c(charToRaw(paste0(notice, "\n")), document),
    notice_cr = c(charToRaw(paste0(notice, "\r")), document),
    same_line = c(charToRaw(paste0(notice, " ")), document),
    marked_notice = c(lt_bom, charToRaw(paste0(notice, "\r\n\t")), document),
    second_mark = c(lt_bom, lt_bom, document),
    no_break_space = c(as.raw(c(0xC2, 0xA0)), document),
    no_declaration = charToRaw(paste0(notice, "\n", op_urlset("1")))
  )
}

lt_refusals <- function(findings) {
  found <- findings[findings$code == "UNSUPPORTED_FORMAT", ]
  aside <- c("DECOMPRESS_NOT_SITEMAP", "PROTOCOL_LASTMOD_DATE_ONLY")
  codes <- setdiff(findings$code, aside)
  codes <- codes[!startsWith(codes, "ENCODING_")]
  expect_identical(unique(codes), "UNSUPPORTED_FORMAT")
  found[c("severity", "subject_ref")]
}

test_that("text in front of the markup is refused, submitted alone", {
  bodies <- lt_bodies()
  for (name in names(bodies)) {
    path <- op_file(bodies[[name]])
    expect_error(read_sitemap(path), class = "sitemapr_xml_parse_error")
    found <- lt_refusals(validate_sitemap(path))
    expect_identical(found$subject_ref, path, info = name)
    expect_identical(found$severity, "error", info = name)
  }
})

test_that("text in front of the markup is refused in a child of an index", {
  bodies <- lt_bodies()
  paths <- paste0(names(bodies), ".xml")
  op_serve(c(
    list("index.xml" = op_index(c(paths, "good.xml"))),
    stats::setNames(bodies, paths),
    list("good.xml" = lt_document("2"))
  ))
  rows <- read_sitemap(op_url("index.xml"))
  expect_identical(rows$loc, op_url("2"))
  expect_setequal(sitemap_problems(rows)$subject_ref, op_url(paths))
  found <- lt_refusals(validate_sitemap(op_url("index.xml")))
  expect_setequal(found$subject_ref, op_url(paths))
})

test_that("text in front of the markup is refused in an archive member", {
  bodies <- lt_bodies()
  paths <- paste0(names(bodies), ".xml")
  members <- c(
    stats::setNames(bodies, paths),
    list("good.xml" = lt_document("2"))
  )
  path <- op_file(op_gzip(op_tar(members)), ".tar.gz")
  rows <- read_sitemap(path)
  expect_identical(rows$loc, op_url("2"))
  refs <- archive_member_ref(path, ref_encode_payload(paths))
  expect_identical(sitemap_problems(rows)$subject_ref, refs)
  expect_identical(
    sitemap_problems(rows)$severity,
    rep("warning", length(refs))
  )
  expect_setequal(lt_refusals(validate_sitemap(path))$subject_ref, refs)
})

test_that("what is behind the text gives the format", {
  behind <- function(...) sniff_format(charToRaw(paste0("Notice: x\n", ...)))
  declared <- "<?xml version=\"1.0\"?>"
  expect_identical(behind(declared, op_urlset("1")), "xml-urlset")
  expect_identical(behind("  <x:URLSET xmlns:x='y'/>"), "xml-urlset")
  expect_identical(behind(op_index("1")), "xml-sitemapindex")
  # Right behind the text, as an echo without a line end leaves it.
  expect_identical(behind("<br />", op_urlset("1")), "xml-urlset")
  expect_identical(behind("Done.", declared, op_urlset("1")), "xml-urlset")
  expect_identical(behind("<rss version='2.0'>"), "feed")
  expect_identical(behind("<feed>"), "feed")
  expect_identical(behind(declared, "<catalog/>"), "xml")
  expect_identical(behind(declared, "<html/>"), "html")
  subset <- "<!DOCTYPE urlset [<!ENTITY a \"]><b>\">]>"
  expect_identical(behind(declared, subset, op_urlset("1")), "xml-urlset")
})

test_that("a text sitemap is never taken for markup behind text", {
  texts <- list(
    c("https://example.com/?q=<urlset>", "https://example.com/%3Curlset%3E"),
    c("https://example.com/a <urlset> b", "https://example.com/2"),
    c("https://example.com/1", "<?xml version=\"1.0\"?>", "<urlset>"),
    c("Our pages", "\thttps://example.com/1", "https://example.com/ <rss>"),
    c("Our pages", "<b>bold</b>", "<url>", "<?xmlish ?>"),
    c("caf\u00e9", "HTTP://EXAMPLE.COM/1", " <feed>")
  )
  for (lines in texts) {
    for (end in c("\n", "\r", "\r\n")) {
      body <- charToRaw(enc2utf8(paste(lines, collapse = end)))
      expect_identical(sniff_format(body), "text")
      expect_identical(sniff_format(c(lt_bom, body)), "text")
    }
  }
  path <- op_file(paste(texts[[1L]], collapse = "\n"), ".txt")
  expect_identical(read_sitemap(path)$loc, texts[[1L]])
  expect_false("UNSUPPORTED_FORMAT" %in% validate_sitemap(path)$code)
})

test_that("the search for markup behind text takes linear time", {
  expect_linear_time(
    sniff_format,
    function(n) charToRaw(paste0("x", strrep("\n <a", n))),
    20000L
  )
})
