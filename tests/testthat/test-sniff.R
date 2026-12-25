# Byte-level format sniffer unit tests (Layer B + fetch_classification.feature
# sniff scenarios). Internal fns are referenced via sitemapr_test_ns$.
#
# Inputs are built as raw vectors: charToRaw() for text/markup, as.raw() for
# fixed magic bytes, gzfile()+writeBin() for real gzip-container bytes (NB:
# memCompress(., "gzip") emits a raw zlib stream "78 9c", NOT a gzip container
# with the 1f 8b magic, so it cannot be used to exercise the sniffer), and a
# synthesized 512-byte block with "ustar" at offset 257 for an uncompressed tar.

sniff <- function(x) sitemapr_test_ns$sniff_format(x)

# Produce real gzip-container bytes (leading magic 1f 8b) for a raw payload.
gzip_bytes <- function(payload) {
  tf <- tempfile()
  on.exit(unlink(tf), add = TRUE)
  con <- gzfile(tf, "wb")
  writeBin(payload, con)
  close(con)
  readBin(tf, what = "raw", n = file.info(tf)$size)
}

# Build a minimal but valid uncompressed POSIX tar header block: 512 zero bytes
# with the ASCII magic "ustar" placed at offset 257 (0-based).
make_tar_header <- function() {
  block <- raw(512L)
  block[258:262] <- charToRaw("ustar")
  block
}

# ---- empty -------------------------------------------------------------------

test_that("zero-length raw is empty", {
  expect_identical(sniff(raw(0L)), "empty")
})

test_that("NULL is empty", {
  expect_identical(sniff(NULL), "empty")
})

test_that("whitespace-only content is empty (#64)", {
  expect_identical(sniff(charToRaw("   \n\t  \r\n")), "empty")
})

# ---- gzip --------------------------------------------------------------------

test_that("gzip magic bytes classify as gzip", {
  expect_identical(sniff(as.raw(c(0x1F, 0x8B, 0x08, 0x00))), "gzip")
})

test_that("real gzip-compressed XML classifies as gzip (feature scenario)", {
  xml <- '<?xml version="1.0"?><urlset><url><loc>http://a/</loc></url></urlset>'
  gz <- gzip_bytes(charToRaw(xml))
  expect_identical(sniff(gz), "gzip")
})

test_that("a gzip-wrapped tar (.tar.gz) sniffs as gzip, not tar", {
  payload <- as.raw(c(make_tar_header(), make_tar_header()))
  gz <- gzip_bytes(payload)
  expect_identical(sniff(gz), "gzip")
})

# ---- tar ---------------------------------------------------------------------

test_that("uncompressed POSIX tar header classifies as tar", {
  expect_identical(sniff(make_tar_header()), "tar")
})

test_that("tar magic not at offset 257 does not classify as tar", {
  block <- raw(512L)
  block[1:5] <- charToRaw("ustar")
  # No NUL-free text either, so this falls through to binary (NUL-filled).
  expect_false(identical(sniff(block), "tar"))
})

test_that("a NUL-interleaved magic window classifies, never raises", {
  # SITE-ctkdkuna: reading the magic through rawToChar() raised a bare base R
  # `embedded nul in string` here, because a NUL FOLLOWED BY a non-NUL cannot
  # be decoded. All-NUL and trailing-NUL windows decode fine, which is why the
  # existing coverage (512 zero bytes) never reached it.
  block <- raw(300L)
  block[258:262] <- as.raw(c(0L, 97L, 0L, 97L, 0L))
  expect_identical(sniff(block), "binary")
})

test_that("every magic-window shape sniffs without decoding the bytes", {
  windows <- list(
    interleaved = c(0L, 97L, 0L, 97L, 0L),
    all_nul = c(0L, 0L, 0L, 0L, 0L),
    trailing_nul = c(97L, 97L, 0L, 0L, 0L),
    leading_nul = c(0L, 0L, 97L, 97L, 97L),
    high_bytes = c(0xFFL, 0x00L, 0xFEL, 0x00L, 0xFDL)
  )
  for (nm in names(windows)) {
    block <- raw(300L)
    block[258:262] <- as.raw(windows[[nm]])
    expect_identical(sniff(block), "binary", info = nm)
  }
})

test_that("a real ustar magic still classifies as tar after the raw compare", {
  # The byte compare must not have loosened the match: only the exact five
  # ASCII bytes at offset 257 are tar.
  expect_identical(sniff(make_tar_header()), "tar")
  near <- make_tar_header()
  near[262] <- charToRaw("X")
  expect_false(identical(sniff(near), "tar"))
})

test_that("a sitemap with \"ustar\" where a tar has it is read (#106)", {
  # `open`, a path that puts the word at offset 257, and `close`.
  with_ustar <- function(open, close = "") {
    path <- paste0(strrep("a", 256L - nchar(open)), "mustard")
    doc <- paste0(open, path, close)
    expect_identical(charToRaw(doc)[258:262], charToRaw("ustar"))
    list(doc = doc, loc = paste0(op_site, path))
  }
  start <- function(root, entry) {
    sprintf("<%s %s><%s><loc>%s", root, op_ns, entry, op_site)
  }
  urlset <- with_ustar(start("urlset", "url"), "</loc></url></urlset>")
  text <- with_ustar(op_site)
  more <- "</loc></sitemap><sitemap><loc>https://example.com/b.gz"
  index <- with_ustar(
    start("sitemapindex", "sitemap"),
    paste0(more, "</loc></sitemap></sitemapindex>")
  )
  expect_identical(sniff_format(charToRaw(urlset$doc)), "xml-urlset")
  expect_identical(sniff_format(charToRaw(text$doc)), "text")
  expect_identical(sniff_format(charToRaw(index$doc)), "xml-sitemapindex")

  # In UTF-16, two NULs can meet, and three characters spell the word.
  open <- paste0("<urlset ", op_ns, "><url><loc>", op_site)
  word <- "\u0100a\u7541\u7473\u7261"
  pad <- strrep("a", 125L - nchar(open))
  wide <- paste0(open, pad, word, "</loc></url></urlset>")
  wide <- c(
    as.raw(c(0xff, 0xfe)),
    iconv(wide, "UTF-8", "UTF-16LE", toRaw = TRUE)[[1L]]
  )
  expect_identical(wide[258:262], charToRaw("ustar"))
  expect_identical(sniff_format(wide), "xml-urlset")

  skip_if_not_installed("httr2")
  zipped <- op_gzip(urlset$doc)
  expect_identical(read_sitemap(op_file(urlset$doc))$loc, urlset$loc)
  expect_identical(read_sitemap(op_file(zipped, ".gz"))$loc, urlset$loc)
  expect_identical(read_sitemap(op_file(text$doc, ".txt"))$loc, text$loc)
  pages <- list("index.xml" = index$doc, "b.gz" = zipped)
  pages[[sub(op_site, "", index$loc, fixed = TRUE)]] <- urlset$doc
  op_serve(pages)
  audit <- audit_sitemap(op_url("index.xml"))
  expect_identical(audit_tree(audit)$status, rep("accepted", 2L))
  expect_identical(audit_urls(audit)$loc, rep(urlset$loc, 2L))
  expect_false("UNSUPPORTED_FORMAT" %in% audit_findings(audit)$code)
})

# ---- xml-urlset --------------------------------------------------------------

test_that("XML urlset classifies as xml-urlset", {
  body <- '<?xml version="1.0" encoding="UTF-8"?>
<urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">
  <url><loc>https://example.com/</loc></url>
</urlset>'
  expect_identical(sniff(charToRaw(body)), "xml-urlset")
})

test_that("XML body served as .txt classifies by bytes (feature scenario)", {
  # The file is named sitemap.txt but the BYTES are XML: must be xml-urlset.
  ns <- "http://www.sitemaps.org/schemas/sitemap/0.9"
  body <- paste0(
    "<urlset xmlns=\"",
    ns,
    "\">",
    "<url><loc>https://e/</loc></url></urlset>"
  )
  expect_identical(sniff(charToRaw(body)), "xml-urlset")
})

test_that("namespace-prefixed urlset root is recognized", {
  ns <- "http://www.sitemaps.org/schemas/sitemap/0.9"
  body <- paste0(
    "<sm:urlset xmlns:sm=\"",
    ns,
    "\"></sm:urlset>"
  )
  expect_identical(sniff(charToRaw(body)), "xml-urlset")
})

test_that("BOM-prefixed XML urlset classifies as xml-urlset", {
  bom <- as.raw(c(0xEF, 0xBB, 0xBF))
  body <- as.raw(c(bom, charToRaw('<urlset xmlns="x"><url/></urlset>')))
  expect_identical(sniff(body), "xml-urlset")
})

test_that("UTF-16 BOM-prefixed XML urlset classifies as xml-urlset", {
  bom <- as.raw(c(0xFE, 0xFF))
  body <- as.raw(c(bom, charToRaw("<urlset></urlset>")))
  expect_identical(sniff(body), "xml-urlset")
})

test_that("XML decl plus comment before the root still finds urlset", {
  body <- '<?xml version="1.0"?>
<!-- generated by the build -->
<urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9"></urlset>'
  expect_identical(sniff(charToRaw(body)), "xml-urlset")
})

test_that("a character outside ASCII does not end a comment (#90)", {
  urlset <- '<urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9"/>'
  # An "é", a character of three bytes, DEL, and characters whose UTF-16 bytes
  # look like nothing (U+0100) or like dashes (U+2D2D).
  for (odd in c("\u00e9", "\u4e2d", "\u007f", "\u0100", "\u2d2d", "\u3e2d")) {
    for (pad in c("", strrep("x", 5000))) {
      doc <- paste0("<!-- a -", odd, "->", pad, " <feed> -->", urlset)
      expect_identical(sniff(charToRaw(enc2utf8(doc))), "xml-urlset")
      for (to in c("UTF-16LE", "UTF-16BE")) {
        wide <- iconv(doc, "UTF-8", to, toRaw = TRUE)[[1L]]
        mark <- as.raw(if (to == "UTF-16LE") c(0xFF, 0xFE) else c(0xFE, 0xFF))
        expect_identical(sniff(wide), "xml-urlset")
        expect_identical(sniff(c(mark, wide)), "xml-urlset")
      }
    }
  }
})

test_that("a character outside ASCII does not make another name (#90)", {
  expect_identical(sniff(charToRaw("<\u00e9urlset/>")), "xml")
  expect_identical(sniff(charToRaw("<html\u00e9/>")), "xml")
  expect_identical(sniff(charToRaw("<\u00e9:urlset/>")), "xml-urlset")
  expect_identical(sniff(charToRaw("<\u00e9l\u00e9ment/>")), "xml")
})

test_that("a UTF-16 mark on single-byte markup still finds the root", {
  doc <- c(as.raw(c(0xFF, 0xFE)), charToRaw("<urlset></urlset>"))
  expect_identical(sniff(doc), "xml-urlset")
})

test_that("urlset behind a DOCTYPE with an internal subset is xml-urlset", {
  # The xxe-attempt.xml shape: the internal subset's ENTITY declaration contains
  # its own ">", so a naive "consume to first >" would strand "]>...<urlset>"
  # and misroute to the text classifier. The bracket-skip must reach the root.
  body <- paste0(
    "<?xml version=\"1.0\"?>",
    "<!DOCTYPE urlset [ <!ENTITY xxe SYSTEM \"file:///etc/hostname\"> ]>",
    "<urlset xmlns=\"http://www.sitemaps.org/schemas/sitemap/0.9\">",
    "<url><loc>https://example.com/</loc></url></urlset>"
  )
  expect_identical(sniff(charToRaw(body)), "xml-urlset")
})

test_that("DOCTYPE with no internal subset before urlset still works", {
  body <- paste0(
    "<!DOCTYPE urlset SYSTEM \"sitemap.dtd\">",
    "<urlset xmlns=\"http://www.sitemaps.org/schemas/sitemap/0.9\"></urlset>"
  )
  expect_identical(sniff(charToRaw(body)), "xml-urlset")
})

# ---- xml-sitemapindex --------------------------------------------------------

test_that("XML sitemapindex classifies as xml-sitemapindex", {
  body <- '<?xml version="1.0" encoding="UTF-8"?>
<sitemapindex xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">
  <sitemap><loc>https://example.com/sitemap1.xml</loc></sitemap>
</sitemapindex>'
  expect_identical(sniff(charToRaw(body)), "xml-sitemapindex")
})

# ---- feed (RSS / Atom) -------------------------------------------------------

test_that("an RSS root classifies as feed", {
  body <- '<?xml version="1.0"?><rss version="2.0"><channel></channel></rss>'
  expect_identical(sniff(charToRaw(body)), "feed")
})

test_that("an Atom feed root classifies as feed", {
  body <- paste0(
    "<feed xmlns=\"http://www.w3.org/2005/Atom\"><entry/></feed>"
  )
  expect_identical(sniff(charToRaw(body)), "feed")
})

# ---- generic xml -------------------------------------------------------------

test_that("well-formed XML with an unrelated root classifies as xml", {
  body <- '<?xml version="1.0"?><catalog><book/></catalog>'
  expect_identical(sniff(charToRaw(body)), "xml")
})

# ---- html --------------------------------------------------------------------

test_that("DOCTYPE html classifies as html", {
  body <- paste0(
    "<!DOCTYPE html><html><head><title>Hi</title></head>",
    "<body></body></html>"
  )
  expect_identical(sniff(charToRaw(body)), "html")
})

test_that("leading <html> tag classifies as html", {
  body <- "<html lang=\"en\"><body>x</body></html>"
  expect_identical(sniff(charToRaw(body)), "html")
})

test_that("HTML masquerading inside markup is html, not an xml sitemap", {
  # An error page that mentions urlset in text but is really HTML.
  body <- paste0(
    "<!doctype html>\n",
    "<html><body><p>No urlset here, just a 404.</p></body></html>"
  )
  expect_identical(sniff(charToRaw(body)), "html")
})

# ---- text --------------------------------------------------------------------

test_that("plain text list of URLs classifies as text", {
  body <- "https://example.com/a\nhttps://example.com/b\n"
  expect_identical(sniff(charToRaw(body)), "text")
})

test_that("UTF-8 text with high bytes is still text", {
  body <- "café résumé über\n"
  expect_identical(sniff(charToRaw(enc2utf8(body))), "text")
})

# ---- binary ------------------------------------------------------------------

test_that("content with a NUL byte classifies as binary", {
  body <- as.raw(c(charToRaw("PK"), 0x00, 0x03, charToRaw("more")))
  expect_identical(sniff(body), "binary")
})

test_that("dense control bytes (no NUL) classify as binary", {
  ctrl <- as.raw(rep(0x01L, 100L))
  expect_identical(sniff(ctrl), "binary")
})

# ---- coercion + short input --------------------------------------------------

test_that("a non-raw (integer) vector is coerced before sniffing", {
  # Integer bytes for "<html"; sniff_format() coerces with as.raw() first.
  html_ints <- c(0x3CL, 0x68L, 0x74L, 0x6DL, 0x6CL)
  expect_identical(sniff(html_ints), "html")
})

test_that("input shorter than a magic sequence is not misread", {
  # A single 0x1f byte must not match the 2-byte gzip magic (1f 8b).
  expect_identical(sniff(as.raw(0x1FL)), "binary")
})

# ---- XML prologue stripping edge cases ---------------------------------------

test_that("an unterminated comment strands no usable root", {
  expect_identical(sniff(charToRaw("<!-- never closed")), "xml")
})

test_that("an unterminated processing instruction strands no usable root", {
  expect_identical(sniff(charToRaw('<?xml version="1.0"')), "xml")
})

test_that("a DOCTYPE with no closing '>' strands no usable root", {
  # A bare unterminated <!doctype html ...> still resolves to html via the
  # trailing direct-doctype check.
  expect_identical(sniff(charToRaw("<!DOCTYPE html")), "html")
})

test_that("a DOCTYPE internal subset with no closing ']' strands no root", {
  expect_identical(sniff(charToRaw("<!DOCTYPE a [ b >")), "xml")
})

test_that("a closed internal subset with no trailing '>' strands no root", {
  expect_identical(sniff(charToRaw("<!DOCTYPE a [ x > ]")), "xml")
})

# ---- helper-level defensive branches -----------------------------------------

test_that("sniff_is_text() treats zero-length input as not text", {
  expect_false(sitemapr_test_ns$sniff_is_text(raw(0)))
})

test_that("sniff_markup_preview() of empty bytes is the empty string", {
  expect_identical(sitemapr_test_ns$sniff_markup_preview(raw(0)), "")
})

test_that("sniff_strip_prologue() of whitespace-only input is empty", {
  expect_identical(sitemapr_test_ns$sniff_strip_prologue("   \n\t"), "")
})

test_that("a quoted identifier does not end a DOCTYPE (#102)", {
  # XML 1.0 section 2.8. The parser agrees that these are well-formed.
  heads <- c(
    'SYSTEM "x><feed>"',
    "SYSTEM 'x\"><feed>'",
    'PUBLIC "-//x//y" "><html>"',
    'SYSTEM "x[<feed>"',
    'SYSTEM "><feed>" [<!ENTITY a "]><feed>">]'
  )
  for (head in heads) {
    for (pad in c("", paste0("<!--", strrep(" ", 5000L), "-->"))) {
      doc <- sprintf("%s<!DOCTYPE urlset %s><urlset/>", pad, head)
      expect_no_error(xml2::read_xml(doc))
      expect_identical(sniff_format(charToRaw(doc)), "xml-urlset")
    }
  }
  open <- '<!DOCTYPE urlset SYSTEM "x><feed>'
  expect_identical(sniff_format(charToRaw(open)), "xml")
})

test_that("the dashes that open a comment do not close it", {
  # XML 1.0 §2.5: `<!-->` and `<!--->` are the start of a comment.
  for (open in c("<!-->", "<!--->")) {
    for (pad in c("", strrep(" ", 20000L))) {
      doc <- paste0(open, " <feed> ", pad, "--><urlset/>")
      expect_no_error(xml2::read_xml(doc))
      expect_identical(sniff_format(charToRaw(doc)), "xml-urlset")
    }
  }
  expect_no_error(sniff_format(charToRaw("<!--")))
  expect_no_error(sniff_format(charToRaw(paste0(strrep(" ", 20000L), "<!--"))))
})
