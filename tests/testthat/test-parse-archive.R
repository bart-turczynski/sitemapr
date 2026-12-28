# Unit tests for bounded, safe local .tar.gz extraction (R/parse-archive.R).
# Pure/offline: every archive is built in-memory by a minimal ustar writer and
# gzipped to a tempfile, so we control exact member names (including unsafe
# ones the real `tar()` would normalize away). No network.

# ---- minimal ustar tar writer ------------------------------------------------
# We deliberately reimplement the writer rather than use utils::tar() so the
# fixtures can carry path-traversal/absolute names byte-for-byte. The reader
# (R/parse-archive.R) does not verify the header checksum, so the checksum field
# is left as the conventional spaces.

skip_on_cran()

tar_header <- function(name, size, typeflag = "0") {
  h <- raw(512L)
  put <- function(h, off, s) {
    b <- charToRaw(s)
    h[(off + 1L):(off + length(b))] <- b
    h
  }
  h <- put(h, 0L, name)
  h <- put(h, 124L, sprintf("%011o", size)) # size (NUL terminator from zeros)
  h <- put(h, 148L, "        ") # checksum field: 8 spaces (unverified)
  h <- put(h, 156L, typeflag)
  h <- put(h, 257L, "ustar") # magic (offset 257); version "00" follows
  h <- put(h, 263L, "00")
  h
}

pad_block <- function(x) {
  r <- length(x) %% 512L
  if (r == 0L) x else c(x, raw(512L - r))
}

# entries: list of list(name=, content=<chr|raw|NULL>, typeflag="0")
write_tar_gz <- function(entries, path) {
  blocks <- raw(0L)
  for (e in entries) {
    tf <- if (is.null(e$typeflag)) "0" else e$typeflag
    content <- e$content
    if (is.null(content)) {
      content <- raw(0L)
    }
    if (is.character(content)) {
      content <- charToRaw(content)
    }
    blocks <- c(
      blocks,
      tar_header(e$name, length(content), tf),
      pad_block(content)
    )
  }
  blocks <- c(blocks, raw(1024L)) # two zero blocks: end-of-archive marker
  con <- gzfile(path, "wb")
  writeBin(blocks, con)
  close(con)
  invisible(path)
}

open_file <- function(path) {
  open_document(readBin(path, "raw", file.size(path)))
}

read_archive <- function(path, source_ref = path, limits = archive_limits()) {
  parse_sitemap_archive(open_file(path), source_ref, limits)
}

# One field of the members with one of `outcomes`.
member_field <- function(res, outcomes, field) {
  hit <- archive_members_with(res$members, outcomes)
  vapply(hit, `[[`, "", field)
}

member_outcomes <- function(res) {
  vapply(res$members, `[[`, "", "outcome")
}

urlset_xml <- function(...) {
  urls <- paste0("<url><loc>", c(...), "</loc></url>", collapse = "")
  paste0(
    '<urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">',
    urls,
    "</urlset>"
  )
}

gz_bytes <- function(text) {
  tf <- withr::local_tempfile(fileext = ".gz")
  con <- gzfile(tf, "wb")
  writeBin(if (is.raw(text)) text else charToRaw(text), con)
  close(con)
  readBin(tf, what = "raw", n = file.info(tf)$size)
}

# Extended headers, as entries for write_tar_gz(). Each describes the entry
# after it, bar a "g", which describes all that follow.
gnu_name <- function(name) {
  list(
    name = "././@LongLink",
    content = c(if (nzchar(name)) charToRaw(name), raw(1L)),
    typeflag = "L"
  )
}

# One "<length> <key>=<value>\n" record. The length counts its own digits.
pax_record <- function(key, value) {
  rest <- c(charToRaw(paste0(" ", key, "=")), charToRaw(value), charToRaw("\n"))
  size <- length(rest)
  while (size != length(rest) + nchar(size)) {
    size <- length(rest) + nchar(size)
  }
  c(charToRaw(as.character(size)), rest)
}

pax_header <- function(..., typeflag = "x") {
  values <- c(...)
  records <- Map(pax_record, names(values), values)
  list(
    name = "PaxHeader/x",
    content = do.call(c, unname(records)),
    typeflag = typeflag
  )
}

# ---- happy path --------------------------------------------------------------

test_that("two sitemap members both contribute rows, distinguished by source", {
  path <- withr::local_tempfile(fileext = ".tar.gz")
  write_tar_gz(
    list(
      list(name = "a.xml", content = urlset_xml("https://a/1", "https://a/2")),
      list(name = "b.xml", content = urlset_xml("https://b/1"))
    ),
    path
  )

  res <- read_archive(path, source_ref = "arc")
  expect_setequal(
    res$rows$loc,
    c("https://a/1", "https://a/2", "https://b/1")
  )
  expect_setequal(
    unique(res$rows$source_sitemap),
    c("arc#archive-member:a.xml", "arc#archive-member:b.xml")
  )
  expect_identical(nrow(res$problems), 0L)
})

test_that("a text sitemap member parses to rows", {
  path <- withr::local_tempfile(fileext = ".tar.gz")
  write_tar_gz(
    list(
      list(name = "urls.txt", content = "https://a/\nhttps://b/\n")
    ),
    path
  )
  res <- read_archive(path)
  expect_identical(res$rows$loc, c("https://a/", "https://b/"))
})

test_that("a text decode failure is reported only on its archive member", {
  path <- withr::local_tempfile(fileext = ".tar.gz")
  bad <- c(as.raw(c(0xff, 0xfe)), charToRaw("https://bad/"))
  # A single invalid line is recoverable and must not cost us this member.
  mixed <- c(
    charToRaw("https://a/\n"),
    as.raw(0xff),
    charToRaw("\nhttps://b/")
  )
  write_tar_gz(
    list(
      list(name = "first.txt", content = mixed),
      list(name = "sub/bad#%\n.txt", content = bad),
      list(name = "last.xml", content = urlset_xml("/relative"))
    ),
    path
  )

  ref <- paste0(path, "#archive-member:sub%2Fbad%23%25%0A.txt")
  out <- read_sitemap(path)
  expect_identical(out$loc, c("https://a/", "https://b/", "/relative"))
  problems <- attr(out, "problems")
  problems <- problems[problems$subject_ref == ref, ]
  expect_identical(problems$subject_ref, ref)
  expect_identical(problems$category, "classification")
  expect_identical(problems$severity, "warning")
  expect_match(problems$message, "UTF-16LE", fixed = TRUE)
  expect_false(grepl("\n", problems$message, fixed = TRUE))

  audit <- audit_sitemap(path)
  expect_setequal(audit_urls(audit)$loc, out$loc)
  for (findings in list(validate_sitemap(path), audit_findings(audit))) {
    row <- findings[findings$code == "UNSUPPORTED_FORMAT", ]
    expect_identical(row$subject_ref, ref)
    expect_identical(row$message, problems$message)
    expect_match(row$evidence[[1L]]$excerpt, "UTF-16LE", fixed = TRUE)
    expect_true("PROTOCOL_URL_NOT_ABSOLUTE" %in% findings$code)
    expect_false("FETCH_FAILED" %in% findings$code)
    expect_false("DECOMPRESS_NOT_SITEMAP" %in% findings$code)
  }
})

test_that("a text member reports its undecodable lines (#55)", {
  bad <- c(
    charToRaw("https://a/\r\nhttps://a/"),
    as.raw(0xff),
    charToRaw("\nhttps://a/b\nhttps://a/"),
    as.raw(0xc3)
  )
  bare <- withr::local_tempfile(fileext = ".txt")
  writeBin(bad, bare)
  path <- withr::local_tempfile(fileext = ".tar.gz")
  write_tar_gz(
    list(
      list(name = "sub/u #\u00e9.txt", content = bad),
      list(name = "all-bad.txt.gz", content = gz_bytes(as.raw(c(0xff, 0x0a)))),
      list(name = "good.txt", content = "https://c/"),
      list(name = "last.xml", content = urlset_xml("/relative"))
    ),
    path
  )
  refs <- paste0(
    path,
    "#archive-member:",
    c("sub%2Fu%20%23%C3%A9.txt", "all-bad.txt.gz")
  )

  expect_no_warning(out <- read_sitemap(path))
  expect_identical(
    out$loc,
    c("https://a/", "https://a/b", "https://c/", "/relative")
  )
  problems <- attr(out, "problems")
  expect_identical(
    problems$subject_ref,
    paste0(refs[c(1, 1, 2)], "#line:", c(2, 4, 1))
  )
  same <- c("severity", "category", "message")
  expect_identical(
    problems[1:2, same],
    attr(read_sitemap(bare), "problems")[same]
  )

  audit <- audit_sitemap(path)
  expect_identical(audit_problems(audit), problems)
  expect_identical(audit_urls(audit)$loc, out$loc)

  alone <- validate_sitemap(bare)
  expect_identical(alone$code, "ENCODING_NOT_UTF8")
  same <- c("severity", "layer", "subject_type", "message", "evidence")
  for (findings in list(validate_sitemap(path), audit_findings(audit))) {
    rows <- findings[findings$code == "ENCODING_NOT_UTF8", ]
    expect_setequal(rows$subject_ref, refs)
    expect_identical(rows[1L, same], alone[same], ignore_attr = TRUE)
    expect_true("PROTOCOL_URL_NOT_ABSOLUTE" %in% findings$code)
    expect_false("DECOMPRESS_NOT_SITEMAP" %in% findings$code)
  }
})

# ---- encoding findings per member (#56) --------------------------------------

xml_document <- function(root, encoding = NULL) {
  entry <- if (identical(root, "urlset")) "url" else "sitemap"
  sprintf(
    paste0(
      '<?xml version="1.0"%s?><%s ',
      'xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">',
      "<%s><loc>https://a/</loc></%s></%s>"
    ),
    if (is.null(encoding)) "" else sprintf(' encoding="%s"', encoding),
    root,
    entry,
    entry,
    root
  )
}

utf8_bom <- as.raw(c(0xef, 0xbb, 0xbf))

utf16_bytes <- function(text) {
  c(
    as.raw(c(0xff, 0xfe)),
    iconv(text, "UTF-8", "UTF-16LE", toRaw = TRUE)[[1L]]
  )
}

# Each case as list(name, content), for one kind of XML root.
xml_encoding_cases <- function(root) {
  undecodable <- charToRaw(xml_document(root))
  undecodable[grepRaw("a/</loc>", undecodable)] <- as.raw(0xff)
  list(
    declared = charToRaw(xml_document(root, "ISO-8859-1")),
    utf8_bom = c(utf8_bom, charToRaw(xml_document(root, "UTF-8"))),
    conflict = c(utf8_bom, charToRaw(xml_document(root, "ISO-8859-1"))),
    utf16_bom = utf16_bytes(xml_document(root, "UTF-16")),
    undecodable = undecodable,
    clean = charToRaw(xml_document(root, "UTF-8"))
  )
}

encoding_rows <- function(findings) {
  rows <- findings[startsWith(findings$code, "ENCODING_"), ]
  rows[order(rows$code), ]
}

# libxml2 warns, alone and in an archive, when a BOM and a declaration disagree.
encoding_states <- function(...) {
  audit <- suppressWarnings(audit_sitemap(c(...), offline = TRUE))
  states <- check_verdicts(audit_findings(audit))
  states <- states[startsWith(states$code, "ENCODING_"), ]
  stats::setNames(states$verdict, states$code)
}

test_that("a member gets the encoding findings of the same file alone (#56)", {
  text <- charToRaw("https://a/\nhttps://b/\n")
  cases <- list(
    urlset = xml_encoding_cases("urlset"),
    sitemapindex = xml_encoding_cases("sitemapindex"),
    text = list(
      utf8_bom = c(utf8_bom, text),
      utf16_bom = utf16_bytes(rawToChar(text)),
      undecodable = c(text, as.raw(0xff)),
      clean = text
    )
  )
  expected <- list(
    declared = "ENCODING_NOT_UTF8",
    utf8_bom = "ENCODING_BOM_DETECTED",
    conflict = c(
      "ENCODING_BOM_DECLARATION_CONFLICT",
      "ENCODING_BOM_DETECTED",
      "ENCODING_NOT_UTF8"
    ),
    utf16_bom = c("ENCODING_BOM_DETECTED", "ENCODING_NOT_UTF8"),
    undecodable = "ENCODING_NOT_UTF8",
    clean = character(0)
  )
  same <- c("code", "severity", "layer", "subject_type", "message", "evidence")

  # An index among the cases lists a sitemap on the web.
  for (kind in names(cases)) {
    ext <- if (identical(kind, "text")) "txt" else "xml"
    for (case in names(cases[[kind]])) {
      bytes <- cases[[kind]][[case]]
      bare <- withr::local_tempfile(fileext = paste0(".", ext))
      writeBin(bytes, bare)
      gz <- withr::local_tempfile(fileext = paste0(".", ext, ".gz"))
      writeBin(gz_bytes(bytes), gz)
      tar <- withr::local_tempfile(fileext = ".tar.gz")
      names <- paste0(c("d/m.", "z."), ext, c("", ".gz"))
      write_tar_gz(
        list(
          list(name = names[1L], content = bytes),
          list(name = names[2L], content = gz_bytes(bytes))
        ),
        tar
      )
      refs <- paste0(
        tar,
        "#archive-member:",
        gsub("/", "%2F", names, fixed = TRUE)
      )

      info <- paste(kind, case)
      alone <- encoding_rows(suppressWarnings(validate_sitemap(
        bare,
        offline = TRUE
      )))
      expect_identical(alone$code, expected[[case]], info = info)
      expect_identical(
        encoding_rows(suppressWarnings(validate_sitemap(gz, offline = TRUE)))[
          same
        ],
        alone[same],
        info = info,
        ignore_attr = TRUE
      )
      for (findings in list(
        suppressWarnings(validate_sitemap(tar, offline = TRUE)),
        suppressWarnings(audit_findings(audit_sitemap(tar, offline = TRUE)))
      )) {
        rows <- encoding_rows(findings)
        expect_identical(nrow(rows), 2L * nrow(alone), info = info)
        for (ref in refs) {
          expect_identical(
            rows[rows$subject_ref == ref, same],
            alone[same],
            info = info,
            ignore_attr = TRUE
          )
        }
      }
      expected_states <- encoding_states(bare)
      # Alone, this file is not known to be an index. The archive skips it as
      # one, so the sitemaps it lists were not read.
      if (info == "sitemapindex undecodable") {
        expected_states[expected_states == "passed"] <- "partial"
      }
      expect_identical(encoding_states(tar), expected_states, info = info)
    }
  }
})

test_that("encoding findings name only the bad members of an archive (#56)", {
  path <- withr::local_tempfile(fileext = ".tar.gz")
  latin1 <- xml_document("urlset", "ISO-8859-1")
  write_tar_gz(
    list(
      list(name = "good.xml", content = xml_document("urlset", "UTF-8")),
      list(name = "latin1.xml", content = latin1),
      list(name = "bom.txt", content = c(utf8_bom, charToRaw("https://b/"))),
      list(
        name = "feed.xml",
        content = '<?xml version="1.0" encoding="ISO-8859-1"?><rss/>'
      ),
      list(name = "misnamed.txt", content = latin1),
      # Not sitemaps: skipped, and no reason to report their encoding.
      list(
        name = "config.txt",
        content = c(utf8_bom, charToRaw('<?xml version="1.0"?><config/>'))
      ),
      list(
        name = "config.xml",
        content = '<?xml version="1.0" encoding="ISO-8859-1"?><config/>'
      ),
      list(name = "notes.md", content = as.raw(c(0x61, 0xff)))
    ),
    path
  )
  rows <- encoding_rows(validate_sitemap(path))
  expect_identical(
    rows$code,
    rep(c("ENCODING_BOM_DETECTED", "ENCODING_NOT_UTF8"), c(1L, 3L))
  )
  expect_identical(
    rows$subject_ref,
    paste0(
      path,
      "#archive-member:",
      c("bom.txt", "feed.xml", "latin1.xml", "misnamed.txt")
    )
  )
  expect_identical(
    unname(encoding_states(path)),
    c("passed", "fired", "passed", "fired")
  )
})

test_that("a member's encoding is not why an archive gave no rows (#56)", {
  path <- withr::local_tempfile(fileext = ".tar.gz")
  index <- c(utf8_bom, charToRaw(xml_document("sitemapindex")))
  write_tar_gz(list(list(name = "index.xml", content = index)), path)
  checks <- attr(validate_sitemap(path), "source_checks")
  expect_setequal(checks$reason, "DECOMPRESS_NOT_SITEMAP")
})

test_that("encoding checks pass only when every member was checked (#56)", {
  archive <- function(..., env = parent.frame()) {
    path <- withr::local_tempfile(fileext = ".tar.gz", .local_envir = env)
    write_tar_gz(list(...), path)
    path
  }
  good <- list(name = "good.xml", content = urlset_xml("https://a/"))
  bom <- list(
    name = "bom.xml",
    content = c(utf8_bom, charToRaw(urlset_xml("https://b/")))
  )
  bare <- withr::local_tempfile(fileext = ".xml")
  writeLines(urlset_xml("https://c/"), bare)
  covered <- archive(good, list(name = "notes.md", content = "x"))
  unsafe <- archive(good, list(name = "../up.xml", content = "x"))
  unnamed <- archive(good, list(name = rawToChar(as.raw(0xff)), content = "x"))
  no_sitemap <- archive(list(name = "notes.md", content = "x"))

  expect_setequal(encoding_states(covered), "passed")
  expect_setequal(encoding_states(covered, bare), "passed")
  # An archive without sitemaps has no say beside a readable source.
  expect_setequal(encoding_states(no_sitemap, bare), "passed")
  expect_setequal(encoding_states(no_sitemap, covered), "passed")

  # A member under a long name is read, so it is checked like any other (#57).
  cut <- list(name = "cut", content = bom$content)
  gnu <- archive(good, gnu_name("long.xml"), cut)
  pax <- archive(good, pax_header(path = "long.xml"), cut)
  for (path in c(gnu, pax)) {
    long <- encoding_states(path)
    expect_identical(long[["ENCODING_BOM_DETECTED"]], "fired")
    expect_identical(long[["ENCODING_NOT_UTF8"]], "passed")
  }
  # A sparse member is not decoded, so its encoding is not known.
  sparse <- archive(
    good,
    pax_header(GNU.sparse.major = "1", GNU.sparse.name = "s.xml", path = "p"),
    list(name = "p", content = paste0("1\n0\n9\n", urlset_xml("https://b/")))
  )
  for (path in c(unsafe, unnamed, sparse)) {
    expect_setequal(encoding_states(path), "partial")
  }
  expect_setequal(encoding_states(no_sitemap), "not-applicable")
  # A covered source does not speak for an unread member elsewhere.
  expect_setequal(encoding_states(covered, unsafe, bare), "partial")

  # A finding still counts beside an unread member; the other checks stay open.
  fired <- encoding_states(archive(
    bom,
    list(name = "../up.xml", content = "x")
  ))
  expect_identical(fired[["ENCODING_BOM_DETECTED"]], "fired")
  expect_identical(fired[["ENCODING_NOT_UTF8"]], "partial")

  # An archive that fails as a whole was not checked either.
  truncated <- withr::local_tempfile(fileext = ".tar.gz")
  con <- gzfile(truncated, "wb")
  writeBin(c(tar_header("a.xml", 5000L), raw(512L)), con)
  close(con)
  expect_setequal(encoding_states(bare, truncated), "partial")
  cut_gzip <- withr::local_tempfile(fileext = ".tar.gz")
  bytes <- readBin(covered, "raw", file.size(covered))
  writeBin(utils::head(bytes, -30L), cut_gzip)
  expect_setequal(encoding_states(bare, cut_gzip), "partial")
  withr::with_options(
    list(sitemapr.archive.max_decompressed = 1024),
    expect_setequal(encoding_states(bare, covered), "partial")
  )

  # The report names what was missed.
  html <- as.character(report_checks_section(
    audit_findings(audit_sitemap(unsafe))
  ))
  expect_match(html, "23 checks partly checked, with nothing found")
  expect_match(html, "ENCODING_CONFLICT.*>Unsafe archive member path</td>")
})

test_that("inner text gzip failures omit the raw decoder's input", {
  path <- withr::local_tempfile(fileext = ".tar.gz")
  # A NUL beyond the sniffer's sample reaches the text decoder.
  bad <- c(charToRaw(strrep("x", 4096L)), raw(1L), charToRaw("private"))
  write_tar_gz(
    list(list(name = "bad.txt.gz", content = gz_bytes(bad))),
    path
  )
  out <- read_sitemap(path)
  expect_identical(nrow(out), 0L)
  ref <- paste0(path, "#archive-member:bad.txt.gz")
  expect_identical(attr(out, "problems")$subject_ref, ref)
  findings <- validate_sitemap(path)
  expect_identical(findings$code, "UNSUPPORTED_FORMAT")
  expect_identical(findings$subject_ref, ref)
  expect_identical(
    findings$evidence[[1L]]$excerpt,
    "The text sitemap could not be decoded as UTF-8 text."
  )
})

test_that("an inner .gz member is decompressed and parsed", {
  path <- withr::local_tempfile(fileext = ".tar.gz")
  write_tar_gz(
    list(
      list(name = "inner.xml.gz", content = gz_bytes(urlset_xml("https://g/1")))
    ),
    path
  )
  res <- read_archive(path)
  expect_identical(res$rows$loc, "https://g/1")
})

# ---- skipping & rejection ----------------------------------------------------

test_that("member names cannot add lines or terminal controls to messages", {
  path <- withr::local_tempfile(fileext = ".tar.gz")
  stem <- "sub/x\n[OK]\r\t#%"
  xml <- paste0(stem, ".xml")
  txt <- paste0(stem, ".txt")
  write_tar_gz(
    list(
      list(name = "a\nb.md", content = "notes"),
      list(name = "../a\rb.xml", content = "unsafe"),
      list(name = xml, content = "<urlset><oops"),
      list(name = txt, content = c(as.raw(c(0xff, 0xfe)), charToRaw("bad")))
    ),
    path
  )

  res <- read_archive(path)
  messages <- res$problems$message
  expect_identical(member_field(res, "not-well-formed", "path"), xml)
  expect_identical(member_field(res, "undecodable-text", "path"), txt)
  expect_match(messages[1L], "Skipped a\\nb.md:", fixed = TRUE)
  expect_match(messages[2L], "'../a\\rb.xml'", fixed = TRUE)
  expect_match(messages[3L], "Member sub/x\\n[OK]\\r\\t#%.xml ", fixed = TRUE)
  expect_match(messages[4L], "Member sub/x\\n[OK]\\r\\t#%.txt ", fixed = TRUE)

  audit <- audit_sitemap(path)
  for (out in list(validate_sitemap(path), audit_findings(audit))) {
    encoding <- startsWith(out$code, "ENCODING_") # the .txt member's UTF-16
    expect_setequal(out$message[!encoding], messages[c(1L, 3L, 4L)])
    expect_false(any(grepl("[[:cntrl:]]", out$message)))
  }
})

test_that("member display escapes control characters and line separators", {
  codes <- c(1:31, 127:159, 0x2028, 0x2029)
  display <- archive_display_name(intToUtf8(codes))
  expect_false(any(utf8ToInt(display) %in% codes))
})

test_that("a non-sitemap file is skipped with an info problem", {
  path <- withr::local_tempfile(fileext = ".tar.gz")
  write_tar_gz(
    list(
      list(name = "sitemap.xml", content = urlset_xml("https://a/1")),
      list(name = "README.md", content = "# hello\nsome prose\n")
    ),
    path
  )
  res <- read_archive(path, source_ref = "arc")
  expect_identical(res$rows$loc, "https://a/1")
  expect_identical(nrow(res$problems), 1L)
  expect_identical(res$problems$severity, "info")
  expect_match(res$problems$subject_ref, "README.md", fixed = TRUE)
})

test_that("a path-traversal member is rejected with a warning problem", {
  path <- withr::local_tempfile(fileext = ".tar.gz")
  write_tar_gz(
    list(
      list(name = "ok.xml", content = urlset_xml("https://a/1")),
      list(name = "../evil.xml", content = urlset_xml("https://evil/"))
    ),
    path
  )
  res <- read_archive(path)
  expect_identical(res$rows$loc, "https://a/1") # evil URL never parsed
  expect_identical(res$problems$severity, "warning")
  expect_match(res$problems$message, "traversal")
  checks <- attr(audit_findings(audit_sitemap(path)), "source_checks")
  unsafe <- paste0(path, "#archive-member:..%2Fevil.xml")
  expect_identical(checks$state[checks$source == unsafe], rep("blocked", 4L))
})

test_that("absolute and drive-letter member names are unsafe", {
  expect_true(tar_is_unsafe_name("/etc/passwd"))
  expect_true(tar_is_unsafe_name("C:/win.xml"))
  expect_true(tar_is_unsafe_name("a/../b"))
  expect_true(tar_is_unsafe_name(""))
  expect_false(tar_is_unsafe_name("dir/sub/sitemap.xml"))
})

test_that("directory and special entries are skipped silently", {
  path <- withr::local_tempfile(fileext = ".tar.gz")
  write_tar_gz(
    list(
      list(name = "d/", content = NULL, typeflag = "5"),
      list(name = "link", content = NULL, typeflag = "2"), # symlink
      list(name = "d/s.xml", content = urlset_xml("https://a/1"))
    ),
    path
  )
  res <- read_archive(path)
  expect_identical(res$rows$loc, "https://a/1")
  expect_identical(nrow(res$problems), 0L) # dirs/special: no problem rows
})

# ---- limits ------------------------------------------------------------------

test_that("exceeding the file-count limit raises sitemapr_archive_limit", {
  path <- withr::local_tempfile(fileext = ".tar.gz")
  write_tar_gz(
    list(
      list(name = "a.xml", content = urlset_xml("https://a/1")),
      list(name = "b.xml", content = urlset_xml("https://b/1")),
      list(name = "c.xml", content = urlset_xml("https://c/1"))
    ),
    path
  )
  expect_error(
    read_archive(path, limits = archive_limits(max_file_count = 2L)),
    class = "sitemapr_archive_limit"
  )
})

test_that("exceeding the on-disk size limit raises sitemapr_archive_limit", {
  path <- withr::local_tempfile(fileext = ".tar.gz")
  write_tar_gz(
    list(
      list(name = "a.xml", content = urlset_xml("https://a/1"))
    ),
    path
  )
  expect_error(
    read_archive(path, limits = archive_limits(max_archive_bytes = 1)),
    class = "sitemapr_archive_limit"
  )
})

test_that("exceeding the decompressed limit raises sitemapr_archive_limit", {
  path <- withr::local_tempfile(fileext = ".tar.gz")
  write_tar_gz(
    list(
      list(name = "a.xml", content = urlset_xml("https://a/1"))
    ),
    path
  )
  expect_error(
    read_archive(
      path,
      limits = archive_limits(max_decompressed_bytes = 1)
    ),
    class = "sitemapr_archive_limit"
  )
})

test_that("the general ceiling stops a bomb before it is materialized", {
  # A 64 MB tar of zeros compresses to a few hundred KB.
  path <- withr::local_tempfile(fileext = ".tar.gz")
  con <- gzfile(path, "wb")
  writeBin(raw(64L * 1024L^2), con)
  close(con)

  withr::with_options(list(sitemapr.max_decompressed = 1024^2), {
    cnd <- rlang::catch_cnd(read_sitemap(path))
  })
  expect_s3_class(cnd, "sitemapr_decompression_limit")
  # About one chunk past the ceiling, not all of it.
  expect_lt(cnd$bytes_read, 2 * 1024^2)
})

# A tar of exactly 2,048 bytes: one member, its padding and the end marker.
tar_2048 <- function() {
  xml <- charToRaw(urlset_xml("https://a/1"))
  c(tar_header("a.xml", length(xml)), pad_block(xml), raw(1024L))
}

write_gz <- function(bytes, break_trailer = FALSE, env = parent.frame()) {
  path <- withr::local_tempfile(fileext = ".tar.gz", .local_envir = env)
  gz <- gz_bytes(bytes)
  if (break_trailer) {
    crc <- length(gz) - 7L
    gz[crc] <- xor(gz[crc], as.raw(1L))
  }
  writeBin(gz, path)
  path
}

local_ceilings <- function(general, archive, env = parent.frame()) {
  withr::local_options(
    list(
      sitemapr.max_decompressed = general,
      sitemapr.archive.max_decompressed = archive
    ),
    .local_envir = env
  )
}

test_that("a tar is held to the general ceiling, then to its own (#66)", {
  tar <- tar_2048()
  expect_length(tar, 2048L)
  path <- write_gz(tar)
  error_class <- function() {
    seen <- lapply(list(read_sitemap, validate_sitemap), function(run) {
      class(rlang::catch_cnd(run(path)))[[1L]]
    })
    expect_identical(seen[[1L]], seen[[2L]])
    seen[[1L]]
  }

  local_ceilings(2048, 2048)
  expect_identical(read_sitemap(path)$loc, "https://a/1")
  local_ceilings(2047, 2048)
  expect_identical(error_class(), "sitemapr_decompression_limit")
  local_ceilings(2048, 2047)
  expect_identical(error_class(), "sitemapr_archive_limit")
  # Over both, the general ceiling is the one reported, whichever is lower.
  local_ceilings(2047, 1024)
  expect_identical(error_class(), "sitemapr_decompression_limit")
  local_ceilings(1024, 2047)
  expect_identical(error_class(), "sitemapr_decompression_limit")
})

test_that("a broken trailer is reported before the archive limit (#66)", {
  path <- write_gz(tar_2048(), break_trailer = TRUE)
  for (archive in c(2048, 2047)) {
    local_ceilings(2048, archive)
    # gzcon() prints the checksum it dislikes.
    expect_error(read_sitemap(path), class = "sitemapr_decompression_error")
    out <- validate_sitemap(path)
    expect_identical(out$code, "UNSUPPORTED_MALFORMED_GZIP")
    expect_identical(nrow(audit_urls(audit_sitemap(path))), 0L)
  }
})

test_that("only a tar is held to the archive's own ceiling (#66)", {
  xml <- charToRaw(urlset_xml("https://a/1"))
  plain <- write_gz(c(xml, rep(charToRaw(" "), 2048L - length(xml))))
  local_ceilings(2048, 1)
  expect_identical(read_sitemap(plain)$loc, "https://a/1")
  local_ceilings(2047, 1e6)
  expect_error(read_sitemap(plain), class = "sitemapr_decompression_limit")

  # A tar without entries is one too, by its zero blocks.
  empty <- write_gz(raw(2048L))
  local_ceilings(2048, 2048)
  expect_error(read_sitemap(empty), class = "sitemapr_empty_archive")
  local_ceilings(2048, 2047)
  expect_error(read_sitemap(empty), class = "sitemapr_archive_limit")
})

test_that("a local archive is inflated once per call (#66)", {
  path <- withr::local_tempfile(fileext = ".tar.gz")
  write_tar_gz(
    list(list(name = "a.xml", content = urlset_xml("https://a/1"))),
    path
  )
  inflate <- gzip_decompress
  seen <- new.env()
  local_mocked_bindings(gzip_decompress = function(...) {
    seen$calls <- seen$calls + 1L
    inflate(...)
  })
  for (run in list(read_sitemap, validate_sitemap, audit_sitemap)) {
    seen$calls <- 0L
    run(path)
    expect_identical(seen$calls, 1L)
  }
})

test_that("an inner .gz member is bounded by the decompressed limit", {
  inner <- withr::local_tempfile(fileext = ".gz")
  con <- gzfile(inner, "wb")
  writeBin(charToRaw(strrep("https://example.com/padding-entry\n", 2e5L)), con)
  close(con)
  gz_member <- readBin(inner, what = "raw", n = file.info(inner)$size)

  expect_error(
    archive_open_member(
      gz_member,
      "big.txt.gz",
      limits = archive_limits(max_decompressed_bytes = 1024L)
    ),
    class = "sitemapr_decompression_limit"
  )
})

# ---- empty & malformed -------------------------------------------------------

test_that("an archive with no regular files raises sitemapr_empty_archive", {
  path <- withr::local_tempfile(fileext = ".tar.gz")
  write_tar_gz(list(list(name = "d/", content = NULL, typeflag = "5")), path)
  expect_error(
    read_archive(path),
    class = "sitemapr_empty_archive"
  )
})

test_that("a corrupt outer gzip raises sitemapr_decompression_error", {
  path <- withr::local_tempfile(fileext = ".tar.gz")
  writeBin(as.raw(c(0x1F, 0x8B, 0x08, 0x00, 0x11, 0x22)), path)
  expect_error(read_sitemap(path), class = "sitemapr_decompression_error")
})

test_that("a truncated tar body raises sitemapr_malformed_archive", {
  # A header claiming a 5000-byte body, but no body bytes follow.
  bad_tar <- c(tar_header("big.xml", 5000L), raw(512L))
  path <- withr::local_tempfile(fileext = ".tar.gz")
  con <- gzfile(path, "wb")
  writeBin(bad_tar, con)
  close(con)
  expect_error(
    read_archive(path),
    class = "sitemapr_malformed_archive"
  )
})

# ---- tar reader edge cases ---------------------------------------------------

test_that("a blank octal header field parses as zero", {
  expect_identical(tar_field_octal(raw(512L), 124L, 12L), 0)
})

test_that("a space-padded octal size reads exactly the member body", {
  h <- tar_header("a.txt", 0L)
  h[125:136] <- c(charToRaw("   12 "), raw(5L), charToRaw(" "))
  body <- charToRaw("0123456789")
  entries <- tar_read_entries(c(h, pad_block(body), raw(1024L)))
  expect_identical(entries[[1L]]$content, body)
})

test_that("a non-UTF-8 size byte makes the archive malformed", {
  h <- tar_header("a.txt", 1L)
  h[130L] <- as.raw(0xff)
  path <- withr::local_tempfile(fileext = ".tar.gz")
  con <- gzfile(path, "wb")
  writeBin(c(h, raw(1536L)), con)
  close(con)

  expect_error(read_sitemap(path), class = "sitemapr_malformed_archive")
  out <- validate_sitemap(path)
  expect_identical(out$code, "UNSUPPORTED_MALFORMED_ARCHIVE")
})

test_that("a corrupt size cannot be repaired by dropping bytes", {
  for (byte in c(charToRaw("8x "), raw(1L))) {
    h <- tar_header("a.txt", 1L)
    h[130L] <- byte
    expect_error(
      tar_read_entries(c(h, raw(1536L))),
      class = "sitemapr_malformed_archive"
    )
  }
})

test_that("a maximum integer size with no body is malformed", {
  h <- tar_header("a.txt", .Machine$integer.max)
  expect_error(tar_read_entries(h), class = "sitemapr_malformed_archive")
})

test_that("an unparseable (overflowing) octal field is malformed", {
  h <- raw(512L)
  h[125:136] <- charToRaw("777777777777") # overflows a 32-bit integer
  expect_error(
    tar_field_octal(h, 124L, 12L),
    class = "sitemapr_malformed_archive"
  )
})

test_that("a stream that ends without a zero block still reads its entries", {
  body <- charToRaw("https://a/1\n")
  bytes <- c(tar_header("a.txt", length(body)), pad_block(body))
  entries <- tar_read_entries(bytes)
  expect_length(entries, 1L)
  expect_identical(entries[[1L]]$name, "a.txt")
})

test_that("a partial trailing header block is malformed", {
  expect_error(
    tar_read_entries(raw(10L)),
    class = "sitemapr_malformed_archive"
  )
})

test_that("a ustar prefix field is prepended to the member name", {
  body <- charToRaw("https://a/1\n")
  h <- tar_header("file.xml", length(body))
  h[346:351] <- charToRaw("subdir") # prefix field at offset 345
  bytes <- c(h, pad_block(body), raw(1024L))
  entries <- tar_read_entries(bytes)
  expect_identical(entries[[1L]]$name, "subdir/file.xml")
})

# The magic and version of the old GNU format, over the POSIX ones.
as_old_gnu <- function(header) {
  header[258:265] <- c(charToRaw("ustar  "), as.raw(0L))
  header
}

test_that("the access time of a GNU incremental archive is no prefix (#59)", {
  body <- pad_block(charToRaw(urlset_xml("https://a/")))
  h <- tar_header("s.xml", nchar(urlset_xml("https://a/")))
  h[346:356] <- charToRaw("14712345670") # atime in the old GNU format
  h[358:368] <- charToRaw("14712345671") # ctime
  path <- withr::local_tempfile(fileext = ".tar.gz")
  con <- gzfile(path, "wb")
  writeBin(c(as_old_gnu(h), body, raw(1024L)), con)
  close(con)
  expect_identical(
    read_archive(path, source_ref = "a")$rows$source_sitemap,
    "a#archive-member:s.xml"
  )

  # The magic alone decides. A long name still replaces the plain one.
  expect_identical(tar_header_name(h), "14712345670/s.xml")
  long <- c(charToRaw("dir/long.xml"), as.raw(0L))
  entries <- tar_read_entries(c(
    as_old_gnu(tar_header("././@LongLink", length(long), "L")),
    pad_block(long),
    as_old_gnu(h),
    body
  ))
  expect_identical(entries[[1L]]$name, "dir/long.xml")
})

# ---- extended headers (#57) --------------------------------------------------

long_dir <- paste(rep("directory", 12L), collapse = "/") # 119 characters

# An entry the plain header names by the first 100 bytes of `name`.
cut_member <- function(name, content) {
  list(name = substr(name, 1L, 100L), content = content)
}

archive_entries <- function(...) {
  path <- withr::local_tempfile(fileext = ".tar.gz")
  write_tar_gz(list(...), path)
  tar_read_entries(gzip_decompress(readBin(path, "raw", file.size(path))))
}

entry_names <- function(...) {
  entries <- archive_entries(...)
  vapply(entries, function(e) as.character(e$name), "")
}

test_that("a member with a path over 100 characters is read (#57)", {
  xml <- file.path(long_dir, "sitemap.xml")
  txt <- file.path(long_dir, "urls.txt")
  headers <- list(
    gnu = gnu_name,
    pax = function(name) pax_header(mtime = "1700000000.5", path = name)
  )
  for (kind in names(headers)) {
    header <- headers[[kind]]
    path <- withr::local_tempfile(fileext = ".tar.gz")
    write_tar_gz(
      list(
        header(xml),
        cut_member(xml, urlset_xml("https://a/1")),
        header(txt),
        cut_member(txt, "https://a/2\n"),
        list(name = "short.xml", content = urlset_xml("https://a/3"))
      ),
      path
    )
    out <- read_sitemap(path)
    expect_identical(out$loc, paste0("https://a/", 1:3), info = kind)
    expect_identical(
      out$source_sitemap,
      paste0(path, "#archive-member:", c(xml, txt, "short.xml")),
      info = kind
    )
    expect_identical(nrow(attr(out, "problems")), 0L, info = kind)
    expect_false("DECOMPRESS_NOT_SITEMAP" %in% validate_sitemap(path)$code)
  }
})

test_that("path checks apply to the full path (#57)", {
  up <- file.path(long_dir, "..", "evil.xml")
  latin1 <- paste0(long_dir, "/", rawToChar(as.raw(0xe4)), ".xml")
  for (header in list(gnu_name, function(x) pax_header(path = x))) {
    path <- withr::local_tempfile(fileext = ".tar.gz")
    bad <- c(up, paste0("/", long_dir, "/a.xml"), "C:/a.xml", latin1)
    entries <- list()
    for (name in bad) {
      entries <- c(
        entries,
        list(
          header(name),
          list(name = "ok.xml", content = urlset_xml("https://evil/"))
        )
      )
    }
    # The full path decides, so an unsafe plain name does no harm.
    entries <- c(
      entries,
      list(
        header("good.xml"),
        list(name = "/cut", content = urlset_xml("https://good/"))
      )
    )
    write_tar_gz(entries, path)
    res <- read_archive(path)
    expect_identical(res$rows$loc, "https://good/")
    expect_identical(
      member_field(res, "unsafe-name", "ref"),
      vapply(bad[1:3], archive_escape_name, "", USE.NAMES = FALSE)
    )
    expect_identical(
      member_field(res, "undecodable-name", "ref"),
      archive_escape_name(latin1)
    )
  }
})

test_that("a long name reaches the next entry only (#57)", {
  a <- list(name = "a.xml", content = "a")
  b <- list(name = "b.xml", content = "b")
  link <- list(name = "l", content = NULL, typeflag = "2")
  target <- list(name = "././@LongLink", content = "target", typeflag = "K")
  for (header in list(gnu_name, function(x) pax_header(path = x))) {
    expect_identical(entry_names(header("long"), a, b), c("long", "b.xml"))
    # A link takes the name with it; a long link target does not.
    expect_identical(entry_names(header("long"), link, b), c(NA, "b.xml"))
    expect_identical(entry_names(header("long"), target, a, b)[1L], "long")
    # The last of several wins, and one with no member after it is dropped.
    expect_identical(entry_names(header("one"), header("two"), a), "two")
    expect_identical(entry_names(a, header("orphan")), "a.xml")
    # An empty one leaves the plain name.
    expect_identical(entry_names(header(""), a), "a.xml")
    empty <- list(name = "h", content = NULL, typeflag = header("x")$typeflag)
    expect_identical(entry_names(empty, a), "a.xml")
  }
})

test_that("a PAX header outranks global and GNU ones (#57)", {
  a <- list(name = "a.xml", content = "a")
  b <- list(name = "b.xml", content = "b")
  global <- pax_header(path = "global", typeflag = "g")
  own <- pax_header(path = "own")
  comment <- pax_header(comment = "path=no", typeflag = "g")
  expect_identical(entry_names(comment, a), "a.xml")
  expect_identical(
    entry_names(global, a, own, b, a),
    c("global", "own", "global")
  )
  expect_identical(entry_names(own, global, a), "own")
  expect_identical(entry_names(global, pax_header(path = ""), a), "a.xml")
  expect_identical(entry_names(global, gnu_name("gnu"), a), "gnu")
  expect_identical(entry_names(own, gnu_name("gnu"), a), "own")
  expect_identical(entry_names(gnu_name("gnu"), own, a), "own")
  # Within one header the last record of a key wins.
  twice <- own
  twice$content <- c(own$content, pax_record("path", "last"))
  expect_identical(entry_names(twice, a), "last")
})

test_that("a PAX size replaces the plain one (#57)", {
  body <- charToRaw(strrep("x", 600L))
  h <- tar_header("a.txt", 0L)
  h[125:136] <- charToRaw("????????????") # not read, so it may be anything
  read <- function(size) {
    pax <- pax_header(size = size)$content
    tar_read_entries(c(
      tar_header("PaxHeader/x", length(pax), "x"),
      pad_block(pax),
      h,
      pad_block(body),
      tar_header("b.txt", 0L),
      raw(1024L)
    ))
  }
  entries <- read("600")
  expect_identical(entries[[1L]]$content, body)
  expect_identical(entries[[2L]]$name, "b.txt")

  # A global size does not apply to an extended header, which has its own.
  named <- c(tar_header("L", 5L, "L"), pad_block(charToRaw("a.xml")))
  member <- c(named, h, pad_block(body))
  pax <- pax_header(size = "600", typeflag = "g")$content
  entries <- tar_read_entries(c(
    tar_header("g", length(pax), "g"),
    pad_block(pax),
    member,
    member
  ))
  expect_identical(vapply(entries, `[[`, "", "name"), c("a.xml", "a.xml"))
  expect_identical(entries[[2L]]$content, body)

  # Parsed once, not again for each entry after it.
  zeros <- tar_extend(
    list(pax = list(), global = list()),
    0x67L,
    pax_header(size = strrep("0", 1e5L), typeflag = "g")$content
  )
  expect_identical(zeros$global$size, 0)

  bad <- c("-1", "1e2", "0x10", " 600", "99999999999", strrep("9", 400L))
  for (size in bad) {
    expect_error(read(size), class = "sitemapr_malformed_archive")
  }
})

test_that("an invalid extended header makes the archive malformed (#57)", {
  a <- list(name = "a.xml", content = "a")
  pax <- function(content) {
    archive_entries(list(name = "x", content = content, typeflag = "x"), a)
  }
  bad <- list(
    "path=long.xml\n",
    "99 path=long.xml\n",
    "16 path=long.xml\n",
    "0 path=long.xml\n",
    "17path=long.xml\n",
    "17 path=long.xmlx",
    "3 \n",
    "5 =x\n",
    "6 key\n",
    "99999999999999999999999 path=x\n",
    c(charToRaw("12 path=a"), raw(1L), charToRaw("b\n")),
    c(pax_record("path", "a.xml"), raw(1L), charToRaw("x"))
  )
  for (content in bad) {
    expect_error(pax(content), class = "sitemapr_malformed_archive")
  }
  padded <- pax(c(pax_record("path", "long.xml"), raw(3L)))
  expect_identical(padded[[1L]]$name, "long.xml")

  for (flag in c("L", "x")) {
    expect_error(
      tar_read_entries(c(tar_header("h", 600L, flag), raw(512L))),
      class = "sitemapr_malformed_archive"
    )
  }
})

test_that("extended headers stay within the archive bounds (#57)", {
  # Together, not one by one. The declared sizes are enough to refuse.
  half <- tar_max_extended_bytes / 2
  big <- c(tar_header("L", half, "L"), raw(half))
  expect_length(tar_read_entries(c(big, big)), 0L)
  expect_error(
    tar_read_entries(c(big, big, tar_header("x", 1L, "x"), raw(512L))),
    "too large",
    class = "sitemapr_malformed_archive"
  )

  for (header in list(gnu_name, function(x) pax_header(path = x))) {
    a <- list(name = "a.xml", content = "a")
    longest <- strrep("x", tar_max_path_bytes)
    expect_identical(entry_names(header(longest), a), longest)
    expect_error(
      entry_names(header(paste0(longest, "x")), a),
      "too long",
      class = "sitemapr_malformed_archive"
    )
    # Only a member's own path matters: a directory's is never used.
    dir <- list(name = "d/", content = NULL, typeflag = "5")
    expect_identical(
      entry_names(header(paste0(longest, "x")), dir, a),
      c(NA, "a.xml")
    )
  }

  # They are not members: neither counted, nor enough to fill an archive.
  path <- withr::local_tempfile(fileext = ".tar.gz")
  member <- list(name = "cut", content = urlset_xml("https://a/"))
  write_tar_gz(list(gnu_name("a.xml"), member), path)
  limits <- archive_limits(max_file_count = 1L)
  expect_identical(
    read_archive(path, limits = limits)$rows$loc,
    "https://a/"
  )
  write_tar_gz(list(gnu_name("a.xml")), path)
  expect_error(read_archive(path), class = "sitemapr_empty_archive")
})

# ---- sparse members (#58) ----------------------------------------------------

# The stored segments of `bytes` at `offset`, each `size` long, as one vector.
sparse_data <- function(bytes, offset, size) {
  bytes[unlist(Map(function(o, s) o + seq_len(s), offset, size))]
}

# A sparse member in each PAX version, as entries for write_tar_gz().
pax_sparse <- function(version, name, offset, size, data, real_size) {
  pairs <- as.vector(rbind(offset, size))
  records <- c(GNU.sparse.size = real_size, GNU.sparse.numblocks = length(size))
  if (version == "0.0") {
    keys <- c("GNU.sparse.offset", "GNU.sparse.numbytes")
    names(pairs) <- rep_len(keys, length(pairs))
    header <- c(records, pairs)
  } else if (version == "0.1") {
    map <- paste(pairs, collapse = ",")
    header <- c(records, GNU.sparse.map = map, GNU.sparse.name = name)
  } else {
    header <- c(
      GNU.sparse.major = 1,
      GNU.sparse.minor = 0,
      GNU.sparse.name = name,
      GNU.sparse.realsize = real_size
    )
    map <- paste0(c(length(size), pairs), "\n", collapse = "")
    data <- c(pad_block(charToRaw(map)), data)
  }
  placeholder <- if (version == "0.0") name else "GNUSparseFile.1/x"
  list(
    pax_header(vapply(header, as.character, "")),
    list(name = placeholder, content = data)
  )
}

# 11 octal digits. sprintf("%o") stops at 2 GiB.
octal_field <- function(x) {
  vapply(x, function(n) paste(n %/% 8^(10:0) %% 8, collapse = ""), "")
}

# The same as an old GNU `S` member: 4 segments in the header, then 21 in each
# block after it. Returns the bytes of the whole entry.
gnu_sparse <- function(name, offset, size, data, real_size) {
  fields <- paste0(octal_field(rbind(offset, size)), " ")
  segments <- charToRaw(paste(fields, collapse = ""))
  h <- as_old_gnu(tar_header(name, length(data), "S"))
  h[484:494] <- charToRaw(octal_field(real_size))
  first <- utils::head(segments, 96L)
  h[386L + seq_along(first)] <- first
  rest <- segments[-seq_along(first)]
  blocks <- raw(0L)
  if (length(rest) > 0L) {
    h[483L] <- as.raw(1L)
    parts <- split(rest, ceiling(seq_along(rest) / 504))
    blocks <- unlist(lapply(seq_along(parts), function(i) {
      more <- as.raw(i < length(parts))
      c(parts[[i]], raw(504L - length(parts[[i]])), more, raw(7L))
    }))
  }
  c(h, blocks, pad_block(data))
}

# An archive of raw entries and entries for write_tar_gz().
sparse_archive <- function(..., env = parent.frame()) {
  path <- withr::local_tempfile(fileext = ".tar.gz", .local_envir = env)
  bytes <- lapply(list(...), function(e) {
    if (is.raw(e)) {
      return(e)
    }
    file <- withr::local_tempfile()
    write_tar_gz(if (is.null(e$name)) e else list(e), file)
    utils::head(gzip_decompress(readBin(file, "raw", file.size(file))), -1024L)
  })
  con <- gzfile(path, "wb")
  writeBin(c(unlist(bytes), raw(1024L)), con)
  close(con)
  path
}

sparse_formats <- c("gnu", "0.0", "0.1", "1.0")
sparse_member <- function(format, ...) {
  if (format == "gnu") gnu_sparse(...) else pax_sparse(format, ...)
}

# The content of the only member, put back together.
sparse_content <- function(path, limits = archive_limits()) {
  tar_bytes <- open_file(path)$bytes
  entry <- tar_read_entries(tar_bytes)[[1L]]
  budget <- archive_sparse_budget(tar_bytes, limits)
  tar_sparse_expand(entry$sparse, entry$content, budget)
}

test_that("a sparse sitemap is read under its real name (#58)", {
  xml <- charToRaw(urlset_xml("https://a/1", "https://a/2"))
  gz <- gz_bytes(xml)
  after <- list(name = "z.xml", content = urlset_xml("https://z/"))
  for (format in sparse_formats) {
    for (content in list(xml, gz)) {
      name <- if (identical(content, gz)) "dir/s.xml.gz" else "dir/s.xml"
      n <- length(content)
      # GNU tar ends a map with an empty segment at the end of the file.
      offset <- c(0, 50, n)
      size <- c(50, n - 50, 0)
      member <- sparse_member(format, name, offset, size, content, n)
      res <- read_archive(sparse_archive(member, after), "a")
      expect_identical(
        res$rows$loc,
        c("https://a/1", "https://a/2", "https://z/"),
        label = format
      )
      expect_identical(
        unique(res$rows$source_sitemap),
        paste0("a#archive-member:", c(name, "z.xml"))
      )
      expect_identical(nrow(res$problems), 0L)
      expect_identical(member_outcomes(res), c("read", "read"))
    }
  }
})

test_that("the holes of a sparse member are filled with zero bytes (#58)", {
  # 60 segments: 4 in a GNU header and 21 in each of three blocks after it.
  n <- 60 * 1024 + 700
  full <- as.raw(rep_len(1:251, n))
  offset <- (seq_len(60) - 1) * 1024 + 512
  size <- rep(512, 60)
  data <- sparse_data(full, offset, size)
  expected <- raw(n)
  kept <- unlist(lapply(offset, function(o) o + 1:512))
  expected[kept] <- full[kept]
  for (format in sparse_formats) {
    member <- sparse_member(format, "s.xml", offset, size, data, n)
    expect_identical(
      sparse_content(sparse_archive(member)),
      expected,
      label = format
    )
    hole <- sparse_member(format, "s.xml", 5000, 0, raw(0L), 5000)
    expect_identical(sparse_content(sparse_archive(hole)), raw(5000L))
  }
})

test_that("a segment longer than one copied chunk is whole (#58)", {
  data <- as.raw(rep_len(1:251, 2.5 * tar_sparse_chunk))
  n <- length(data)
  sparse <- list(
    size = charToRaw(as.character(n + 9)),
    pairs = c(7, n),
    pair_keys = c("offset", "numbytes")
  )
  budget <- archive_sparse_budget(raw(0L), archive_limits())
  whole <- tar_sparse_expand(sparse, data, budget)
  expect_true(identical(whole, c(raw(7L), data, raw(2L))))
})

test_that("a sparse map cannot get past the decompressed limit (#58)", {
  xml <- charToRaw(urlset_xml("https://a/"))
  n <- length(xml)
  good <- list(name = "z.xml", content = urlset_xml("https://z/"))
  read <- function(..., bytes = 20000) {
    limits <- archive_limits(max_decompressed_bytes = bytes)
    read_archive(sparse_archive(..., good), "a", limits = limits)
  }
  too_big <- "its real size exceeds the decompressed limit"
  for (format in sparse_formats) {
    member <- function(real_size, name = "s.xml") {
      sparse_member(format, name, 0, n, xml, real_size)
    }
    # Refused by its size alone: 8 GiB is never allocated.
    for (real_size in c(20000, 8 * 1024^3 - 1)) {
      res <- read(member(real_size))
      expect_identical(res$rows$loc, "https://z/")
      expect_match(res$problems$message, too_big, fixed = TRUE)
      expect_identical(member_outcomes(res), c("sparse-unreadable", "read"))
    }
    # The members share the limit: two fit, the third does not.
    res <- read(
      member(10000),
      member(10000),
      member(10000, "last.xml"),
      bytes = 30000
    )
    refused <- grepl(too_big, res$problems$message, fixed = TRUE)
    expect_identical(
      res$problems$subject_ref[refused],
      "a#archive-member:last.xml"
    )
    # A member skipped for its name is not expanded, so it costs nothing. What
    # it holds is not known, so the missing-loc check may not claim it.
    for (name in c("disk.img", "disk.img.gz")) {
      res <- read(member(8 * 1024^3 - 1, name))
      expect_identical(res$rows$loc, "https://z/")
      expect_identical(
        res$problems$message,
        sprintf("Skipped %s: non-sitemap .img file.", name)
      )
      expect_true(res$members[[1L]]$maybe_xml_sitemap)
    }
  }

  # A size without end is invalid even when there is no limit.
  endless <- pax_sparse("0.1", "s.xml", 0, n, xml, strrep("9", 400))
  res <- read(endless, bytes = Inf)
  expect_identical(res$rows$loc, "https://z/")
  expect_match(res$problems$message, "real size is missing or invalid")
})

test_that("the octal fields of a sparse map parse as the plain ones (#58)", {
  field <- function(...) c(..., raw(12L))[1:12]
  expect_identical(
    tar_octal_fields(c(
      charToRaw("00000000017 "),
      field(charToRaw("  17")),
      field(charToRaw("17 7")), # digits after the end
      field(charToRaw("18")),
      field(as.raw(0L), charToRaw("17")),
      raw(12L),
      as.raw(c(0x80, rep(0, 11))) # base 256
    )),
    c(15, 15, NA, NA, NA, NA, NA)
  )
})

test_that("a sparse map that is wrong fails only its member (#58)", {
  xml <- charToRaw(urlset_xml("https://a/"))
  n <- length(xml)
  good <- list(name = "z.xml", content = urlset_xml("https://z/"))
  expect_unread <- function(member, detail) {
    res <- read_archive(sparse_archive(member, good), "a")
    expect_identical(res$rows$loc, "https://z/")
    expect_match(res$problems$message, detail, fixed = TRUE)
    expect_identical(res$problems$subject_ref, "a#archive-member:s.xml")
    expect_identical(member_field(res, "sparse-unreadable", "path"), "s.xml")
  }
  wrong <- "its sparse map does not match its content"
  for (format in sparse_formats) {
    try_map <- function(offset, size, real_size = 2 * n) {
      member <- sparse_member(format, "s.xml", offset, size, xml, real_size)
      expect_unread(member, wrong)
    }
    try_map(0, n - 1) # too little of the stored data
    try_map(0, n + 1) # too much
    try_map(n + 1, n) # past the end
    try_map(c(50, 0), c(n - 50, 50)) # out of order
    try_map(c(0, 49), c(50, n - 50)) # overlapping
    try_map(0, n, n - 1) # larger than the file
  }

  pax <- function(..., content = xml) {
    list(
      pax_header(path = "s.xml", ...),
      list(name = "p", content = content)
    )
  }
  size <- as.character(n)
  invalid <- "its sparse map is invalid"
  expect_unread(pax(GNU.sparse.map = paste0("0,", n)), "real size is missing")
  expect_unread(pax(GNU.sparse.size = "x", GNU.sparse.map = "0"), "real size")
  expect_unread(pax(GNU.sparse.size = size), "format is not supported")
  for (map in c("0", "0,x", "-1,5", "0,,5", "0,1e2")) {
    expect_unread(pax(GNU.sparse.size = size, GNU.sparse.map = map), "map")
  }
  expect_unread(
    pax(
      GNU.sparse.size = size,
      GNU.sparse.numbytes = size,
      GNU.sparse.offset = "0"
    ),
    invalid
  )
  v1 <- function(content, major = "1", minor = "0") {
    pax(
      GNU.sparse.major = major,
      GNU.sparse.minor = minor,
      GNU.sparse.realsize = size,
      content = content
    )
  }
  expect_unread(v1(xml, major = "2"), "format is not supported")
  expect_unread(v1(xml, minor = "1"), "format is not supported")
  for (map in c("", "x\n", "1\n0\n", "99999999999999999999\n0\n", "\n0\n")) {
    expect_unread(v1(map), invalid)
  }
  expect_unread(v1("1\n0\n5\n"), "its sparse map is truncated")

  # The last of several records counts, as for `path`.
  twice <- pax(GNU.sparse.size = size, GNU.sparse.map = "0,1")
  last <- pax_record("GNU.sparse.map", paste0("0,", n))
  twice[[1L]]$content <- c(twice[[1L]]$content, last)
  expect_identical(sparse_content(sparse_archive(twice)), xml)

  # GNU: an invalid octal field, and a header of another tar's layout.
  bytes <- gnu_sparse("s.xml", 0, n, xml, n)
  bad <- bytes
  bad[388L] <- as.raw(0xffL)
  expect_unread(bad, wrong)
  bad <- bytes
  bad[485L] <- charToRaw("9")
  expect_unread(bad, "real size")
  bad <- bytes
  bad[258:265] <- c(charToRaw("ustar"), as.raw(0L), charToRaw("00"))
  expect_unread(bad, "real size")
})

test_that("sparse maps stay within the bounds for extended headers (#58)", {
  # Both kinds of map outside a PAX header share one ceiling.
  budget <- archive_sparse_budget(raw(0L), archive_limits())
  expect_identical(budget$map_bytes, tar_max_extended_bytes)
  budget$map_bytes <- 1000
  lines <- charToRaw("1\n0\n5\n")
  content <- c(pad_block(lines), charToRaw("https"))
  sparse <- list(
    major = charToRaw("1"),
    minor = charToRaw("0"),
    realsize = charToRaw("5")
  )
  expect_identical(
    tar_sparse_expand(sparse, content, budget),
    charToRaw("https")
  )
  expect_identical(budget$map_bytes, 1000 - length(lines))
  gnu <- list(gnu = raw(96L), gnu_realsize = charToRaw("00000000000 "))
  tar_sparse_expand(gnu, NULL, budget)
  expect_identical(budget$map_bytes, 1000 - length(lines) - 96)
  budget$map_bytes <- 5
  for (x in list(sparse, gnu)) {
    expect_error(
      tar_sparse_expand(x, content, budget),
      "too large",
      class = "sitemapr_sparse_error"
    )
  }

  # A longer chain of map blocks is passed over, not kept.
  chain <- 2 * tar_max_extended_bytes / 512 + 10
  block <- raw(512L)
  block[505L] <- as.raw(1L)
  h <- gnu_sparse("s.xml", 0, 5, charToRaw("https"), 5)[1:512]
  h[483L] <- as.raw(1L)
  entry <- tar_read_entries(
    c(h, rep(block, chain), raw(512L), pad_block(charToRaw("https")))
  )[[1L]]
  expect_identical(entry$content, charToRaw("https"))
  expect_lt(length(entry$sparse$gnu), 2 * tar_max_extended_bytes)
  expect_error(
    tar_sparse_expand(
      entry$sparse,
      entry$content,
      archive_sparse_budget(raw(0L), archive_limits())
    ),
    "too large",
    class = "sitemapr_sparse_error"
  )

  # A map block that is announced but missing: the entries after it are lost.
  expect_error(
    tar_read_entries(h),
    "sparse map is truncated",
    class = "sitemapr_malformed_archive"
  )
})

test_that("validation reports a sparse member it could not read (#58)", {
  xml <- charToRaw(urlset_xml("https://b/"))
  good <- list(name = "good.xml", content = urlset_xml("https://a/"))
  read <- pax_sparse("1.0", "s.xml", 0, length(xml), xml, length(xml))
  expect_setequal(encoding_states(sparse_archive(good, read)), "passed")

  bad <- pax_sparse("1.0", "s.xml", 0, 1, xml, length(xml))
  path <- sparse_archive(good, bad)
  expect_setequal(encoding_states(path), "partial")
  findings <- validate_sitemap(path)
  finding <- findings[findings$code == "UNSUPPORTED_FORMAT", ]
  expect_match(finding$subject_ref, "#archive-member:s.xml", fixed = TRUE)
  expect_match(finding$message, "Sparse member s.xml could not be read")
})

# ---- per-member content dispatch ---------------------------------------------

test_that("an empty member is skipped", {
  doc <- archive_open_member(NULL, "empty.xml")
  expect_identical(archive_doc_skip_reason(doc), "empty member")
})

test_that("a sitemap index member is skipped, not expanded", {
  idx <- paste0(
    '<sitemapindex xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">',
    "<sitemap><loc>https://a/s.xml</loc></sitemap>",
    "</sitemapindex>"
  )
  doc <- archive_open_member(charToRaw(idx), "idx.xml")
  expect_identical(
    archive_doc_skip_reason(doc),
    "sitemap index inside archive is not expanded"
  )
})

test_that("a non-sitemap XML member is skipped", {
  doc <- archive_open_member(charToRaw("<foo>bar</foo>"), "x.xml")
  expect_identical(
    archive_doc_skip_reason(doc),
    "non-sitemap XML content"
  )
})

test_that("a .txt member with non-text content is skipped", {
  doc <- archive_open_member(as.raw(c(0x00L, 0x01L, 0x02L, 0x03L)), "x.txt")
  expect_identical(
    archive_doc_skip_reason(doc),
    "non-text content in .txt member"
  )
})

# ---- a member that is not well-formed XML (SITE-losarcuj) --------------------

nwf_member_archive <- function(path) {
  write_tar_gz(
    list(
      list(name = "bad.xml", content = "<urlset><oops"),
      list(name = "good.xml", content = urlset_xml("https://g/1"))
    ),
    path
  )
}

expect_nwf_member_problem <- function(problems, ref) {
  row <- problems[problems$subject_ref == ref, ]
  expect_identical(nrow(row), 1L)
  expect_identical(row$severity, "warning")
  expect_identical(row$category, "classification")
  expect_match(row$message, "could not be parsed as XML: ", fixed = TRUE)
  expect_match(row$message, "; skipped.", fixed = TRUE)
}

test_that("a not-well-formed XML member is skipped; the others still parse", {
  path <- withr::local_tempfile(fileext = ".tar.gz")
  nwf_member_archive(path)
  res <- read_archive(path, source_ref = "arc")
  expect_identical(res$rows$loc, "https://g/1")
  expect_identical(res$rows$source_sitemap, "arc#archive-member:good.xml")
  expect_identical(nrow(res$problems), 1L)
  expect_nwf_member_problem(res$problems, "arc#archive-member:bad.xml")
  # The member and the parser's detail are carried as data, not in the message.
  nwf <- res$members[[1L]]
  expect_identical(nwf$outcome, "not-well-formed")
  expect_identical(nwf$path, "bad.xml")
  expect_identical(
    res$problems$message,
    sprintf(
      "Member bad.xml could not be parsed as XML: %s; skipped.",
      nwf$detail
    )
  )
})

test_that("only a parse failure is recorded as not well-formed", {
  path <- withr::local_tempfile(fileext = ".tar.gz")
  write_tar_gz(
    list(
      list(name = "could not be parsed as XML: x.md", content = "# notes"),
      list(name = "../evil.xml", content = urlset_xml("https://e/1")),
      list(name = "good.xml", content = urlset_xml("https://g/1"))
    ),
    path
  )
  res <- read_archive(path, source_ref = "arc")
  expect_identical(nrow(res$problems), 2L)
  expect_identical(member_outcomes(res), c("skipped", "unsafe-name", "read"))
})

test_that("read_sitemap() keeps the good rows and does not raise", {
  path <- withr::local_tempfile(fileext = ".tar.gz")
  nwf_member_archive(path)
  out <- read_sitemap(path)
  expect_identical(out$loc, "https://g/1")
  expect_nwf_member_problem(
    attr(out, "problems"),
    paste0(path, "#archive-member:bad.xml")
  )
})

test_that("a broken inner .gz member is skipped under its own name", {
  path <- withr::local_tempfile(fileext = ".tar.gz")
  write_tar_gz(
    list(
      list(name = "bad.xml.gz", content = gz_bytes("<urlset><oops")),
      list(name = "good.xml", content = urlset_xml("https://g/1"))
    ),
    path
  )
  res <- read_archive(path, source_ref = "arc")
  expect_identical(res$rows$loc, "https://g/1")
  expect_nwf_member_problem(res$problems, "arc#archive-member:bad.xml.gz")
})

test_that("an archive whose only sitemap member is broken yields zero rows", {
  path <- withr::local_tempfile(fileext = ".tar.gz")
  write_tar_gz(list(list(name = "bad.xml", content = "<urlset><oops")), path)
  res <- read_archive(path, source_ref = "arc")
  expect_identical(nrow(res$rows), 0L)
  expect_nwf_member_problem(res$problems, "arc#archive-member:bad.xml")
})

test_that("two broken members give two problems", {
  path <- withr::local_tempfile(fileext = ".tar.gz")
  write_tar_gz(
    list(
      list(name = "a.xml", content = "<urlset><oops"),
      list(name = "b.xml", content = "<urlset><url></urlset>")
    ),
    path
  )
  res <- read_archive(path, source_ref = "arc")
  expect_identical(nrow(res$problems), 2L)
  expect_nwf_member_problem(res$problems, "arc#archive-member:a.xml")
  expect_nwf_member_problem(res$problems, "arc#archive-member:b.xml")
})

test_that("a member with invalid UTF-8 or a NUL takes the same path", {
  bad_utf8 <- c(
    charToRaw('<urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">'),
    charToRaw("<url><loc>https://a/"),
    as.raw(c(0xffL, 0xfeL)),
    charToRaw("</loc></url></urlset>")
  )
  nul <- c(
    charToRaw('<urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">'),
    charToRaw("<url><loc>https://a/"),
    as.raw(0x00L),
    charToRaw("</loc></url></urlset>")
  )
  path <- withr::local_tempfile(fileext = ".tar.gz")
  write_tar_gz(
    list(
      list(name = "utf8.xml", content = bad_utf8),
      list(name = "nul.xml", content = nul),
      list(name = "good.xml", content = urlset_xml("https://g/1"))
    ),
    path
  )
  res <- read_archive(path, source_ref = "arc")
  expect_identical(res$rows$loc, "https://g/1")
  expect_nwf_member_problem(res$problems, "arc#archive-member:utf8.xml")
  expect_nwf_member_problem(res$problems, "arc#archive-member:nul.xml")
})

# ---- a member name that is not valid UTF-8 -----------------------------------

test_that("a member whose name is not valid UTF-8 is rejected on its own", {
  # "b\xe4d.xml": a Latin-1 a-umlaut, which is not valid UTF-8.
  bad <- rawToChar(as.raw(c(0x62, 0xe4, 0x64, 0x2e, 0x78, 0x6d, 0x6c)))
  path <- withr::local_tempfile(fileext = ".tar.gz")
  write_tar_gz(
    list(
      list(name = bad, content = urlset_xml("https://b/1")),
      list(name = "good.xml", content = urlset_xml("https://g/1"))
    ),
    path
  )
  res <- read_archive(path, source_ref = "arc")
  expect_identical(res$rows$loc, "https://g/1")
  expect_identical(nrow(res$problems), 1L)
  # The name is written with its bytes percent-encoded, never raw.
  expect_identical(res$problems$subject_ref, "arc#archive-member:b%E4d.xml")
  expect_identical(res$problems$severity, "warning")
  expect_identical(res$problems$category, "classification")
  expect_identical(
    res$problems$message,
    "Rejected archive member b%E4d.xml: its name is not valid UTF-8."
  )
  expect_identical(member_outcomes(res), c("undecodable-name", "read"))
  expect_identical(res$members[[1L]]$ref, "b%E4d.xml")

  out <- read_sitemap(path)
  expect_identical(out$loc, "https://g/1")
  expect_identical(
    attr(out, "problems")$subject_ref,
    paste0(path, "#archive-member:b%E4d.xml")
  )
})

test_that("an archive whose only members are skipped yields zero rows", {
  path <- withr::local_tempfile(fileext = ".tar.gz")
  write_tar_gz(
    list(list(name = "notes.md", content = "just some notes")),
    path
  )
  res <- read_archive(path, source_ref = "arc")
  expect_identical(nrow(res$rows), 0L)
  expect_identical(nrow(res$problems), 1L)
})

# ---- one record per member (#66) ---------------------------------------------

test_that("every outcome of a member has a rule, and no other has one", {
  expect_identical(archive_outcome_rules$outcome, archive_outcomes)
  expect_error(archive_member("unknown", "a.xml", "a.xml"))
  codes <- archive_outcome_rules$code
  registry <- findings_registry()
  expect_true(all(codes[!is.na(codes)] %in% registry$code))
})

test_that("each member has one record, in archive order", {
  path <- withr::local_tempfile(fileext = ".tar.gz")
  xml <- urlset_xml("https://a/1", "")
  write_tar_gz(
    list(
      list(name = "a.xml", content = xml),
      list(name = "b c.xml.gz", content = gz_bytes(xml)),
      list(name = "t.txt", content = "https://a/2\n"),
      list(name = "bad.xml", content = "<urlset><oops"),
      list(name = "README.md", content = "# x"),
      list(name = "../up.xml", content = xml)
    ),
    path
  )
  members <- read_archive(path, source_ref = "arc")$members
  field <- function(name) lapply(members, `[[`, name)
  expect_identical(
    unlist(field("outcome")),
    c("read", "read", "read", "not-well-formed", "skipped", "unsafe-name")
  )
  expect_identical(members[[2L]]$ref, "b%20c.xml.gz")
  # The size is that of the document, not of its gzip stream.
  expect_identical(
    field("size"),
    list(
      as.numeric(nchar(xml)),
      as.numeric(nchar(xml)),
      12,
      13,
      3,
      NULL
    )
  )
  expect_identical(unlist(field("kind")), c("urlset", "urlset", "text"))
  expect_identical(unlist(field("has_entries")), c(TRUE, TRUE, TRUE))
  expect_identical(NROW(members[[1L]]$missing_locs), 1L)
  # The rows are the result's, not kept a second time.
  expect_true(all(vapply(field("rows"), is.null, NA)))
})
