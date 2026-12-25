base <- "https://example.com/sitemap.xml"

# An ASCII URL of exactly `bytes` bytes; R caps a variable name at 10,000.
oversize_url <- function(bytes) {
  paste0("https://example.org/", strrep("a", bytes - 20L))
}

# --- Text-sitemap rules (D.5) ----------------------------------------------

txt_codes <- function(text) validate_text_protocol(text, base)$code

test_that("a clean text sitemap produces no findings", {
  out <- validate_text_protocol(
    "https://example.com/a\nhttps://example.com/b",
    base
  )
  expect_s3_class(out, "tbl_df")
  expect_identical(nrow(out), 0L)
})

test_that("an empty document produces no findings", {
  expect_identical(nrow(validate_text_protocol("", base)), 0L)
})

test_that("LF, CRLF, and lone-CR all split lines", {
  for (sep in c("\n", "\r\n", "\r")) {
    text <- paste("https://example.com/a", "/relative", sep = sep)
    expect_identical(txt_codes(text), "PROTOCOL_URL_NOT_ABSOLUTE", info = sep)
  }
})

test_that("a relative line is PROTOCOL_URL_NOT_ABSOLUTE", {
  expect_identical(txt_codes("/page/one"), "PROTOCOL_URL_NOT_ABSOLUTE")
})

test_that("a non-http(s) scheme line is PROTOCOL_URL_NOT_ABSOLUTE", {
  expect_identical(
    txt_codes("ftp://example.com/x"),
    "PROTOCOL_URL_NOT_ABSOLUTE"
  )
})

test_that("an absolute line with no host is PROTOCOL_URL_NO_HOST", {
  expect_identical(txt_codes("http://"), "PROTOCOL_URL_NO_HOST")
})

test_that("a >2048-char URL is PROTOCOL_TEXT_URL_TOO_LONG (warning)", {
  long <- paste0("https://example.com/", strrep("a", 2048L))
  out <- validate_text_protocol(long, base)
  expect_identical(out$code, "PROTOCOL_TEXT_URL_TOO_LONG")
  expect_identical(out$severity, "warning")
})

test_that("the 2048-char boundary matches the XML rule (must be < 2048)", {
  # sitemaps.org: URLs must be *less than* 2048 chars, so 2048 is flagged and
  # 2047 passes (mirrors validate_loc_urls()' `>= 2048L`).
  at_limit <- paste0("https://example.com/", strrep("a", 2048L - 20L))
  expect_identical(nchar(at_limit), 2048L)
  expect_identical(txt_codes(at_limit), "PROTOCOL_TEXT_URL_TOO_LONG")

  under <- paste0("https://example.com/", strrep("a", 2047L - 20L))
  expect_identical(nchar(under), 2047L)
  expect_identical(nrow(validate_text_protocol(under, base)), 0L)
})

test_that("a blank line is a strict-only PROTOCOL_TEXT_BLANK_LINE info", {
  out <- validate_text_protocol(
    "https://example.com/a\n\nhttps://example.com/b",
    base
  )
  expect_identical(out$code, "PROTOCOL_TEXT_BLANK_LINE")
  expect_identical(out$severity, "info")
  expect_true(out$is_strict_only)
})

test_that("a whitespace-only line is also a blank line", {
  out <- validate_text_protocol("   \t  ", base)
  expect_identical(out$code, "PROTOCOL_TEXT_BLANK_LINE")
})

test_that("blank-line findings carry the 1-based line number", {
  out <- validate_text_protocol(
    "https://example.com/a\n\n\nhttps://example.com/b",
    base
  )
  lines <- vapply(out$evidence, function(e) e$line, integer(1))
  expect_identical(sort(lines), c(2L, 3L))
})

test_that("text findings are scoped to the line via #line:<n>", {
  out <- validate_text_protocol("/relative", base)
  expect_identical(out$subject_ref, paste0(base, "#line:1"))
  expect_identical(out$subject_type, "entry")
})

test_that("the too-long excerpt is clamped to 200 chars", {
  long <- paste0("https://example.com/", strrep("a", 4000L))
  out <- validate_text_protocol(long, base)
  expect_identical(nchar(out$evidence[[1]]$excerpt), 200L)
})

test_that("surrounding whitespace is trimmed before URL checks", {
  expect_identical(
    nrow(validate_text_protocol("  https://example.com/a  ", base)),
    0L
  )
})

test_that("multiple lines yield one finding each, in line order", {
  out <- validate_text_protocol(
    paste("/rel", "https://example.com/ok", "ftp://h/x", sep = "\n"),
    base
  )
  expect_identical(
    out$code,
    c("PROTOCOL_URL_NOT_ABSOLUTE", "PROTOCOL_URL_NOT_ABSOLUTE")
  )
})

test_that("raw bytes are accepted as input", {
  out <- validate_text_protocol(charToRaw("/relative"), base)
  expect_identical(out$code, "PROTOCOL_URL_NOT_ABSOLUTE")
})

test_that("a missing subject_ref yields a fragment-only ref", {
  out <- validate_text_protocol("/relative")
  expect_identical(out$subject_ref, "#line:1")
})

test_that("text validation is deterministic across repeated calls", {
  text <- "https://example.com/a\n\n/rel\nhttp://"
  call <- function() validate_text_protocol(text, base)
  expect_identical(call(), call())
})

# --- Text: duplicate lines (shares PROTOCOL_DUPLICATE_LOC) -----------------

test_that("a repeated line is an info PROTOCOL_DUPLICATE_LOC", {
  out <- validate_text_protocol(
    paste(
      "https://example.com/a",
      "https://example.com/b",
      "https://example.com/a",
      sep = "\n"
    ),
    base
  )
  expect_identical(out$code, "PROTOCOL_DUPLICATE_LOC")
  expect_identical(out$severity, "info")
  expect_identical(out$subject_ref, paste0(base, "#line:3"))
  expect_identical(out$message, "Line 3: URL is byte-identical to line 1.")
})

test_that("the duplicate finding names the first line, not the previous one", {
  out <- validate_text_protocol(
    strrep("https://example.com/a\n", 3L),
    base
  )
  expect_identical(nrow(out), 2L)
  expect_identical(
    out$message,
    c(
      "Line 2: URL is byte-identical to line 1.",
      "Line 3: URL is byte-identical to line 1."
    )
  )
})

test_that("blank lines do not shift the duplicate's line number", {
  out <- validate_text_protocol(
    "https://example.com/a\n\nhttps://example.com/a",
    base
  )
  dup <- out[out$code == "PROTOCOL_DUPLICATE_LOC", ]
  expect_identical(dup$evidence[[1]]$line, 3L)
})

test_that("lines differing only after trimming still count as duplicates", {
  # The parser trims each line, so the trimmed form is what becomes a row.
  out <- validate_text_protocol(
    "  https://example.com/a\nhttps://example.com/a  ",
    base
  )
  expect_identical(out$code, "PROTOCOL_DUPLICATE_LOC")
})

test_that("a case-only difference in the path makes another URL", {
  out <- validate_text_protocol(
    "https://example.com/a\nhttps://example.com/A",
    base
  )
  expect_identical(nrow(out), 0L)
})

test_that("repeated non-absolute lines are not duplicate findings", {
  out <- validate_text_protocol("/rel\n/rel", base)
  expect_identical(
    out$code,
    c("PROTOCOL_URL_NOT_ABSOLUTE", "PROTOCOL_URL_NOT_ABSOLUTE")
  )
})

test_that("text repeats name the first line across CR and CRLF endings", {
  a <- "https://example.com/a"
  b <- "https://EXAMPLE.com/a"
  out <- validate_text_protocol(
    paste0(
      c(a, "", "http://", a, "http://", "/rel", "/rel", b),
      c("\r", "\r\n", "\r", "\n", "\r\n", "\r", "\r", "\r\n"),
      collapse = ""
    ),
    base
  )
  dup <- out[out$code == "PROTOCOL_DUPLICATE_LOC", ]
  expect_identical(dup$subject_ref, paste0(base, "#line:4"))
  expect_identical(dup$message, "Line 4: URL is byte-identical to line 1.")
  # The host in capitals is the same one.
  same <- out[out$code == "PROTOCOL_URL_EQUIVALENT", ]
  expect_identical(same$subject_ref, paste0(base, "#line:8"))
  expect_identical(
    same$message,
    paste(
      "Line 8: URL likely resolves to the same URL as line 1:",
      "'https://example.com/a'."
    )
  )
})

test_that("a text repeat names its first holder's line past skipped lines", {
  out <- validate_text_protocol(
    "\n/rel\nhttps://example.org/a\nhttps://example.org/a\n",
    base
  )
  dup <- out[out$code == "PROTOCOL_DUPLICATE_LOC", ]
  expect_identical(dup$subject_ref, paste0(base, "#line:4"))
  expect_identical(dup$message, "Line 4: URL is byte-identical to line 3.")
})

test_that("repeated host-less lines are not duplicate findings", {
  out <- validate_text_protocol("http://\nhttp://", base)
  expect_identical(
    out$code,
    c("PROTOCOL_URL_NO_HOST", "PROTOCOL_URL_NO_HOST")
  )
})

# --- Text: URL count cap (shares PROTOCOL_URL_COUNT_EXCEEDED) --------------

txt_urls <- function(n) {
  paste(sprintf("https://example.com/p%d", seq_len(n)), collapse = "\n")
}

test_that("too many text URL lines produce PROTOCOL_URL_COUNT_EXCEEDED", {
  out <- validate_text_protocol(
    txt_urls(3L),
    base,
    limits = protocol_limits(max_url_count = 2L)
  )
  expect_identical(out$code, "PROTOCOL_URL_COUNT_EXCEEDED")
  expect_identical(out$severity, "error")
  expect_identical(out$subject_type, "document")
  expect_identical(out$subject_ref, base)
  expect_identical(
    out$message,
    "Sitemap has 3 URL entries; the protocol limit is 2."
  )
})

test_that("a text URL count at the limit does not fire", {
  out <- validate_text_protocol(
    txt_urls(2L),
    base,
    limits = protocol_limits(max_url_count = 2L)
  )
  expect_identical(nrow(out), 0L)
})

test_that("the count rule takes every URL line, blanks excluded", {
  # Malformed and repeated lines still occupy an entry (they become rows), but
  # blank lines do not.
  text <- paste("/rel", "", "https://example.com/a", "/rel", sep = "\n")
  out <- validate_text_protocol(
    text,
    base,
    limits = protocol_limits(max_url_count = 2L)
  )
  cnt <- out[out$code == "PROTOCOL_URL_COUNT_EXCEEDED", ]
  expect_identical(
    cnt$message,
    "Sitemap has 3 URL entries; the protocol limit is 2."
  )
})

test_that("the text count rule defaults to the 50000 protocol limit", {
  expect_identical(protocol_limits()$max_url_count, 50000L)
  expect_identical(nrow(validate_text_protocol(txt_urls(3L), base)), 0L)
})

test_that("a 10,001-byte text line is too long, then the rest is checked", {
  for (bytes in c(10000L, 10001L)) {
    out <- validate_text_protocol(
      paste0(oversize_url(bytes), "\r\nftp://example.org/x\r\n"),
      base
    )
    expect_identical(
      out$code,
      c("PROTOCOL_URL_NOT_ABSOLUTE", "PROTOCOL_TEXT_URL_TOO_LONG")
    )
    expect_identical(out$subject_ref, paste0(base, c("#line:2", "#line:1")))
  }
  long <- oversize_url(10001L)
  out <- validate_text_protocol(paste(long, "", long, sep = "\r"), base)
  dup <- out[out$code == "PROTOCOL_DUPLICATE_LOC", ]
  expect_identical(dup$message, "Line 3: URL is byte-identical to line 1.")
})

# --- Text: the address rules of an XML sitemap (#138) ----------------------

# Each breaks a rule of validate_loc_urls() that text sitemaps once skipped.
txt_addresses <- c(
  "https://other.test/a",
  "https://news.test/top",
  "https://news.test/maps/b#part",
  "https://news.test/maps/c d",
  "https://news.test/maps/%zz",
  "https://me@news.test/maps/e",
  "https://news.test/maps/\u017c",
  "https://NEWS.test/maps/f",
  "https://news.test/maps/f",
  "https://news.test/maps/f",
  "https://news.test:99999/maps/",
  "https:///maps/",
  "/maps/g",
  paste0("https://news.test/maps/", strrep("h", 1100L)),
  paste0("https://news.test/maps/", strrep("h", 2100L))
)

# The findings on addresses, with the number of the entry or line.
txt_found <- function(findings) {
  # A text file has no tags. Only an index gives it Yandex's limit for them.
  tag <- findings$code == "PROTOCOL_TAG_DATA_LIMIT_EXCEEDED"
  rows <- findings[findings$subject_type == "entry" & !tag, ]
  n <- as.integer(sub(".*#(entry|line):", "", rows$subject_ref))
  # The one code with a name of its own.
  code <- sub("_TEXT_URL_TOO_LONG", "_URL_TOO_LONG", rows$code, fixed = TRUE)
  at <- order(n, code)
  data.frame(n = n[at], code = code[at], severity = rows$severity[at])
}

test_that("a text sitemap has the same findings directly and in an index", {
  site <- "https://news.test/maps/"
  text <- paste(txt_addresses, collapse = "\n")
  entries <- gsub("&", "&amp;", txt_addresses, fixed = TRUE)
  bodies <- c(
    "s.txt" = text,
    "s.xml" = sprintf(
      "<urlset %s>%s</urlset>",
      op_ns,
      paste0("<url><loc>", entries, "</loc></url>", collapse = "")
    ),
    "index.xml" = sprintf(
      "<sitemapindex %s><sitemap><loc>%ss.txt</loc></sitemap></sitemapindex>",
      op_ns,
      site
    )
  )
  httr2::local_mocked_responses(function(req) {
    body <- bodies[[basename(req$url)]]
    httr2::response(200L, url = req$url, body = charToRaw(body))
  })
  for (ruleset in sitemap_rulesets()) {
    check <- function(name) {
      suppressWarnings(validate_sitemap_ruleset(paste0(site, name), ruleset))
    }
    direct <- check("s.txt")
    got <- txt_found(direct)
    expect_true(all(startsWith(
      direct$subject_ref[direct$subject_type == "entry"],
      paste0(site, "s.txt#line:")
    )))
    long <- found(direct, "PROTOCOL_TEXT_URL_TOO_LONG")$subject_ref
    expect_identical(long, paste0(site, "s.txt#line:", length(txt_addresses)))
    expect_identical(got, txt_found(check("s.xml")), label = ruleset)
    # The index itself is an entry list too, without a finding here.
    listed <- check("index.xml")
    listed <- listed[startsWith(listed$subject_ref, paste0(site, "s.txt")), ]
    expect_identical(got, txt_found(listed), label = ruleset)
    decoded <- "PROTOCOL_URL_DECODED_TOO_LONG" %in% got$code
    expect_identical(decoded, ruleset == "yandex")
  }
  expect_in(
    c(
      "PROTOCOL_URL_OUT_OF_SCOPE",
      "PROTOCOL_URL_INVALID_ESCAPE",
      "PROTOCOL_URL_NOT_ESCAPED",
      "PROTOCOL_URL_FRAGMENT",
      "PROTOCOL_URL_USERINFO",
      "PROTOCOL_URL_EQUIVALENT",
      "PROTOCOL_DUPLICATE_LOC"
    ),
    got$code
  )
})

test_that("an address rule names the line, and the words fit", {
  out <- validate_text_protocol(
    "\nhttps://example.com/a#b\nhttps://b.test/",
    base,
    sitemap_url = base
  )
  out <- out[out$code != "PROTOCOL_TEXT_BLANK_LINE", ]
  expect_identical(
    out$message[[1L]],
    paste(
      "Line 2: 'https://example.com/a#b' contains a fragment, which crawlers",
      "ignore."
    )
  )
  expect_match(out$message[[2L]], "^Line 3: 'https://b.test/' is outside")
  expect_match(out$remediation_hint[[2L]], "Search Console", fixed = TRUE)
  expect_identical(out$evidence[[2L]]$line, 3L)
  long <- paste0("https://example.com/", strrep("a", 1100L))
  out <- validate_text_protocol(long, base, rulesets = ruleset_specs("yandex"))
  expect_match(out$message, "^Line 1: URL decodes to 1120 characters;")
})
