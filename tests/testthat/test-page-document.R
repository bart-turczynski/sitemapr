# How the page checks read a page: which elements it has, in which encoding, and
# what an address on it leads to (R/page-document.R, #159).

skip_on_cran()

pd_art <- function(
  html,
  url = "https://a.test/p",
  type = "text/html; charset=UTF-8",
  link = NULL
) {
  page_fetch_artifact(
    requested_url = url,
    final_url = url,
    hops = list(list(url = url, status = 200L, location = NA_character_)),
    terminal_headers = c(
      if (!is.null(type)) list("Content-Type" = type),
      if (!is.null(link)) list(Link = link)
    ),
    body = if (is.raw(html)) html else charToRaw(enc2utf8(html)),
    outcome = "usable_body",
    request_user_agent = "inspector/test"
  )
}

pd_run <- function(art, loc = art$requested_url) {
  entry <- list(fetch_url = loc, advertised = loc, artifact = art)
  structure(
    list(artifacts = stats::setNames(list(entry), loc), coverage = list()),
    class = "page_inspection_run"
  )
}

pd_canonical <- function(...) {
  links <- sprintf("<link rel=\"canonical\" href=\"%s\">", c(...))
  paste0("<html><head>", paste(links, collapse = ""), "</head></html>")
}

pd_codes <- function(html, ...) {
  page_canonical_findings(pd_run(pd_art(html, ...)))$code
}

pd_hreflang <- function(page, sitemap) {
  html <- sprintf(
    "<head><link rel=\"alternate\" hreflang=\"de\" href=\"%s\"></head>",
    page
  )
  loc <- "https://a.test/p"
  alt <- structure(list(), rel = "alternate", hreflang = "de", href = sitemap)
  subjects <- list(
    loc = loc,
    base = sitemap_subject_ref(loc),
    alt = list(list(alt))
  )
  page_hreflang_findings(pd_run(pd_art(html)), subjects)
}

test_that("canonical links for one address are one canonical", {
  root <- "https://a.test/"
  mismatch <- "PAGE_CANONICAL_MISMATCH"
  same <- list(
    pd_codes(pd_canonical("https://a.test", root), url = root),
    pd_codes(pd_canonical("https://A.test/p", "https://a.test/p")),
    pd_codes(
      pd_canonical("https://a.test/p"),
      link = "<https://a.test/p#top>; rel=\"canonical\""
    ),
    pd_codes(
      "<html></html>",
      link = c(
        "<https://a.test/p>; rel=\"canonical\"",
        "<https://a.test:443/p>; rel=\"canonical\""
      )
    )
  )
  expect_identical(same, rep(list(character(0)), 4L))
  # Two that are the same address, but not the page's.
  expect_identical(
    pd_codes(pd_canonical("https://A.test/q", "https://a.test/q")),
    mismatch
  )
  expect_identical(
    pd_codes(pd_canonical("https://a.test/p", "https://a.test/q")),
    mismatch
  )
  expect_identical(
    pd_codes(
      pd_canonical("https://a.test/p"),
      link = "<https://a.test/q>; rel=\"canonical\""
    ),
    mismatch
  )
})

test_that("a canonical with characters to escape is read as a browser does", {
  cafe <- pd_canonical("https://a.test/caf\u00e9")
  expect_identical(
    pd_codes(cafe, url = "https://a.test/caf%C3%A9"),
    character(0)
  )
  expect_identical(pd_codes(cafe), "PAGE_CANONICAL_MISMATCH")
  same <- c(
    "/a b" = "https://a.test/a%20b",
    "/a|b" = "https://a.test/a|b",
    "/s?f[0]=1" = "https://a.test/s?f[0]=1",
    "/{x}" = "https://a.test/%7Bx%7D",
    "/100%" = "https://a.test/100%"
  )
  # Not in c() above: R's parser changes a name to the locale's encoding, and
  # the C locale has no such letter.
  same[["https://b\u00fccher.test/"]] <- "https://xn--bcher-kva.test/"
  for (href in names(same)) {
    codes <- pd_codes(pd_canonical(href), url = same[[href]])
    codes <- setdiff(codes, "PAGE_CANONICAL_RELATIVE")
    expect_identical(codes, character(0), label = href)
  }
  based <- paste0(
    "<head><base href=\"https://a.test/\u00fc/x/\">",
    "<link rel=\"canonical\" href=\"../p\"></head>"
  )
  expect_identical(
    pd_codes(based, url = "https://a.test/%C3%BC/p"),
    "PAGE_CANONICAL_RELATIVE"
  )
})

test_that("a canonical whose address cannot be read is reported as that", {
  html <- pd_canonical("https://a b/")
  alone <- page_canonical_findings(pd_run(pd_art(html)))
  expect_identical(alone$code, "PAGE_CANONICAL_MISSING")
  expect_match(alone$message, "cannot be read: https://a b/.", fixed = TRUE)
  html <- pd_canonical("https://a.test/p", "https://a b/")
  beside <- page_canonical_findings(pd_run(pd_art(html)))
  expect_identical(beside$code, "PAGE_CANONICAL_MISMATCH")
  expect_match(beside$message, "cannot be read: https://a b/.", fixed = TRUE)
  html <- pd_canonical("https://a.test/q", "https://a b/")
  other <- page_canonical_findings(pd_run(pd_art(html)))
  expect_match(other$message, "canonical: https://a.test/q.", fixed = TRUE)
})

test_that("a canonical shows no login", {
  found <- function(href) {
    out <- page_canonical_findings(pd_run(pd_art(pd_canonical(href))))
    expect_gt(nrow(out), 0L)
    out
  }
  shown <- c(
    "https://user:secret@a b/" = "https://redacted:@a b/",
    "https://user:secret@b.test/x" = "https://redacted:@b.test/x",
    "//user:secret@b.test/x" = "https://redacted:@b.test/x",
    "ftp://user:secret@b.test/x" = "ftp://redacted:@b.test/x"
  )
  for (href in names(shown)) {
    out <- found(href)
    expect_match(out$message[[1L]], shown[[href]], fixed = TRUE)
    expect_no_match(paste(format(as.list(out)), collapse = " "), "secret")
    expect_no_match(paste(unlist(out$context), collapse = " "), "secret")
  }
  link <- "<ftp://user:secret@b.test/x>; rel=\"canonical\""
  out <- page_canonical_findings(pd_run(pd_art("<html></html>", link = link)))
  expect_match(out$message, "ftp://redacted:@b.test/x", fixed = TRUE)
  expect_no_match(paste(unlist(out$context), collapse = " "), "secret")
  out <- found("https://user:se#cret@b.test/x")
  expect_no_match(paste(unlist(out$context), collapse = " "), "cret")
  # It is hidden, and not left out of the comparison.
  url <- "https://a.test/user:foo@b.test/x"
  expect_identical(pd_codes(pd_canonical(url), url = url), character(0))
  # An "@" is not always one.
  expect_match(found("/@name/x")$message[[1L]], "/@name/x", fixed = TRUE)
  out <- found("team@2.0/x")
  expect_match(out$message, "team@2.0/x", fixed = TRUE)
  mail <- found("mailto:me@b.test")$message[[1L]]
  expect_match(mail, "mailto:me@b.test", fixed = TRUE)
})

test_that("a hreflang mismatch shows no login", {
  for (site in c("https://user:secret@a b/", "https://secret@b.test/")) {
    out <- pd_hreflang(site, "https://a.test/de")
    expect_identical(out$code, "PAGE_HREFLANG_MISMATCH")
    sets <- unlist(out$context)
    expect_no_match(paste(sets, collapse = " "), "secret")
    expect_match(sets, "de\thttps://redacted:@", fixed = TRUE, all = FALSE)
    expect_true("de\thttps://a.test/de" %in% sets)
  }
})

test_that("a base that a page cannot have counts for nothing", {
  for (base in c("data:text/html,test", "javascript:void(0)")) {
    html <- paste0(
      sprintf("<head><base href=\"%s\">", base),
      "<link rel=\"canonical\" href=\"/p\"></head>"
    )
    expect_identical(pd_codes(html), "PAGE_CANONICAL_RELATIVE", label = base)
  }
})

test_that("hreflang links are compared by address, whatever their spelling", {
  site <- "https://a.test/"
  mismatch <- "PAGE_HREFLANG_MISMATCH"
  differ <- function(page, sitemap) {
    pd_hreflang(paste0(site, page), paste0(site, sitemap))$code
  }
  expect_identical(differ("caf\u00e9", "caf%C3%A9"), character(0))
  expect_identical(differ("caf\u00e9-1", "caf\u00e9-2"), mismatch)
  expect_identical(pd_hreflang("https://a b/", site)$code, mismatch)
  expect_identical(
    pd_hreflang("https://a b/", "https://a b/")$code,
    character(0)
  )
})

test_that("a tag that is only shown on a page is none of its elements", {
  tags <- paste0(
    "<meta name=\"robots\" content=\"noindex\">",
    "<link rel=\"canonical\" href=\"https://a.test/sample\">",
    "<base href=\"https://b.test/\">"
  )
  codes <- function(html, type = "text/html") {
    run <- pd_run(pd_art(html, type = type))
    c(page_noindex_findings(run)$code, page_canonical_findings(run)$code)
  }
  for (tag in c("textarea", "template", "title", "xmp")) {
    body <- sprintf("<body><p>a</p><%s>%s</%s></body>", tag, tags, tag)
    expect_identical(codes(body), "PAGE_CANONICAL_MISSING", label = tag)
  }
  for (type in c("text/plain", "application/json; x=a.html", "text/css")) {
    expect_identical(codes(tags, type), character(0), label = type)
  }
  real <- c("PAGE_META_ROBOTS_NOINDEX", "PAGE_CANONICAL_MISMATCH")
  head <- sprintf("<html><head>%s</head><body>a</body></html>", tags)
  body <- sprintf("<html><body><p>a</p>%s</body></html>", tags)
  for (html in c(head, body)) {
    for (type in c("text/html", "application/xhtml+xml")) {
      expect_identical(codes(html, type), real, label = type)
    }
  }
})

test_that("a page is read in the encoding that it is served in", {
  html <- pd_canonical("https://a.test/caf\u00e9")
  latin <- iconv(html, "UTF-8", "ISO-8859-1", toRaw = TRUE)[[1L]]
  meta <- function(charset) charToRaw(sprintf("<meta charset=%s>", charset))
  url <- "https://a.test/caf%C3%A9"
  read <- function(body, type = "text/html") {
    identical(pd_codes(body, url = url, type = type), character(0))
  }
  # Only the parameter counts, not a text in another one.
  odd <- "text/html; charset=UTF-8; foo=\";charset=UTF-16LE\""
  expect_true(read(html, odd))
  odd <- "text/html; foo=\"a;charset=UTF-16LE\"; charset=utf-8"
  expect_true(read(html, odd))
  odd <- "text/html; foo=\"a\\\";charset=UTF-16LE\"; charset=UTF-8"
  expect_true(read(html, odd))
  # Latin-1 means windows-1252 on the web.
  euro <- function(type) {
    href <- charToRaw("<link rel=canonical href=https://a.test/")
    body <- c(href, as.raw(0x80), charToRaw(">"))
    pd_codes(body, url = "https://a.test/%E2%82%AC", type = type)
  }
  for (charset in c("iso-8859-1", "ISO-8859-1", "windows-1252", "us-ascii")) {
    type <- paste0("text/html; charset=", charset)
    expect_identical(euro(type), character(0), label = charset)
  }
  comment <- charToRaw("<!-- <meta charset=iso-8859-1> -->")
  expect_true(read(c(comment, meta("utf-8"), charToRaw(html))))
  # The header counts before the page's own word.
  expect_true(read(latin, "text/html; charset=iso-8859-1"))
  expect_true(read(c(meta("utf-8"), latin), "text/html;charset=\"ISO-8859-1\""))
  expect_true(read(html, "text/html; x=y; charset=utf-8"))
  expect_true(read(c(meta("iso-8859-1"), latin)))
  expect_true(read(c(meta("utf-8"), charToRaw(html))))
  # A byte-order mark counts most, and without any word UTF-8 is recognized.
  marked <- c(as.raw(c(0xef, 0xbb, 0xbf)), charToRaw(html))
  expect_true(read(marked, "text/html; charset=iso-8859-1"))
  expect_true(read(html))
  expect_true(read(html, NULL))
  # Cut off within a character.
  expect_true(read(c(charToRaw(html), as.raw(0xc3))))
  # A page can name an encoding that it is not in, or that nobody can use.
  for (name in c("utf-16", "x-sjis", "utf8mb4", "\"utf-8;\"", "nonsense")) {
    ascii <- c(meta(name), charToRaw(pd_canonical("https://a.test/q")))
    codes <- pd_codes(ascii, url = "https://a.test/q", type = "text/html")
    expect_identical(codes, character(0), label = name)
  }
  expect_true(read(html, "text/html; charset=utf-8, text/html"))
  expect_true(read(html, "text/html; charset=nonsense"))
  about <- "<meta name=description content='All about charset'>"
  expect_true(read(paste0(about, html)))
  # A name that nobody knows is no reason to read nothing.
  codes <- pd_codes(html, url = url, type = "text/html; charset=nonsense")
  expect_false("PAGE_CANONICAL_MISSING" %in% codes)
})
