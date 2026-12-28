base <- "https://example.com/sitemap.xml"
sm_url <- "https://example.com/sitemap.xml"

# --- D.3 hreflang token policy ---------------------------------------------

# Build one as_list()-shaped <xhtml:link>: an empty list carrying the supplied
# attributes (NULL = attribute absent), matching collect_extension()'s output.
mk_link <- function(rel = "alternate", hreflang = NULL, href = NULL) {
  x <- list()
  if (!is.null(rel)) {
    attr(x, "rel") <- rel
  }
  if (!is.null(hreflang)) {
    attr(x, "hreflang") <- hreflang
  }
  if (!is.null(href)) {
    attr(x, "href") <- href
  }
  x
}

# A single-row tibble whose `alternates` column holds the given list of links.
rows_with_alts <- function(links, loc = "https://example.com/a") {
  sitemap_rows(loc = loc, alternates = list(links))
}

# Codes for one entry's alternates set.
hreflang_codes <- function(links) {
  validate_hreflang(rows_with_alts(links), base)$code
}

# A clean alternate-language link.
alt <- function(hreflang, href = paste0("https://example.com/", hreflang)) {
  mk_link(hreflang = hreflang, href = href)
}

# --- token classifier ------------------------------------------------------

test_that("the accepted hreflang families classify as valid", {
  for (tok in c("en", "en-US", "en-Latn", "zh-Hans-CN", "x-default")) {
    expect_identical(classify_hreflang_token(tok), {
      if (identical(tok, "x-default")) "valid-xdefault" else "valid"
    })
  }
})

test_that("empty and arbitrary tokens are FORMAT_INVALID", {
  for (tok in c("", "english", "123", "e", "eng")) {
    expect_identical(
      classify_hreflang_token(tok),
      "HREFLANG_FORMAT_INVALID"
    )
  }
})

test_that("a language in capitals has the wrong case only (#153)", {
  for (tok in c("EN", "DE", "US")) {
    expect_identical(
      classify_hreflang_token(tok),
      "HREFLANG_NONSTANDARD_CASE"
    )
  }
  out <- validate_hreflang(
    rows_with_alts(list(alt("EN"), alt("x-default"))),
    base
  )
  expect_identical(out$code, "HREFLANG_NONSTANDARD_CASE")
  expect_identical(out$severity, "info")
  expect_match(
    out$message,
    "Two letters alone name a language, never a country.",
    fixed = TRUE
  )
  mixed <- hreflang_token_message("HREFLANG_NONSTANDARD_CASE", c("En", "EN-us"))
  expect_no_match(mixed, "Two letters", fixed = TRUE)
})

test_that("the regions Google ignores are a warning (#153)", {
  found <- function(...) {
    links <- c(lapply(c(...), alt), list(alt("x-default")))
    validate_hreflang(rows_with_alts(links), base)
  }
  out <- found("en-UK", "en-GB", "en-eu", "fr-Latn-UN", "uk", "eu", "uk-UA")
  expect_identical(unique(out$code), "HREFLANG_FORMAT_INVALID")
  expect_identical(unique(out$severity), "warning")
  expect_identical(out$subject_ref, paste0(base, "#entry:1:link:", c(1, 3, 4)))
  expect_match(
    out$message,
    "has a region that is not a country code in ISO 3166-1, so Google ignores",
    fixed = TRUE
  )
  gb <- "The code of the United Kingdom is GB."
  expect_identical(grepl(gb, out$message, fixed = TRUE), c(TRUE, FALSE, FALSE))
  # Other codes are not looked up: the help says so.
  expect_identical(nrow(found("jp", "cz", "xx-YY")), 0L)
})

test_that("a lowercase standalone 2-letter token passes as a lang", {
  expect_identical(classify_hreflang_token("us"), "valid")
})

test_that("a whitespace-padded token is FORMAT_INVALID", {
  expect_identical(classify_hreflang_token(" en"), "HREFLANG_FORMAT_INVALID")
  expect_identical(classify_hreflang_token("en "), "HREFLANG_FORMAT_INVALID")
})

test_that("underscore and bad separators are SEPARATOR_INVALID", {
  for (tok in c("en_US", "en--US", "-en", "en-", "en US")) {
    expect_identical(
      classify_hreflang_token(tok),
      "HREFLANG_SEPARATOR_INVALID"
    )
  }
})

test_that("off-convention casing is NONSTANDARD_CASE", {
  # A standalone language in capitals is covered above.
  tokens <- c("En", "en-us", "EN-US", "en-latn", "en-LATN-US", "X-DEFAULT")
  for (tok in tokens) {
    expect_identical(
      classify_hreflang_token(tok),
      "HREFLANG_NONSTANDARD_CASE"
    )
  }
})

test_that("malformed x-default near misses are XDEFAULT_INVALID", {
  for (tok in c("x_default", "X_Default", " x-default", "X-Default ")) {
    expect_identical(
      classify_hreflang_token(tok),
      "HREFLANG_XDEFAULT_INVALID"
    )
  }
})

test_that("multi-subtag tokens that fit no family are FORMAT_INVALID", {
  # Each exercises a distinct hreflang_roles() fall-through: a 2-part token
  # whose first subtag is not alpha2 ("xyz-US"); a 2-part token whose second
  # subtag is neither alpha2 nor alpha4 ("en-xyz"); a 3-part token that is not
  # lang-script-region ("en-US-XX", second subtag not alpha4).
  for (tok in c("xyz-US", "en-xyz", "en-US-XX")) {
    expect_identical(
      classify_hreflang_token(tok),
      "HREFLANG_FORMAT_INVALID"
    )
  }
})

# --- per-entry findings -----------------------------------------------------

test_that("a clean hreflang set with x-default produces no findings", {
  out <- validate_hreflang(
    rows_with_alts(list(alt("en"), alt("de"), alt("x-default"))),
    base
  )
  expect_identical(nrow(out), 0L)
})

test_that("an underscore-separated tag produces HREFLANG_FORMAT/SEPARATOR", {
  cc <- hreflang_codes(list(alt("en_US"), alt("x-default")))
  expect_true("HREFLANG_SEPARATOR_INVALID" %in% cc)
})

test_that("missing x-default with present alternates is flagged", {
  cc <- hreflang_codes(list(alt("en"), alt("de")))
  expect_true("HREFLANG_XDEFAULT_MISSING" %in% cc)
})

test_that("x-default present suppresses the missing finding", {
  cc <- hreflang_codes(list(alt("en"), alt("x-default")))
  expect_false("HREFLANG_XDEFAULT_MISSING" %in% cc)
})

test_that("a malformed x-default is not treated as missing", {
  cc <- hreflang_codes(list(alt("en"), alt("x_default")))
  expect_true("HREFLANG_XDEFAULT_INVALID" %in% cc)
  expect_false("HREFLANG_XDEFAULT_MISSING" %in% cc)
})

test_that("an x-default in capitals counts as one (#153)", {
  out <- validate_hreflang(
    rows_with_alts(list(alt("en"), alt("X-Default"))),
    base
  )
  expect_identical(out$code, "HREFLANG_NONSTANDARD_CASE")
  expect_identical(out$severity, "info")
  out <- validate_hreflang(
    rows_with_alts(list(alt("en"), alt("x-default"), alt("X-DEFAULT"))),
    base
  )
  expect_identical(
    out$code,
    c("HREFLANG_NONSTANDARD_CASE", "HREFLANG_XDEFAULT_INVALID")
  )
  expect_match(out$message[[2L]], "more than once", fixed = TRUE)
})

test_that("a duplicate hreflang token is flagged once, naming the first", {
  out <- validate_hreflang(
    rows_with_alts(list(alt("en"), alt("en"), alt("x-default"))),
    base
  )
  dup <- out[out$code == "HREFLANG_DUPLICATE", ]
  expect_identical(nrow(dup), 1L)
  expect_match(dup$message, "link 1")
})

test_that("hreflang duplicates compare the entire token past 10,000 bytes", {
  prefix <- strrep("a", 10000L)
  token <- paste0(prefix, "b")
  href <- "https://example.com/a"
  links <- list(
    alt("x-default"),
    alt(token, href),
    alt(paste0(prefix, "c"), href),
    alt(paste0(prefix, "B"), href),
    alt(token, href)
  )
  out <- validate_hreflang(rows_with_alts(links), base)
  expect_identical(sum(out$code == "HREFLANG_FORMAT_INVALID"), 4L)
  dup <- out[out$code == "HREFLANG_DUPLICATE", ]
  expect_identical(dup$subject_ref, paste0(base, "#entry:1:link:", 4:5))
  shown <- paste0(strrep("a", 200L), "...")
  expected <- paste0("hreflang '", shown, "' duplicates link 2 in this <url>.")
  expect_identical(dup$message, rep(expected, 2L))
  expect_identical(dup$evidence[[1]]$excerpt, substr(token, 1L, 500L))
})

test_that("duplicate clean x-default is XDEFAULT_INVALID, not DUPLICATE", {
  out <- validate_hreflang(
    rows_with_alts(list(alt("en"), alt("x-default"), alt("x-default"))),
    base
  )
  expect_identical(
    out$code[out$code != "HREFLANG_XDEFAULT_MISSING"],
    "HREFLANG_XDEFAULT_INVALID"
  )
  expect_false("HREFLANG_DUPLICATE" %in% out$code)
})

test_that("a missing required attribute is HREFLANG_LINK_ATTR_INVALID", {
  expect_true(
    "HREFLANG_LINK_ATTR_INVALID" %in%
      hreflang_codes(list(mk_link(hreflang = "en"))) # no href
  )
  expect_true(
    "HREFLANG_LINK_ATTR_INVALID" %in%
      hreflang_codes(list(mk_link(rel = NULL, hreflang = "en", href = "/x")))
  )
  expect_true(
    "HREFLANG_LINK_ATTR_INVALID" %in%
      hreflang_codes(list(mk_link(
        rel = "stylesheet",
        hreflang = "en",
        href = "https://e.com/x"
      )))
  )
})

test_that("an absent hreflang attribute is named in the LINK_ATTR message", {
  out <- validate_hreflang(
    rows_with_alts(list(mk_link(rel = "alternate", href = "https://e.com/x"))),
    base
  )
  inv <- out[out$code == "HREFLANG_LINK_ATTR_INVALID", ]
  expect_identical(nrow(inv), 1L)
  expect_match(inv$message, "hreflang is absent")
})

test_that("an hreflang address needs http(s) and a host (#153)", {
  hrefs <- c(
    "htps://a.test/2",
    "ftp://a.test/2",
    "https://",
    "https:/a.test/2",
    "https://a.test:99999/2",
    "mailto:a@a.test",
    # Fine, and a relative one has a code of its own.
    "https://a.test/2",
    "HTTP://A.test:8080/2",
    " https://a.test/2 ",
    "https://192.0.2.1/2",
    "https://b\u00fccher.test/2",
    "/2",
    "//a.test/2"
  )
  rows <- sitemap_rows(
    loc = paste0("https://a.test/", seq_along(hrefs)),
    alternates = lapply(hrefs, function(href) {
      list(mk_link(hreflang = "en", href = href), alt("x-default"))
    })
  )
  out <- validate_hreflang(rows, base)
  out <- out[out$code != "HREFLANG_HREF_RELATIVE", ]
  expect_identical(out$subject_ref, paste0(base, "#entry:", 1:6, ":link:1"))
  expect_identical(unique(out$code), "HREFLANG_LINK_ATTR_INVALID")
  expect_identical(unique(out$severity), "error")
  expect_identical(
    out$message[[1L]],
    paste0(
      "<xhtml:link> has invalid required attributes: href='htps://a.test/2' ",
      "is not an http/https URL with a valid host."
    )
  )
})

test_that("a relative href is HREFLANG_HREF_RELATIVE and strict-only", {
  out <- validate_hreflang(
    rows_with_alts(list(
      mk_link(hreflang = "en", href = "/en"),
      alt("x-default")
    )),
    base
  )
  hr <- out[out$code == "HREFLANG_HREF_RELATIVE", ]
  expect_identical(nrow(hr), 1L)
  expect_identical(hr$severity, "warning")
  expect_true(hr$is_strict_only)
})

test_that("hreflang findings are scoped to the entry and link", {
  out <- validate_hreflang(
    rows_with_alts(list(alt("en"), alt("english"))),
    base
  )
  fmt <- out[out$code == "HREFLANG_FORMAT_INVALID", ]
  expect_identical(fmt$subject_ref, paste0(base, "#entry:1:link:2"))
  miss <- out[out$code == "HREFLANG_XDEFAULT_MISSING", ]
  expect_identical(miss$subject_ref, paste0(base, "#entry:1"))
})

test_that("hreflang evidence preserves the original off-case value", {
  out <- validate_hreflang(rows_with_alts(list(alt("en-us"))), base)
  case <- out[out$code == "HREFLANG_NONSTANDARD_CASE", ]
  expect_identical(case$evidence[[1]]$excerpt, "en-us")
})

test_that(
  paste0(
    "off-case hreflang is only info (BCP 47: tags are ",
    "case-insensitive)"
  ),
  {
    out <- validate_hreflang(rows_with_alts(list(alt("en-us"))), base)
    case <- out[out$code == "HREFLANG_NONSTANDARD_CASE", ]
    expect_identical(case$severity, "info")
  }
)

test_that("rows without alternates produce no hreflang findings", {
  out <- validate_hreflang(
    sitemap_rows(loc = c("https://example.com/a", "https://example.com/b")),
    base
  )
  expect_identical(nrow(out), 0L)
})

test_that("hreflang findings carry the protocol layer and entry subject", {
  out <- validate_hreflang(rows_with_alts(list(alt("en"))), base)
  expect_identical(unique(out$layer), "protocol")
  expect_identical(unique(out$subject_type), "entry")
})

test_that("validate_protocol wires in the hreflang policy", {
  rows <- sitemap_rows(
    loc = "https://example.com/a",
    alternates = list(list(alt("en"), alt("en")))
  )
  out <- validate_protocol(rows, sitemap_url = sm_url)
  expect_true("HREFLANG_DUPLICATE" %in% out$code)
})

test_that("hreflang policy is deterministic across repeated calls", {
  rows <- rows_with_alts(
    list(alt("en"), alt("en_US"), mk_link(hreflang = "de"))
  )
  call <- function() validate_hreflang(rows, base)
  expect_identical(call(), call())
})
