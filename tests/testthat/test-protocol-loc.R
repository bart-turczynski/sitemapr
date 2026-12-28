base <- "https://example.com/sitemap.xml"
sm_url <- "https://example.com/sitemap.xml"

rows_for <- function(loc) sitemap_rows(loc = loc)

codes_for <- function(loc, sitemap_url = NA_character_) {
  validate_protocol(rows_for(loc), sitemap_url = sitemap_url)$code
}

# --- Absoluteness ----------------------------------------------------------

test_that("a clean absolute http(s) loc set produces no findings", {
  out <- validate_protocol(
    rows_for(c("https://example.com/a", "https://example.com/b")),
    sitemap_url = sm_url
  )
  expect_s3_class(out, "tbl_df")
  expect_identical(nrow(out), 0L)
})

test_that("a relative loc produces PROTOCOL_URL_NOT_ABSOLUTE", {
  expect_identical(codes_for("/page/one"), "PROTOCOL_URL_NOT_ABSOLUTE")
})

test_that("a non-http(s) scheme produces PROTOCOL_URL_NOT_ABSOLUTE", {
  expect_identical(
    codes_for("ftp://example.com/x"),
    "PROTOCOL_URL_NOT_ABSOLUTE"
  )
  expect_identical(
    codes_for("data:text/plain,hi"),
    "PROTOCOL_URL_NOT_ABSOLUTE"
  )
})

test_that("a scheme-relative loc produces PROTOCOL_URL_NOT_ABSOLUTE", {
  expect_identical(
    codes_for("//example.com/x"),
    "PROTOCOL_URL_NOT_ABSOLUTE"
  )
})

test_that("an uppercase scheme is still recognized as absolute", {
  cc <- codes_for("HTTPS://example.com/a", sm_url)
  expect_false("PROTOCOL_URL_NOT_ABSOLUTE" %in% cc)
})

test_that("a non-absolute loc is reported once, without follow-on URL rules", {
  out <- validate_protocol(rows_for("ftp://example.com/a#frag"))
  expect_identical(out$code, "PROTOCOL_URL_NOT_ABSOLUTE")
})

test_that("rows whose locs are all NA/empty yield no URL findings", {
  out <- validate_loc_urls(
    rows_for(c(NA_character_, "")),
    sitemap_url = NA_character_,
    base = base
  )
  expect_s3_class(out, "tbl_df")
  expect_identical(nrow(out), 0L)
})

# --- Host / length / escaping ----------------------------------------------

test_that("an absolute URL with no host produces PROTOCOL_URL_NO_HOST", {
  expect_true("PROTOCOL_URL_NO_HOST" %in% codes_for("https://"))
})

test_that("a loc of 2048+ chars produces PROTOCOL_URL_TOO_LONG (warning)", {
  long <- paste0("https://example.com/", strrep("a", 2100L))
  out <- validate_protocol(rows_for(long), sitemap_url = sm_url)
  too_long <- out[out$code == "PROTOCOL_URL_TOO_LONG", ]
  expect_identical(nrow(too_long), 1L)
  expect_identical(too_long$severity, "warning")
})

test_that("an XML loc of 2,048 chars is too long, one of 2,047 is not", {
  at_limit <- paste0("https://example.com/", strrep("a", 2048L - 20L))
  under <- paste0("https://example.com/", strrep("b", 2047L - 20L))
  expect_identical(nchar(at_limit), 2048L)
  expect_identical(nchar(under), 2047L)
  out <- validate_protocol(rows_for(c(under, at_limit)), sitemap_url = sm_url)
  too_long <- out[out$code == "PROTOCOL_URL_TOO_LONG", ]
  expect_identical(too_long$subject_ref, paste0(sm_url, "#entry:2"))
})

test_that("invalid percent-escaping produces PROTOCOL_URL_INVALID_ESCAPE", {
  bad_hex <- codes_for("https://example.com/a%ZZb", sm_url)
  truncated <- codes_for("https://example.com/a%2", sm_url)
  expect_true("PROTOCOL_URL_INVALID_ESCAPE" %in% bad_hex)
  expect_true("PROTOCOL_URL_INVALID_ESCAPE" %in% truncated)
})

test_that("a valid percent-escape is not flagged", {
  cc <- codes_for("https://example.com/a%20b", sm_url)
  expect_false("PROTOCOL_URL_INVALID_ESCAPE" %in% cc)
})

# --- Fragment / userinfo (info) --------------------------------------------

test_that("a fragment produces an info PROTOCOL_URL_FRAGMENT", {
  out <- validate_protocol(
    rows_for("https://example.com/a#section"),
    sitemap_url = sm_url
  )
  frag <- out[out$code == "PROTOCOL_URL_FRAGMENT", ]
  expect_identical(nrow(frag), 1L)
  expect_identical(frag$severity, "info")
})

test_that("userinfo produces an info PROTOCOL_URL_USERINFO", {
  out <- validate_protocol(
    rows_for("https://user@example.com/a"),
    sitemap_url = sm_url
  )
  ui <- out[out$code == "PROTOCOL_URL_USERINFO", ]
  expect_identical(nrow(ui), 1L)
  expect_identical(ui$severity, "info")
  # A password alone is one too (RFC 3986 section 3.2.1).
  out <- validate_protocol(
    rows_for("https://:pw@example.com/a"),
    sitemap_url = sm_url
  )
  expect_identical(sum(out$code == "PROTOCOL_URL_USERINFO"), 1L)
})

# --- Yandex decoded URL length (§12.5) ---

test_that("yandex rejects a loc that decodes to over 1024 chars", {
  long <- paste0("https://example.com/", strrep("a", 1100))
  out <- validate_protocol(
    rows_for(long),
    rulesets = ruleset_specs("yandex")
  )
  d <- out[out$code == "PROTOCOL_URL_DECODED_TOO_LONG", ]
  expect_identical(nrow(d), 1L)
  expect_identical(d$severity, "error")
})

test_that("yandex measures the decoded length, not the raw length", {
  short <- paste0("https://example.com/", strrep("%20", 400))
  out <- validate_protocol(
    rows_for(short),
    rulesets = ruleset_specs("yandex")
  )
  expect_false("PROTOCOL_URL_DECODED_TOO_LONG" %in% out$code)
  expect_false("PROTOCOL_URL_TOO_LONG" %in% out$code)
})

test_that("the decoded length counts escapes that are not UTF-8", {
  url <- "https://ex.com/caf"
  tails <- c("%E9", "%c3%a9", "%E2%82%AC", "%F0%9F%98%80", "%00", "%C3", "%FF")
  expect_identical(loc_decoded_length(paste0(url, tails)), rep(19L, 7L))
  # A lone lead byte takes nothing with it, and a malformed escape stays.
  expect_identical(loc_decoded_length("%C3a%E2%82b%zz%"), 9L)
  expect_identical(loc_decoded_length(c("caf\u00e9", "")), c(4L, 0L))
  expect_identical(loc_decoded_length(character()), integer())
})

test_that("a loc with an escape that is not UTF-8 stops no ruleset (#94)", {
  document <- function(root, entry, ...) {
    path <- withr::local_tempfile(
      fileext = ".xml",
      .local_envir = parent.frame(2L)
    )
    urls <- paste0("https://ex.com/", c(...))
    entries <- sprintf("<%s><loc>%s</loc></%s>", entry, urls, entry)
    ns <- "http://www.sitemaps.org/schemas/sitemap/0.9"
    writeLines(
      c(sprintf('<%s xmlns="%s">', root, ns), entries, sprintf("</%s>", root)),
      path
    )
    path
  }
  escapes <- c("caf%E9", "%FF", "%00", "%C3", "%ED%A0%80", "a?q=%E9")
  pages <- document("urlset", "url", escapes)
  index <- document("sitemapindex", "sitemap", escapes)
  good <- document("urlset", "url", "a")
  long <- document("urlset", "url", strrep("%E9", 1010L))
  too_long <- "PROTOCOL_URL_DECODED_TOO_LONG"
  run <- function(...) validate_sitemap_ruleset(..., offline = TRUE)
  for (ruleset in sitemap_rulesets()) {
    for (path in c(pages, index)) {
      expect_no_warning(alone <- run(path, ruleset))
      expect_false(any(alone$severity %in% c("fatal", "error")))
      batch <- validate_sitemaps_ruleset(
        c(path, good),
        ruleset,
        offline = TRUE
      )
      expect_identical(batch$code, alone$code)
    }
    expect_identical(
      too_long %in% validate_sitemap_ruleset(long, ruleset)$code,
      ruleset == "yandex"
    )
  }
})

test_that("the decoded-length rule is yandex-only (not baseline / google)", {
  long <- paste0("https://example.com/", strrep("a", 1100))
  expect_false(
    "PROTOCOL_URL_DECODED_TOO_LONG" %in%
      validate_protocol(rows_for(long))$code
  )
  expect_false(
    "PROTOCOL_URL_DECODED_TOO_LONG" %in%
      validate_protocol(
        rows_for(long),
        rulesets = ruleset_specs("google")
      )$code
  )
})

# --- Duplicate / equivalent detection (ADR-005 two-tier) -------------------

test_that("two byte-identical locs produce an info PROTOCOL_DUPLICATE_LOC", {
  out <- validate_protocol(
    rows_for(c("https://example.com/a", "https://example.com/a")),
    sitemap_url = sm_url
  )
  dup <- out[out$code == "PROTOCOL_DUPLICATE_LOC", ]
  expect_identical(nrow(dup), 1L)
  expect_identical(dup$severity, "info")
  expect_false("PROTOCOL_URL_EQUIVALENT" %in% out$code)
  expect_match(dup$message, "byte-identical to entry 1")
})

test_that("canonically equal locs with differing bytes are equivalent", {
  out <- validate_protocol(
    rows_for(c("https://example.com:443/a", "https://example.com/a")),
    sitemap_url = sm_url
  )
  eq <- out[out$code == "PROTOCOL_URL_EQUIVALENT", ]
  expect_identical(nrow(eq), 1L)
  expect_identical(eq$severity, "info")
  expect_false("PROTOCOL_DUPLICATE_LOC" %in% out$code)
  # The message names the canonical resolved URL (default port collapsed).
  expect_match(eq$message, "https://example.com/a", fixed = TRUE)
})

test_that("a byte-identical repeat and a canonical collision split codes", {
  out <- validate_protocol(
    rows_for(c(
      "https://example.com/a",
      "https://example.com/a",
      "https://example.com:443/a"
    )),
    sitemap_url = sm_url
  )
  expect_identical(sum(out$code == "PROTOCOL_DUPLICATE_LOC"), 1L)
  expect_identical(sum(out$code == "PROTOCOL_URL_EQUIVALENT"), 1L)
})

test_that("a contentful query keeps two locs distinct (no false duplicate)", {
  out <- validate_protocol(
    rows_for(c("https://example.com/s?page=1", "https://example.com/s?page=2")),
    sitemap_url = sm_url
  )
  expect_false("PROTOCOL_DUPLICATE_LOC" %in% out$code)
})

# The two tiers over one mixed input: each repeat names the first entry that
# holds its raw bytes (DUPLICATE) or, failing that, its canonical key
# (EQUIVALENT); filtered rows (NA, blank, relative, host-less, bad port) never
# count as a first occurrence, and the entry numbers are the original ones.
dup_tier_locs <- c(
  NA_character_,
  "https://example.com/a",
  "",
  "https://EXAMPLE.com/a",
  "http://",
  "https://EXAMPLE.com/a",
  "https://example.com/a",
  "http://",
  "/rel",
  "/rel",
  "https://example.com:99999/x",
  "https://example.com:99999/x",
  "https://example.com:443/a",
  "https://example.com/b"
)

dup_tier_findings <- function(locs) {
  out <- validate_protocol(rows_for(locs), sitemap_url = sm_url)
  out[out$code %in% c("PROTOCOL_DUPLICATE_LOC", "PROTOCOL_URL_EQUIVALENT"), ]
}

test_that("duplicate tiers name the first holder, in input order", {
  out <- dup_tier_findings(dup_tier_locs)
  expect_identical(
    out$code,
    c(
      "PROTOCOL_URL_EQUIVALENT",
      "PROTOCOL_DUPLICATE_LOC",
      "PROTOCOL_DUPLICATE_LOC",
      "PROTOCOL_URL_EQUIVALENT"
    )
  )
  expect_identical(
    out$subject_ref,
    paste0(sm_url, c("#entry:4", "#entry:6", "#entry:7", "#entry:13"))
  )
  expect_identical(
    out$message,
    c(
      paste0(
        "<loc> likely resolves to the same URL as entry 2: ",
        "'https://example.com/a'."
      ),
      # B again names B (its own first raw holder), not A.
      "<loc> is byte-identical to entry 4.",
      "<loc> is byte-identical to entry 2.",
      # A raw repeat of A (entry 7) never becomes the canonical first holder.
      paste0(
        "<loc> likely resolves to the same URL as entry 2: ",
        "'https://example.com/a'."
      )
    )
  )
  expect_identical(out$severity, rep("info", 4L))
})

test_that("every later raw repeat names the first entry, not the previous", {
  out <- dup_tier_findings(rep("https://example.com/a", 3L))
  expect_identical(
    out$message,
    rep("<loc> is byte-identical to entry 1.", 2L)
  )
})

test_that("filtered rows alone never produce a duplicate finding", {
  out <- dup_tier_findings(c(
    "http://",
    "http://",
    "https://example.com:99999/x",
    "https://example.com:99999/x",
    "/rel",
    "/rel"
  ))
  expect_identical(nrow(out), 0L)
})

test_that("a single entry and an empty input have no duplicate finding", {
  expect_identical(nrow(dup_tier_findings("https://example.com/a")), 0L)
  expect_identical(nrow(dup_tier_findings(character(0))), 0L)
})

# --- Oversize URLs (SITE-cdtaemxi) -------------------------------------------

# An ASCII URL of exactly `bytes` bytes; R caps a variable name at 10,000.
oversize_url <- function(bytes) {
  paste0("https://example.org/", strrep("a", bytes - 20L))
}
# 2,020 four-byte characters: 2,040 characters (under the 2,048 length rule)
# and 8,100 raw bytes, but the canonical key percent-encodes the path to more
# than 24,000 bytes.
oversize_mb <- paste0("https://example.org/", strrep("\U0001F600", 2020L))

oversize_findings <- function(locs) {
  validate_protocol(rows_for(locs), sitemap_url = NA_character_)
}

test_that("a 10,000- or 10,001-byte loc is too long, then the rest checked", {
  for (bytes in c(10000L, 10001L)) {
    long <- oversize_url(bytes)
    expect_identical(nchar(long, type = "bytes"), bytes)
    out <- oversize_findings(c(long, "ftp://example.org/x"))
    expect_identical(
      out$code,
      c("PROTOCOL_URL_NOT_ABSOLUTE", "PROTOCOL_URL_TOO_LONG")
    )
    expect_identical(out$subject_ref, c("#entry:2", "#entry:1"))
  }
})

test_that("a repeated 10,001-byte loc is a duplicate naming the first", {
  long <- oversize_url(10001L)
  out <- oversize_findings(c(long, "https://example.org/b", long, long))
  dup <- out[out$code == "PROTOCOL_DUPLICATE_LOC", ]
  expect_identical(dup$subject_ref, c("#entry:3", "#entry:4"))
  expect_identical(
    dup$message,
    rep("<loc> is byte-identical to entry 1.", 2L)
  )
  expect_identical(sum(out$code == "PROTOCOL_URL_TOO_LONG"), 3L)
})

test_that("a 10,001-byte loc keeps both tiers and their first holders", {
  # A, then B equivalent to A, then B again, then A again: all oversize.
  a <- oversize_url(10001L)
  b <- sub("https://example.org/", "https://EXAMPLE.org/", a, fixed = TRUE)
  out <- dup_tier_findings(c(a, b, b, a))
  expect_identical(
    out$code,
    c(
      "PROTOCOL_URL_EQUIVALENT",
      "PROTOCOL_DUPLICATE_LOC",
      "PROTOCOL_DUPLICATE_LOC"
    )
  )
  expect_identical(
    out$subject_ref,
    paste0(sm_url, c("#entry:2", "#entry:3", "#entry:4"))
  )
  expect_match(out$message[[1L]], "same URL as entry 1: ", fixed = TRUE)
  expect_identical(
    out$message[2:3],
    c(
      "<loc> is byte-identical to entry 2.",
      "<loc> is byte-identical to entry 1."
    )
  )
})

test_that("a multibyte loc whose key passes 10,000 bytes is still compared", {
  expect_identical(nchar(oversize_mb), 2040L)
  key <- build_loc_key(parse_url_adapter(oversize_mb))
  expect_gt(nchar(key, type = "bytes"), 10000L)
  # Under 2,048 characters: no length finding, and the duplicate pass finishes.
  expect_false(
    "PROTOCOL_URL_TOO_LONG" %in% oversize_findings(oversize_mb)$code
  )
  # Its percent-encoded form is an equivalent repeat naming entry 1.
  out <- oversize_findings(c(oversize_mb, key, oversize_mb))
  eq <- out[out$code == "PROTOCOL_URL_EQUIVALENT", ]
  expect_identical(eq$subject_ref, "#entry:2")
  expect_identical(
    eq$message,
    sprintf("<loc> likely resolves to the same URL as entry 1: '%s'.", key)
  )
  dup <- out[out$code == "PROTOCOL_DUPLICATE_LOC", ]
  expect_identical(dup$message, "<loc> is byte-identical to entry 1.")
})

# --- IRI acceptance + identity + encoding conformance ----------------------

test_that("a raw IRI loc is an info NOT_ESCAPED naming its URI form", {
  iri <- "https://example.com/パス"
  out <- validate_protocol(rows_for(iri))
  ne <- out[out$code == "PROTOCOL_URL_NOT_ESCAPED", ]
  expect_identical(nrow(ne), 1L)
  expect_identical(ne$severity, "info")
  # The advisory names the percent-encoded URI form crawlers fetch.
  expect_match(ne$message, "%E3%83%91%E3%82%B9", fixed = TRUE)

  key <- build_loc_key(parse_url_adapter(iri))
  expect_match(key, "%E3%83%91%E3%82%B9", fixed = TRUE)

  # The IRI and its already-encoded URI form share one canonical key but differ
  # byte-wise, so they are an equivalence (not a byte-identical duplicate) —
  # proving the percent-encoded form is the comparison key.
  out2 <- validate_protocol(
    rows_for(c(iri, "https://example.com/%E3%83%91%E3%82%B9"))
  )
  expect_true("PROTOCOL_URL_EQUIVALENT" %in% out2$code)
  expect_false("PROTOCOL_DUPLICATE_LOC" %in% out2$code)
})

test_that("a URI-and-IRI-illegal char is a warning PROTOCOL_URL_NOT_ESCAPED", {
  out <- validate_protocol(
    rows_for("https://example.com/path{1}"),
    sitemap_url = sm_url
  )
  ne <- out[out$code == "PROTOCOL_URL_NOT_ESCAPED", ]
  expect_identical(nrow(ne), 1L)
  expect_identical(ne$severity, "warning")
})

test_that("a C1 control character is in no IRI", {
  # RFC 3987 section 2.2: `ucschar` begins at U+00A0.
  loc <- c("https://example.com/a\u009bb", "https://example.com/a\u00a0b")
  out <- validate_protocol(rows_for(loc), sitemap_url = sm_url)
  severity <- out$severity[out$code == "PROTOCOL_URL_NOT_ESCAPED"]
  expect_setequal(severity, c("warning", "info"))
})

test_that("a fully-escaped ASCII loc yields no PROTOCOL_URL_NOT_ESCAPED", {
  cc <- codes_for("https://example.com/a%20b", sm_url)
  expect_false("PROTOCOL_URL_NOT_ESCAPED" %in% cc)
})

# --- No host, or no valid one (#154) ---------------------------------------

test_that("a host that is there but not valid is not called missing", {
  locs <- c(
    "https://exa mple.test/" = "invalid",
    "https://user@exa mple.test:99999/x" = "invalid",
    "https://256.1.1.1/" = "invalid",
    "https://[::1/x" = "invalid",
    "https://" = "missing",
    "https:///" = "missing",
    "https://:80/" = "missing",
    "https://user@/x" = "missing",
    "https://a@b@/x" = "missing",
    "https://?q=a.test" = "missing",
    "https://#a.test" = "missing"
  )
  out <- validate_protocol(rows_for(names(locs)))
  out <- out[out$code == "PROTOCOL_URL_NO_HOST", ]
  end <- c(invalid = "has a host that is not valid.", missing = "has no host.")
  expect_identical(
    out$message,
    sprintf("<loc> '%s' %s", names(locs), end[locs])
  )
  expect_identical(unique(out$severity), "error")
})
