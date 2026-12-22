# Direct unit tests for the Layer D finding-producer (R/protocol-validate.R),
# D.1 slice: the per-<loc> URL rules. These exercise validate_protocol() over
# constructed rows; the cucumber feature (features/protocol_validation.feature)
# is deliberately NOT wired here — it activates in Layer F (SITE-ymzvnlpr) once
# validate_sitemap() exists (architecture.md §3; repo convention, mirroring the
# schema slice's S6.6 decision).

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

# SITE-xuhfmlvu: a <loc> whose port is out of range or not a number.
port_locs <- c(
  "https://example.com:99999/",
  "https://example.com:65536/",
  "https://example.com:00080/",
  "https://example.com:80x/",
  "https://:80/"
)

test_that("a <loc> with a bad port is PROTOCOL_URL_BAD_PORT, not NO_HOST", {
  got <- lapply(port_locs, codes_for)
  expect_identical(got[[1L]], "PROTOCOL_URL_BAD_PORT")
  expect_identical(got[[2L]], "PROTOCOL_URL_BAD_PORT")
  expect_identical(got[[3L]], character(0))
  expect_identical(got[[4L]], "PROTOCOL_URL_BAD_PORT")
  expect_identical(got[[5L]], "PROTOCOL_URL_NO_HOST")
  expect_identical(codes_for("https:///"), "PROTOCOL_URL_NO_HOST")
})

test_that("PROTOCOL_URL_BAD_PORT is a terminal entry error", {
  out <- validate_protocol(
    rows_for(c("https://example.com/a", "https://example.com:99999/b#f")),
    sitemap_url = sm_url
  )
  expect_identical(out$code, "PROTOCOL_URL_BAD_PORT")
  expect_identical(out$severity, "error")
  expect_identical(out$subject_type, "entry")
})

test_that("BAD_PORT covers userinfo, IPv6 and non-ASCII hosts", {
  for (l in c(
    "http://u@example.com:99999/",
    "http://[::1]:99999/",
    "http://bücher.de:99999/",
    "http://example.com:99999\\x"
  )) {
    expect_identical(codes_for(l), "PROTOCOL_URL_BAD_PORT", info = l)
  }
})

# A backslash ends the authority as `/` does (WHATWG, special schemes), so
# the `@` after it is path: the host is example.com with port 99999. Extra
# slashes after `https:` are skipped as WHATWG does; with no host left, the
# line stays NO_HOST.
slash_locs <- c(
  "https://example.com:99999\\@b.com/",
  "https:///example.com:99999/",
  "https:////example.com:99999/",
  "https://\\example.com:99999/",
  "https:///"
)
slash_codes <- c(rep("PROTOCOL_URL_BAD_PORT", 4L), "PROTOCOL_URL_NO_HOST")

test_that("BAD_PORT reads the authority as WHATWG does (backslash, slashes)", {
  for (k in seq_along(slash_locs)) {
    expect_identical(
      codes_for(slash_locs[[k]]),
      slash_codes[[k]],
      info = slash_locs[[k]]
    )
  }
})

test_that("an empty port is no finding and never BAD_PORT", {
  expect_identical(codes_for("https://example.com:/"), character(0))
  # The host itself is bad: without the port it still has none.
  expect_identical(
    codes_for("https://ex ample.com:80/"),
    "PROTOCOL_URL_NO_HOST"
  )
  bad <- loc_bad_port(
    c("https://example.com:/", "https://:80/", "not a url", NA),
    rep(TRUE, 4L)
  )
  expect_identical(bad, rep(FALSE, 4L))
})

test_that("an index child <loc> with a bad port is PROTOCOL_URL_BAD_PORT", {
  out <- validate_index_locs(
    tibble::tibble(
      loc = c("https://example.com:99999/a.xml", "https://:80/b.xml"),
      lastmod = c(NA_character_, NA_character_)
    ),
    base
  )
  expect_identical(
    out$code,
    c("PROTOCOL_URL_BAD_PORT", "PROTOCOL_URL_NO_HOST")
  )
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
})

# --- Scope -----------------------------------------------------------------

test_that("a different-host loc produces PROTOCOL_URL_OUT_OF_SCOPE", {
  cc <- codes_for("https://other.com/a", sm_url)
  expect_true("PROTOCOL_URL_OUT_OF_SCOPE" %in% cc)
})

test_that("a loc above the sitemap's directory is out of scope", {
  out <- validate_protocol(
    rows_for("https://example.com/page"),
    sitemap_url = "https://example.com/deep/sitemap.xml"
  )
  expect_true("PROTOCOL_URL_OUT_OF_SCOPE" %in% out$code)
})

test_that("a loc at or below the sitemap's directory is in scope", {
  out <- validate_protocol(
    rows_for(c("https://example.com/deep/a", "https://example.com/deep/sub/b")),
    sitemap_url = "https://example.com/deep/sitemap.xml"
  )
  expect_false("PROTOCOL_URL_OUT_OF_SCOPE" %in% out$code)
})

test_that("scope is not checked when the sitemap URL is unknown", {
  cc <- codes_for("https://other.com/a")
  expect_false("PROTOCOL_URL_OUT_OF_SCOPE" %in% cc)
})

test_that("google + search_console_api waives the directory restriction", {
  out <- validate_protocol(
    rows_for("https://example.com/page"),
    sitemap_url = "https://example.com/deep/sitemap.xml",
    ruleset = findings_ruleset_spec(
      "google",
      ruleset_context(submission_channel = "search_console_api")
    )
  )
  expect_false("PROTOCOL_URL_OUT_OF_SCOPE" %in% out$code)
})

test_that("google + search_console_api keeps the same-host restriction", {
  out <- validate_protocol(
    rows_for("https://other.com/a"),
    sitemap_url = sm_url,
    ruleset = findings_ruleset_spec(
      "google",
      ruleset_context(submission_channel = "search_console_api")
    )
  )
  expect_true("PROTOCOL_URL_OUT_OF_SCOPE" %in% out$code)
})

test_that("google without the API channel does not waive the directory", {
  out <- validate_protocol(
    rows_for("https://example.com/page"),
    sitemap_url = "https://example.com/deep/sitemap.xml",
    ruleset = findings_ruleset_spec("google", ruleset_context())
  )
  expect_true("PROTOCOL_URL_OUT_OF_SCOPE" %in% out$code)
})

test_that("yandex keeps the baseline same-or-lower directory mechanics", {
  out <- validate_protocol(
    rows_for("https://example.com/page"),
    sitemap_url = "https://example.com/deep/sitemap.xml",
    ruleset = findings_ruleset_spec("yandex", ruleset_context())
  )
  expect_true("PROTOCOL_URL_OUT_OF_SCOPE" %in% out$code)
})

# --- Authority combining (a)+(c) (§12.2c) ---

test_that("google verified cross-submission suppresses out-of-scope", {
  out <- validate_protocol(
    rows_for("https://other.com/a"),
    sitemap_url = sm_url,
    ruleset = findings_ruleset_spec(
      "google",
      ruleset_context(
        submission_channel = "search_console_api",
        property_scope = "https://other.com/",
        authority_evidence = "verified_property_set"
      )
    )
  )
  expect_false("PROTOCOL_URL_OUT_OF_SCOPE" %in% out$code)
})

test_that("a verified property covers only its bound host", {
  out <- validate_protocol(
    rows_for("https://evil.com/a"),
    sitemap_url = sm_url,
    ruleset = findings_ruleset_spec(
      "google",
      ruleset_context(
        submission_channel = "search_console_api",
        property_scope = "https://other.com/",
        authority_evidence = "verified_property_set"
      )
    )
  )
  expect_true("PROTOCOL_URL_OUT_OF_SCOPE" %in% out$code)
})

test_that("google target-host robots.txt reference suppresses out-of-scope", {
  out <- validate_protocol(
    rows_for("https://other.com/a"),
    sitemap_url = sm_url,
    ruleset = findings_ruleset_spec(
      "google",
      ruleset_context(authority_evidence = "target_host_robots_reference")
    )
  )
  expect_false("PROTOCOL_URL_OUT_OF_SCOPE" %in% out$code)
})

test_that("yandex never suppresses a cross-site out-of-scope", {
  out <- validate_protocol(
    rows_for("https://other.com/a"),
    sitemap_url = sm_url,
    ruleset = findings_ruleset_spec(
      "yandex",
      ruleset_context(
        submission_channel = "search_console_api",
        property_scope = "https://other.com/",
        authority_evidence = "verified_property_set"
      )
    )
  )
  expect_true("PROTOCOL_URL_OUT_OF_SCOPE" %in% out$code)
})

test_that("bing never suppresses a cross-site out-of-scope", {
  out <- validate_protocol(
    rows_for("https://other.com/a"),
    sitemap_url = sm_url,
    ruleset = findings_ruleset_spec(
      "bing",
      ruleset_context(authority_evidence = "target_host_robots_reference")
    )
  )
  expect_true("PROTOCOL_URL_OUT_OF_SCOPE" %in% out$code)
})

test_that("absent authority under google keeps the out-of-scope finding", {
  out <- validate_protocol(
    rows_for("https://other.com/a"),
    sitemap_url = sm_url,
    ruleset = findings_ruleset_spec("google", ruleset_context())
  )
  expect_true("PROTOCOL_URL_OUT_OF_SCOPE" %in% out$code)
})

# --- Yandex decoded URL length (§12.5) ---

test_that("yandex rejects a loc that decodes to over 1024 chars", {
  long <- paste0("https://example.com/", strrep("a", 1100))
  out <- validate_protocol(
    rows_for(long),
    ruleset = findings_ruleset_spec("yandex", ruleset_context())
  )
  d <- out[out$code == "PROTOCOL_URL_DECODED_TOO_LONG", ]
  expect_identical(nrow(d), 1L)
  expect_identical(d$severity, "error")
})

test_that("yandex measures the decoded length, not the raw length", {
  short <- paste0("https://example.com/", strrep("%20", 400))
  out <- validate_protocol(
    rows_for(short),
    ruleset = findings_ruleset_spec("yandex", ruleset_context())
  )
  expect_false("PROTOCOL_URL_DECODED_TOO_LONG" %in% out$code)
  expect_false("PROTOCOL_URL_TOO_LONG" %in% out$code)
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
        ruleset = findings_ruleset_spec("google", ruleset_context())
      )$code
  )
})

# --- Yandex per-tag data limit (§12.5/§12.7) ---

test_that("an over-long lastmod warns under yandex", {
  out <- validate_protocol(
    sitemap_rows(loc = "https://example.com/a", lastmod = strrep("x", 200)),
    ruleset = findings_ruleset_spec("yandex", ruleset_context())
  )
  d <- out[out$code == "PROTOCOL_TAG_DATA_LIMIT_EXCEEDED", ]
  expect_identical(nrow(d), 1L)
  expect_identical(d$severity, "warning")
})

test_that("an over-long loc warns without tripping PROTOCOL_URL_TOO_LONG", {
  long <- paste0("https://example.com/", strrep("%20", 600))
  out <- validate_protocol(
    sitemap_rows(loc = long),
    sitemap_url = NA_character_,
    ruleset = findings_ruleset_spec("yandex", ruleset_context())
  )
  expect_true("PROTOCOL_TAG_DATA_LIMIT_EXCEEDED" %in% out$code)
  expect_false("PROTOCOL_URL_TOO_LONG" %in% out$code)
})

test_that("a normal lastmod does not warn under yandex", {
  out <- validate_protocol(
    sitemap_rows(loc = "https://example.com/a", lastmod = "2026-07-17"),
    ruleset = findings_ruleset_spec("yandex", ruleset_context())
  )
  expect_false("PROTOCOL_TAG_DATA_LIMIT_EXCEEDED" %in% out$code)
})

test_that("the per-tag data-limit rule is yandex-only", {
  over <- sitemap_rows(
    loc = "https://example.com/a",
    lastmod = strrep("x", 200)
  )
  expect_false(
    "PROTOCOL_TAG_DATA_LIMIT_EXCEEDED" %in% validate_protocol(over)$code
  )
  expect_false(
    "PROTOCOL_TAG_DATA_LIMIT_EXCEEDED" %in%
      validate_protocol(
        over,
        ruleset = findings_ruleset_spec("google", ruleset_context())
      )$code
  )
})

# --- Duplicate / equivalent detection (ADR-005 two-tier) -------------------

test_that("two byte-identical locs produce a warning PROTOCOL_DUPLICATE_LOC", {
  out <- validate_protocol(
    rows_for(c("https://example.com/a", "https://example.com/a")),
    sitemap_url = sm_url
  )
  dup <- out[out$code == "PROTOCOL_DUPLICATE_LOC", ]
  expect_identical(nrow(dup), 1L)
  expect_identical(dup$severity, "warning")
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
  expect_identical(eq$severity, "warning")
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
  expect_identical(out$severity, rep("warning", 4L))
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

test_that("first_occurrence() skips NA and ineligible positions", {
  # match() alone would pair one NA with another.
  expect_identical(
    first_occurrence(c(NA, "a", NA, "a"), rep(TRUE, 4L)),
    c(NA, 2L, NA, 2L)
  )
  # An ineligible position is never anyone's first occurrence.
  expect_identical(
    first_occurrence(c("a", "a", "b", "a"), c(FALSE, TRUE, TRUE, TRUE)),
    c(NA, 2L, 3L, 2L)
  )
  expect_identical(first_occurrence(character(0), logical(0)), integer(0))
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

test_that("a repeated 10,001-byte index child is reported by ordinal", {
  long <- oversize_url(10001L)
  out <- validate_index_locs(
    tibble::tibble(loc = rep(long, 2L), lastmod = NA_character_),
    base
  )
  expect_identical(
    out$code,
    c(
      "PROTOCOL_URL_TOO_LONG",
      "PROTOCOL_URL_TOO_LONG",
      "PROTOCOL_DUPLICATE_LOC"
    )
  )
  expect_identical(
    out$subject_ref[[3L]],
    paste0(base, "#index-child:2:", ref_encode_payload(long))
  )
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

test_that("a fully-escaped ASCII loc yields no PROTOCOL_URL_NOT_ESCAPED", {
  cc <- codes_for("https://example.com/a%20b", sm_url)
  expect_false("PROTOCOL_URL_NOT_ESCAPED" %in% cc)
})

# --- Shape, refs, determinism ----------------------------------------------

test_that("findings carry the protocol layer and entry-scoped subject_ref", {
  out <- validate_protocol(
    rows_for(c("https://example.com/a", "/relative")),
    sitemap_url = sm_url
  )
  not_abs <- out[out$code == "PROTOCOL_URL_NOT_ABSOLUTE", ]
  expect_identical(not_abs$layer, "protocol")
  expect_identical(not_abs$subject_type, "entry")
  expect_identical(not_abs$subject_ref, paste0(base, "#entry:2"))
  expect_identical(not_abs$evidence[[1]]$excerpt, "/relative")
})

test_that("subject_ref is fragment-only when the sitemap URL is unknown", {
  out <- validate_protocol(rows_for("/relative"))
  expect_identical(out$subject_ref, "#entry:1")
})

test_that("empty input yields a zero-row protocol-findings tibble", {
  out <- validate_protocol(empty_sitemap_rows())
  expect_s3_class(out, "tbl_df")
  expect_identical(nrow(out), 0L)
  expect_identical(out$layer, character(0))
})

test_that("the same input produces an identical finding set twice", {
  loc <- c(
    "https://example.com/a",
    "ftp://example.com/b",
    "https://other.com/c",
    "https://example.com/a#frag",
    "https://example.com/a"
  )
  a <- validate_protocol(rows_for(loc), sitemap_url = sm_url)
  b <- validate_protocol(rows_for(loc), sitemap_url = sm_url)
  expect_identical(a, b)
})

# ===========================================================================
# D.2 — count & field-value rules (SITE-ysviepus)
# ===========================================================================

# --- URL count -------------------------------------------------------------

test_that("over 50000 URL entries produces PROTOCOL_URL_COUNT_EXCEEDED", {
  rows <- rows_for(sprintf("https://example.com/p%d", seq_len(3L)))
  out <- validate_protocol(
    rows,
    sitemap_url = sm_url,
    limits = protocol_limits(max_url_count = 2L)
  )
  cnt <- out[out$code == "PROTOCOL_URL_COUNT_EXCEEDED", ]
  expect_identical(nrow(cnt), 1L)
  expect_identical(cnt$severity, "error")
  expect_identical(cnt$subject_type, "document")
  expect_identical(cnt$subject_ref, base)
})

test_that("a URL count at the limit does not fire", {
  rows <- rows_for(sprintf("https://example.com/p%d", seq_len(2L)))
  out <- validate_protocol(
    rows,
    sitemap_url = sm_url,
    limits = protocol_limits(max_url_count = 2L)
  )
  expect_false("PROTOCOL_URL_COUNT_EXCEEDED" %in% out$code)
})

# --- Uncompressed size -----------------------------------------------------

test_that("an oversized document produces PROTOCOL_SIZE_EXCEEDED", {
  out <- validate_protocol(
    rows_for("https://example.com/a"),
    sitemap_url = sm_url,
    byte_size = 60 * 1024^2
  )
  sz <- out[out$code == "PROTOCOL_SIZE_EXCEEDED", ]
  expect_identical(nrow(sz), 1L)
  expect_identical(sz$severity, "error")
  expect_identical(sz$subject_type, "document")
})

test_that("size within the limit, or an unknown size, does not fire", {
  small <- validate_protocol(
    rows_for("https://example.com/a"),
    sitemap_url = sm_url,
    byte_size = 1024
  )
  unknown <- validate_protocol(
    rows_for("https://example.com/a"),
    sitemap_url = sm_url
  )
  expect_false("PROTOCOL_SIZE_EXCEEDED" %in% small$code)
  expect_false("PROTOCOL_SIZE_EXCEEDED" %in% unknown$code)
})

# --- priority --------------------------------------------------------------

test_that("priority outside [0,1] produces PROTOCOL_PRIORITY_OUT_OF_RANGE", {
  out <- validate_protocol(
    sitemap_rows(
      loc = c("https://example.com/a", "https://example.com/b"),
      priority = c(1.5, -0.2)
    ),
    sitemap_url = sm_url
  )
  pri <- out[out$code == "PROTOCOL_PRIORITY_OUT_OF_RANGE", ]
  expect_identical(nrow(pri), 2L)
  expect_identical(unique(pri$severity), "error")
  expect_identical(pri$subject_ref, paste0(base, c("#entry:1", "#entry:2")))
})

test_that("priority at the [0,1] bounds and absent priority are accepted", {
  out <- validate_protocol(
    sitemap_rows(
      loc = c(
        "https://example.com/a",
        "https://example.com/b",
        "https://example.com/c"
      ),
      priority = c(0, 1, NA)
    ),
    sitemap_url = sm_url
  )
  expect_false("PROTOCOL_PRIORITY_OUT_OF_RANGE" %in% out$code)
})

test_that("an unparseable priority also produces the code (SITE-prnqukft)", {
  out <- validate_protocol(
    sitemap_rows(loc = "https://example.com/a", priority = "high"),
    sitemap_url = sm_url
  )
  pri <- out[out$code == "PROTOCOL_PRIORITY_OUT_OF_RANGE", ]
  expect_identical(nrow(pri), 1L)
  expect_identical(pri$severity, "error")
  expect_identical(pri$subject_ref, paste0(base, "#entry:1"))
  expect_identical(
    pri$message,
    "<priority> 'high' is not a number in the permitted range [0.0, 1.0]."
  )
  expect_identical(pri$evidence[[1]]$excerpt, "high")
})

test_that("the out-of-range message is unchanged by the unparseable branch", {
  out <- validate_protocol(
    sitemap_rows(loc = "https://example.com/a", priority = "1.5"),
    sitemap_url = sm_url
  )
  pri <- out[out$code == "PROTOCOL_PRIORITY_OUT_OF_RANGE", ]
  expect_identical(
    pri$message,
    "<priority> 1.5 is outside the permitted range [0.0, 1.0]."
  )
})

test_that("an empty or whitespace-only priority stays silent", {
  # The parser normalizes both to NA (ADR-004), so presence is read off the
  # RAW column: NA means absent, and absent is not a violation. This is what
  # keeps the fix from firing on every priority-less entry.
  out <- validate_protocol(
    sitemap_rows(
      loc = c("https://example.com/a", "https://example.com/b"),
      priority = c(NA_character_, NA_character_)
    ),
    sitemap_url = sm_url
  )
  expect_false("PROTOCOL_PRIORITY_OUT_OF_RANGE" %in% out$code)
})

test_that("priority now matches its sibling bounded fields end to end", {
  # The point of SITE-prnqukft: one bad value in each of the three fields must
  # produce BOTH a schema-layer and a protocol-layer finding. Before the fix
  # priority produced only SCHEMA_INVALID.
  doc <- function(inner) {
    charToRaw(sprintf(
      paste0(
        "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n",
        "<urlset xmlns=\"http://www.sitemaps.org/schemas/sitemap/0.9\">\n",
        "<url><loc>https://example.com/a</loc>%s</url>\n</urlset>\n"
      ),
      inner
    ))
  }
  codes <- function(inner) {
    path <- withr::local_tempfile(
      fileext = ".xml",
      .local_envir = parent.frame()
    )
    writeBin(doc(inner), path)
    sort(unique(suppressWarnings(validate_sitemap(path))$code))
  }
  expect_identical(
    codes("<priority>high</priority>"),
    c("PROTOCOL_PRIORITY_OUT_OF_RANGE", "SCHEMA_INVALID")
  )
  expect_identical(
    codes("<changefreq>often</changefreq>"),
    c("PROTOCOL_CHANGEFREQ_INVALID", "SCHEMA_INVALID")
  )
  expect_identical(
    codes("<lastmod>not-a-date</lastmod>"),
    c("PROTOCOL_LASTMOD_INVALID", "SCHEMA_INVALID")
  )
})

# --- changefreq ------------------------------------------------------------

test_that("an out-of-enum changefreq produces PROTOCOL_CHANGEFREQ_INVALID", {
  out <- validate_protocol(
    sitemap_rows(loc = "https://example.com/a", changefreq = "fortnightly"),
    sitemap_url = sm_url
  )
  cf <- out[out$code == "PROTOCOL_CHANGEFREQ_INVALID", ]
  expect_identical(nrow(cf), 1L)
  expect_identical(cf$severity, "error")
})

test_that("changefreq is case-sensitive (Daily is invalid)", {
  out <- validate_protocol(
    sitemap_rows(loc = "https://example.com/a", changefreq = "Daily"),
    sitemap_url = sm_url
  )
  expect_true("PROTOCOL_CHANGEFREQ_INVALID" %in% out$code)
})

test_that("every valid changefreq enum value is accepted", {
  vals <- c("always", "hourly", "daily", "weekly", "monthly", "yearly", "never")
  out <- validate_protocol(
    sitemap_rows(
      loc = sprintf("https://example.com/p%d", seq_along(vals)),
      changefreq = vals
    ),
    sitemap_url = sm_url
  )
  expect_false("PROTOCOL_CHANGEFREQ_INVALID" %in% out$code)
})

# --- lastmod format (read from the faithful rows$lastmod column) -----------

# Build rows whose faithful `lastmod` column holds the given raw strings.
rows_with_lastmod <- function(loc, lastmod) {
  sitemap_rows(loc = loc, lastmod = lastmod)
}

test_that("a malformed lastmod produces PROTOCOL_LASTMOD_INVALID", {
  out <- validate_protocol(
    rows_with_lastmod(
      c("https://example.com/a", "https://example.com/b"),
      c("2004-12-23T18:00:15+00:00", "not-a-date")
    ),
    sitemap_url = sm_url
  )
  lm <- out[out$code == "PROTOCOL_LASTMOD_INVALID", ]
  expect_identical(nrow(lm), 1L)
  expect_identical(lm$severity, "error")
  expect_identical(lm$subject_ref, paste0(base, "#entry:2"))
})

# ---- index-entry lastmod (sitemap-spec 12.7) ---------------------------------

index_children <- function(loc, lastmod) {
  tibble::tibble(loc = loc, lastmod = lastmod)
}

test_that("an invalid index-entry lastmod produces LASTMOD_INVALID", {
  out <- validate_index_lastmod(
    index_children(
      c("https://example.com/a.xml", "https://example.com/b.xml"),
      c("2004-12-23T18:00:15+00:00", "not-a-date")
    ),
    base
  )
  expect_identical(nrow(out), 1L)
  expect_identical(out$code, "PROTOCOL_LASTMOD_INVALID")
  expect_identical(out$severity, "error")
  expect_identical(out$layer, "protocol")
  # Named by child AND by position: the ref says WHICH sitemap is wrong and
  # where it sits, so a repeated child is still addressable. The URL payload is
  # percent-encoded, which is what makes the ref parseable back apart.
  expect_identical(
    out$subject_ref,
    paste0(base, "#index-child:2:https%3A%2F%2Fexample.com%2Fb.xml")
  )
  expect_identical(out$evidence[[1L]]$excerpt, "not-a-date")
})

test_that("a date-only index-entry lastmod is strict-only info", {
  out <- validate_index_lastmod(
    index_children("https://example.com/a.xml", "2004-12-23"),
    base
  )
  expect_identical(out$code, "PROTOCOL_LASTMOD_DATE_ONLY")
  expect_identical(out$severity, "info")
  expect_true(out$is_strict_only)
})

test_that("index-entry lastmod messaging names the child sitemap file", {
  out <- validate_index_lastmod(
    index_children("https://example.com/a.xml", "not-a-date"),
    base
  )
  # Spec 12.7: an index <lastmod> dates the child FILE, not a page in it, so
  # the page-level wording must not be reused verbatim.
  expect_match(out$message, "^Child sitemap <lastmod>")
})

test_that("absent and valid index-entry lastmods produce nothing", {
  out <- validate_index_lastmod(
    index_children(
      c("https://example.com/a.xml", "https://example.com/b.xml"),
      c(NA_character_, "2004-12-23T18:00:15+00:00")
    ),
    base
  )
  expect_identical(nrow(out), 0L)
  expect_named(out, names(empty_protocol_findings()))
})

test_that("an index with no children produces nothing", {
  out <- validate_index_lastmod(
    index_children(character(0), character(0)),
    base
  )
  expect_identical(nrow(out), 0L)
})

test_that("index and urlset agree on the same lastmod values", {
  vals <- c("not-a-date", "2004-12-23", "2004-12-23T18:00:15+00:00")
  n <- seq_along(vals)
  idx <- validate_index_lastmod(
    index_children(sprintf("https://example.com/%d.xml", n), vals),
    base
  )
  url <- validate_protocol(
    rows_with_lastmod(sprintf("https://example.com/%d", seq_along(vals)), vals),
    sitemap_url = sm_url
  )
  url <- url[grepl("^PROTOCOL_LASTMOD_(INVALID|DATE_ONLY)$", url$code), ]
  expect_setequal(idx$code, url$code)
  expect_setequal(idx$severity, url$severity)
})

# ---- index-entry <loc> protocol rules (SITE-dcbsvpjf) ------------------------

# A sitemap index IS a sitemap document, so its child <loc> values carry the
# same protocol constraints as a urlset's. Before this, only the XSD's
# maxLength 2048 reached them; fragment/userinfo/escaping/scheme and duplicates
# were all silent.

test_that("an index child <loc> gets the per-loc protocol rules", {
  out <- validate_index_locs(
    index_children(
      c("https://example.com/a.xml", "https://example.com/b.xml#part"),
      c(NA_character_, NA_character_)
    ),
    base
  )
  expect_identical(nrow(out), 1L)
  expect_identical(out$code, "PROTOCOL_URL_FRAGMENT")
  expect_identical(out$layer, "protocol")
  # The child URL itself contains a `#`. Encoded as %23 it can no longer be
  # mistaken for the ref's own fragment delimiter — the defect the encoding rule
  # exists to fix.
  expect_identical(
    out$subject_ref,
    paste0(base, "#index-child:2:https%3A%2F%2Fexample.com%2Fb.xml%23part")
  )
})

test_that("a duplicate index child is reported, not silently deduped", {
  dup <- "https://example.com/d.xml"
  out <- validate_index_locs(
    index_children(c(dup, dup), c(NA_character_, NA_character_)),
    base
  )
  expect_identical(out$code, "PROTOCOL_DUPLICATE_LOC")
  expect_identical(out$severity, "warning")
  # The ordinal is what makes this addressable at all: both occurrences carry
  # the same child URL, so a URL-only ref could not say which one is the repeat.
  # This finding is about the SECOND occurrence.
  expect_identical(
    out$subject_ref,
    paste0(base, "#index-child:2:", ref_encode_payload(dup))
  )
})

test_that("index children that differ only canonically are EQUIVALENT", {
  out <- validate_index_locs(
    index_children(
      c("https://example.com/e.xml", "https://EXAMPLE.com/e.xml"),
      c(NA_character_, NA_character_)
    ),
    base
  )
  expect_identical(out$code, "PROTOCOL_URL_EQUIVALENT")
})

test_that("a clean index child produces nothing", {
  out <- validate_index_locs(
    index_children("https://example.com/a.xml", NA_character_),
    base
  )
  expect_identical(nrow(out), 0L)
  expect_named(out, names(empty_protocol_findings()))
})

test_that("an index with no children produces no <loc> findings", {
  out <- validate_index_locs(
    index_children(character(0), character(0)),
    base
  )
  expect_identical(nrow(out), 0L)
})

test_that("index-child <loc> scope is never judged on the page-scope axis", {
  # sitemap-spec 12.2b (index-child scope, INDEX_CHILD_OUT_OF_SCOPE) is a
  # SEPARATE axis from 12.2 (page scope, PROTOCOL_URL_OUT_OF_SCOPE) and the two
  # are never collapsed. validate_index_locs() passes sitemap_url = NA, which
  # makes the page-scope evaluator inert by construction.
  out <- validate_index_locs(
    index_children("https://elsewhere.example.org/c.xml", NA_character_),
    base,
    ruleset = findings_ruleset_spec("google", ruleset_context())
  )
  expect_false("PROTOCOL_URL_OUT_OF_SCOPE" %in% out$code)
})

test_that("index-child refs are remapped by position, not by parsing", {
  # index_child_refs() rebuilds the mapping the same way protocol_url_finding()
  # composes a ref, so the two cannot drift. A ref with no matching child
  # position yields NA rather than a silently wrong child.
  locs <- c("https://example.com/a.xml", "https://example.com/b.xml")
  out <- index_child_refs(
    paste0(base, c("#entry:2", "#entry:1", "#entry:9")),
    locs,
    base
  )
  # The entry ordinal carries over into the index-child fragment rather than
  # being discarded: entry 2 becomes index-child 2.
  expect_identical(
    out,
    c(
      paste0(base, "#index-child:2:", ref_encode_payload(locs[[2L]])),
      paste0(base, "#index-child:1:", ref_encode_payload(locs[[1L]])),
      NA_character_
    )
  )
})

test_that("a datetime lastmod without a timezone is invalid", {
  out <- validate_protocol(
    rows_with_lastmod("https://example.com/a", "2004-12-23T18:00:15"),
    sitemap_url = sm_url
  )
  expect_true("PROTOCOL_LASTMOD_INVALID" %in% out$code)
})

test_that("a date-only lastmod produces strict-only info DATE_ONLY", {
  out <- validate_protocol(
    rows_with_lastmod("https://example.com/a", "2004-12-23"),
    sitemap_url = sm_url
  )
  do <- out[out$code == "PROTOCOL_LASTMOD_DATE_ONLY", ]
  expect_identical(nrow(do), 1L)
  expect_identical(do$severity, "info")
  expect_true(do$is_strict_only)
  expect_false("PROTOCOL_LASTMOD_INVALID" %in% out$code)
})

test_that("a full datetime lastmod is clean and not flagged date-only", {
  out <- validate_protocol(
    rows_with_lastmod("https://example.com/a", "2004-12-23T18:00:15+00:00"),
    sitemap_url = sm_url
  )
  expect_false(any(grepl("LASTMOD", out$code, fixed = TRUE)))
})

test_that("an absent lastmod (NA in the faithful column) is not flagged", {
  out <- validate_protocol(
    rows_with_lastmod(
      c("https://example.com/a", "https://example.com/b"),
      c(NA_character_, NA_character_)
    ),
    sitemap_url = sm_url
  )
  expect_false(any(grepl("LASTMOD", out$code, fixed = TRUE)))
})

# --- corpus-level lastmod heuristics ---------------------------------------

test_that("uniformly identical lastmods produce ALL_IDENTICAL (warning)", {
  out <- validate_protocol(
    sitemap_rows(
      loc = c(
        "https://example.com/a",
        "https://example.com/b",
        "https://example.com/c"
      ),
      lastmod = rep("2024-01-01T00:00:00Z", 3L)
    ),
    sitemap_url = sm_url
  )
  ai <- out[out$code == "PROTOCOL_LASTMOD_ALL_IDENTICAL", ]
  expect_identical(nrow(ai), 1L)
  expect_identical(ai$severity, "warning")
  expect_identical(ai$subject_type, "document")
})

test_that("varied lastmods do not trip ALL_IDENTICAL", {
  out <- validate_protocol(
    sitemap_rows(
      loc = c("https://example.com/a", "https://example.com/b"),
      lastmod = c("2024-01-01", "2024-06-01")
    ),
    sitemap_url = sm_url
  )
  expect_false("PROTOCOL_LASTMOD_ALL_IDENTICAL" %in% out$code)
})

test_that("a single dated entry is too small a corpus to flag", {
  out <- validate_protocol(
    sitemap_rows(
      loc = "https://example.com/a",
      lastmod = "2024-01-01"
    ),
    sitemap_url = sm_url
  )
  expect_false("PROTOCOL_LASTMOD_ALL_IDENTICAL" %in% out$code)
})

test_that("lastmods clustered at fetch time produce LOOKS_GENERATED (info)", {
  fetched <- as.POSIXct("2024-01-01T12:00:00", tz = "UTC")
  out <- validate_protocol(
    sitemap_rows(
      loc = c("https://example.com/a", "https://example.com/b"),
      lastmod = c("2024-01-01T11:59:00Z", "2024-01-01T11:58:00Z")
    ),
    sitemap_url = sm_url,
    fetched_at = fetched
  )
  lg <- out[out$code == "PROTOCOL_LASTMOD_LOOKS_GENERATED", ]
  expect_identical(nrow(lg), 1L)
  expect_identical(lg$severity, "info")
})

test_that("LOOKS_GENERATED is skipped without a fetch time", {
  out <- validate_protocol(
    sitemap_rows(
      loc = c("https://example.com/a", "https://example.com/b"),
      lastmod = c("2024-01-01T11:59:00Z", "2024-01-01T11:58:00Z")
    ),
    sitemap_url = sm_url
  )
  expect_false("PROTOCOL_LASTMOD_LOOKS_GENERATED" %in% out$code)
})

test_that("lastmods far from fetch time do not look generated", {
  fetched <- as.POSIXct("2024-06-01T12:00:00", tz = "UTC")
  out <- validate_protocol(
    sitemap_rows(
      loc = c("https://example.com/a", "https://example.com/b"),
      lastmod = c("2020-01-01", "2021-01-01")
    ),
    sitemap_url = sm_url,
    fetched_at = fetched
  )
  expect_false("PROTOCOL_LASTMOD_LOOKS_GENERATED" %in% out$code)
})

# --- combined shape + determinism ------------------------------------------

test_that("count, field, and corpus findings combine in one tibble", {
  rows <- sitemap_rows(
    loc = c("https://example.com/a", "https://example.com/b"),
    changefreq = c("daily", "sometimes"),
    priority = c(0.5, 2),
    lastmod = c("2024-01-01", "2024-01-01")
  )
  out <- validate_protocol(
    rows,
    sitemap_url = sm_url,
    byte_size = 60 * 1024^2,
    limits = protocol_limits(max_url_count = 1L)
  )
  expect_setequal(
    out$code,
    c(
      "PROTOCOL_URL_COUNT_EXCEEDED",
      "PROTOCOL_SIZE_EXCEEDED",
      "PROTOCOL_PRIORITY_OUT_OF_RANGE",
      "PROTOCOL_CHANGEFREQ_INVALID",
      "PROTOCOL_LASTMOD_DATE_ONLY",
      "PROTOCOL_LASTMOD_ALL_IDENTICAL"
    )
  )
  expect_identical(unique(out$layer), "protocol")
})

test_that("D.2 rules are deterministic across repeated calls", {
  rows <- sitemap_rows(
    loc = c("https://example.com/a", "https://example.com/b"),
    changefreq = c("daily", "nope"),
    priority = c(0.5, 2),
    lastmod = c("bad", "2024-01-01")
  )
  call <- function() {
    validate_protocol(
      rows,
      sitemap_url = sm_url,
      byte_size = 60 * 1024^2
    )
  }
  expect_identical(call(), call())
})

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

test_that("a standalone uppercase 2-letter token reads as region-only", {
  expect_identical(classify_hreflang_token("US"), "HREFLANG_FORMAT_INVALID")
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
  # A standalone miscased lang must be mixed-case to read as a lang; an
  # all-uppercase standalone 2-letter is region-only (covered above).
  for (tok in c("En", "en-us", "EN-US", "en-latn", "en-LATN-US")) {
    expect_identical(
      classify_hreflang_token(tok),
      "HREFLANG_NONSTANDARD_CASE"
    )
  }
})

test_that("malformed x-default near misses are XDEFAULT_INVALID", {
  for (tok in c("X-DEFAULT", "x_default", "X_Default", " x-default")) {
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
  cc <- hreflang_codes(list(alt("en"), alt("X-DEFAULT")))
  expect_true("HREFLANG_XDEFAULT_INVALID" %in% cc)
  expect_false("HREFLANG_XDEFAULT_MISSING" %in% cc)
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
  expected <- paste0("hreflang '", token, "' duplicates link 2 in this <url>.")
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

# --- D.4 extension field rules (image / video / news) ----------------------

# Build as_list()-shaped extension nodes: a leaf child is list("text"); an
# element is a (possibly repeat-named) named list of children; XML attributes
# are R attributes.
leaf <- function(text) list(as.character(text))
leaf_attr <- function(text, ...) {
  x <- leaf(text)
  a <- list(...)
  for (nm in names(a)) {
    attr(x, nm) <- a[[nm]]
  }
  x
}

test_that("ext_child_text is NA for an empty or non-character child", {
  expect_identical(ext_child_text(list(title = list()), "title"), NA_character_)
  expect_identical(
    ext_child_text(list(title = list(123L)), "title"),
    NA_character_
  )
})

test_that("ext_child_attr is NULL when the named child is absent", {
  expect_null(ext_child_attr(list(title = leaf("x")), "loc", "type"))
})

# A minimally-valid <video:video> element; override/add children via `...`.
# A flat (non-recursive) merge so leaf lists are replaced wholesale and repeated
# child names (e.g. several `tag`s) are preserved.
mk_video <- function(...) {
  base_children <- list(
    thumbnail_loc = leaf("https://e.com/t.jpg"),
    title = leaf("Title"),
    description = leaf("Desc"),
    content_loc = leaf("https://e.com/v.mp4")
  )
  overrides <- list(...)
  kept <- base_children[!names(base_children) %in% names(overrides)]
  c(kept, overrides)
}

# A minimally-valid <news:news> element; override via `...`.
mk_news <- function(language = "en", publication_date = "2024-01-01") {
  list(
    publication = list(name = leaf("Pub"), language = leaf(language)),
    publication_date = leaf(publication_date),
    title = leaf("Headline")
  )
}

# A one-row tibble with the given list of extension elements on `column`.
rows_with_ext <- function(column, els, loc = "https://example.com/a") {
  args <- list(loc = loc)
  args[[column]] <- list(els)
  do.call(sitemap_rows, args)
}

ext_codes <- function(column, els) {
  validate_extensions(rows_with_ext(column, els), base, protocol_limits())$code
}

# --- image ------------------------------------------------------------------

test_that("an image set within the per-URL cap produces no findings", {
  imgs <- rep(list(list(loc = leaf("https://e.com/i.jpg"))), 1000L)
  expect_identical(
    nrow(validate_extensions(
      rows_with_ext("images", imgs),
      base,
      protocol_limits()
    )),
    0L
  )
})

test_that("more than 1000 images per URL is PROTOCOL_IMAGE_COUNT_EXCEEDED", {
  imgs <- rep(list(list(loc = leaf("https://e.com/i.jpg"))), 1001L)
  out <- validate_extensions(
    rows_with_ext("images", imgs),
    base,
    protocol_limits()
  )
  expect_identical(out$code, "PROTOCOL_IMAGE_COUNT_EXCEEDED")
  expect_identical(out$subject_ref, paste0(base, "#entry:1"))
})

test_that("the image cap is configurable via limits", {
  imgs <- rep(list(list(loc = leaf("https://e.com/i.jpg"))), 3L)
  out <- validate_extensions(
    rows_with_ext("images", imgs),
    base,
    protocol_limits(max_images_per_url = 2L)
  )
  expect_identical(out$code, "PROTOCOL_IMAGE_COUNT_EXCEEDED")
})

# --- video ------------------------------------------------------------------

test_that("a clean video produces no findings", {
  expect_length(ext_codes("video", list(mk_video())), 0L)
})

test_that("a video with neither player_loc nor content_loc is flagged", {
  # Not expressible in XSD 1.0 (each is individually optional), so the protocol
  # layer is the only place this can be caught.
  v <- mk_video()
  v <- v[names(v) != "content_loc"]
  expect_identical(
    ext_codes("video", list(v)),
    "PROTOCOL_VIDEO_FIELD_INVALID"
  )
})

test_that("either player_loc or content_loc alone satisfies the one-of rule", {
  content_only <- mk_video()
  expect_length(ext_codes("video", list(content_only)), 0L)

  player_only <- mk_video()
  player_only <- player_only[names(player_only) != "content_loc"]
  player_only$player_loc <- leaf("https://e.com/player")
  expect_length(ext_codes("video", list(player_only)), 0L)

  both <- mk_video(player_loc = leaf("https://e.com/player"))
  expect_length(ext_codes("video", list(both)), 0L)
})

test_that("an out-of-range or non-integer duration is flagged", {
  for (d in c("0", "40000", "40.5", "abc")) {
    cc <- ext_codes("video", list(mk_video(duration = leaf(d))))
    expect_identical(cc, "PROTOCOL_VIDEO_FIELD_INVALID")
  }
})

test_that("a valid duration at the bounds passes", {
  for (d in c("1", "28800")) {
    expect_length(ext_codes("video", list(mk_video(duration = leaf(d)))), 0L)
  }
})

test_that("an out-of-range rating is flagged", {
  for (r in c("6.0", "-1", "abc")) {
    expect_identical(
      ext_codes("video", list(mk_video(rating = leaf(r)))),
      "PROTOCOL_VIDEO_FIELD_INVALID"
    )
  }
})

test_that("a valid rating at the bounds passes", {
  for (r in c("0.0", "5.0")) {
    expect_length(ext_codes("video", list(mk_video(rating = leaf(r)))), 0L)
  }
})

test_that("more than 32 video tags is flagged and configurable", {
  tags <- stats::setNames(
    rep(list(leaf("t")), 33L),
    rep("tag", 33L)
  )
  v <- do.call(mk_video, tags)
  expect_identical(
    ext_codes("video", list(v)),
    "PROTOCOL_VIDEO_FIELD_INVALID"
  )
  out <- validate_extensions(
    rows_with_ext("video", list(v)),
    base,
    protocol_limits(max_video_tags = 50L)
  )
  expect_identical(nrow(out), 0L)
})

test_that("a too-long video description is flagged", {
  long <- strrep("x", 2049L)
  expect_identical(
    ext_codes("video", list(mk_video(description = leaf(long)))),
    "PROTOCOL_VIDEO_FIELD_INVALID"
  )
})

test_that("a bad enum-like video value is flagged, a good one passes", {
  expect_identical(
    ext_codes("video", list(mk_video(family_friendly = leaf("maybe")))),
    "PROTOCOL_VIDEO_FIELD_INVALID"
  )
  expect_length(
    ext_codes("video", list(mk_video(live = leaf("yes")))),
    0L
  )
})

test_that("restriction/platform need a valid relationship attribute", {
  expect_identical(
    ext_codes("video", list(mk_video(restriction = leaf("US")))),
    "PROTOCOL_VIDEO_FIELD_INVALID"
  )
  expect_length(
    ext_codes(
      "video",
      list(mk_video(
        restriction = leaf_attr("US", relationship = "allow")
      ))
    ),
    0L
  )
  expect_identical(
    ext_codes(
      "video",
      list(mk_video(
        platform = leaf_attr("web", relationship = "maybe")
      ))
    ),
    "PROTOCOL_VIDEO_FIELD_INVALID"
  )
})

test_that("multiple video violations yield multiple findings", {
  v <- mk_video(duration = leaf("0"), rating = leaf("9"))
  out <- validate_extensions(
    rows_with_ext("video", list(v)),
    base,
    protocol_limits()
  )
  expect_identical(nrow(out), 2L)
  expect_identical(unique(out$code), "PROTOCOL_VIDEO_FIELD_INVALID")
  expect_identical(out$subject_ref[1], paste0(base, "#entry:1:video:1"))
})

# --- news -------------------------------------------------------------------

test_that("a clean news element produces no findings", {
  expect_length(ext_codes("news", list(mk_news())), 0L)
})

test_that("valid news languages pass, invalid ones are flagged", {
  for (lang in c("en", "eng", "zh-cn", "zh-tw")) {
    expect_length(ext_codes("news", list(mk_news(language = lang))), 0L)
  }
  for (lang in c("english", "e", "EN")) {
    expect_identical(
      ext_codes("news", list(mk_news(language = lang))),
      "PROTOCOL_NEWS_FIELD_INVALID"
    )
  }
})

test_that("an invalid news publication_date is flagged", {
  expect_identical(
    ext_codes("news", list(mk_news(publication_date = "not-a-date"))),
    "PROTOCOL_NEWS_FIELD_INVALID"
  )
  expect_length(
    ext_codes(
      "news",
      list(
        mk_news(publication_date = "2024-01-01T12:00:00Z")
      )
    ),
    0L
  )
})

test_that("news field findings are scoped to the entry and member", {
  out <- validate_extensions(
    rows_with_ext("news", list(mk_news(language = "english"))),
    base,
    protocol_limits()
  )
  expect_identical(out$subject_ref, paste0(base, "#entry:1:news:1"))
})

test_that("more than 1000 news entries per file is a document finding", {
  # Spread 1001 news entries across two URLs to prove the count is per-file.
  rows <- sitemap_rows(
    loc = c("https://example.com/a", "https://example.com/b"),
    news = list(
      rep(list(mk_news()), 600L),
      rep(list(mk_news()), 401L)
    )
  )
  out <- validate_extensions(rows, base, protocol_limits())
  cc <- out[out$code == "PROTOCOL_NEWS_COUNT_EXCEEDED", ]
  expect_identical(nrow(cc), 1L)
  expect_identical(cc$subject_type, "document")
  expect_identical(cc$subject_ref, base)
})

# --- integration + determinism ---------------------------------------------

test_that("validate_protocol wires in the extension rules", {
  rows <- sitemap_rows(
    loc = "https://example.com/a",
    video = list(list(mk_video(duration = leaf("0"))))
  )
  out <- validate_protocol(rows, sitemap_url = sm_url)
  expect_true("PROTOCOL_VIDEO_FIELD_INVALID" %in% out$code)
})

test_that("rows without extension data produce no extension findings", {
  out <- validate_extensions(
    sitemap_rows(loc = c("https://example.com/a", "https://example.com/b")),
    base,
    protocol_limits()
  )
  expect_identical(nrow(out), 0L)
})

test_that("extension rules are deterministic across repeated calls", {
  rows <- sitemap_rows(
    loc = "https://example.com/a",
    video = list(list(mk_video(rating = leaf("9")))),
    news = list(list(mk_news(language = "english")))
  )
  call <- function() validate_extensions(rows, base, protocol_limits())
  expect_identical(call(), call())
})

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

test_that("a text line with a bad port is PROTOCOL_URL_BAD_PORT", {
  got <- lapply(port_locs, txt_codes)
  expect_identical(got[[1L]], "PROTOCOL_URL_BAD_PORT")
  expect_identical(got[[2L]], "PROTOCOL_URL_BAD_PORT")
  expect_identical(got[[3L]], character(0))
  expect_identical(got[[4L]], "PROTOCOL_URL_BAD_PORT")
  expect_identical(got[[5L]], "PROTOCOL_URL_NO_HOST")
  out <- validate_text_protocol(
    "https://example.com/a\nhttps://example.com:99999/b",
    base
  )
  expect_identical(out$severity, "error")
  expect_identical(out$subject_ref, paste0(base, "#line:2"))
})

test_that("a text line's bad port reads the authority as WHATWG does", {
  for (k in seq_along(slash_locs)) {
    expect_identical(
      txt_codes(slash_locs[[k]]),
      slash_codes[[k]],
      info = slash_locs[[k]]
    )
  }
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

test_that("a repeated line is a warning PROTOCOL_DUPLICATE_LOC", {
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
  expect_identical(out$severity, "warning")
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

test_that("a case-only difference is not a byte-identical duplicate", {
  # No PROTOCOL_URL_EQUIVALENT tier on the text path (see the producer's note),
  # so a non-identical repeat is simply not reported.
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
  expect_false("PROTOCOL_URL_EQUIVALENT" %in% out$code)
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

# --- D.6 classification diagnostics: unsupported input ---------------------

test_that("an unsupported root yields a classification UNSUPPORTED_ROOT", {
  out <- validate_protocol(
    empty_sitemap_rows(),
    subject_ref = base,
    source_meta = source_meta(unsupported_root = "rss")
  )
  ur <- out[out$code == "UNSUPPORTED_ROOT", ]
  expect_identical(nrow(ur), 1L)
  expect_identical(ur$layer, "classification")
  expect_identical(ur$severity, "error")
  expect_identical(ur$subject_type, "source")
  expect_identical(ur$subject_ref, base)
  expect_match(ur$message, "<rss>")
})

test_that("HTML at a sitemap URL yields UNSUPPORTED_HTML_MASQUERADE", {
  out <- validate_protocol(
    empty_sitemap_rows(),
    subject_ref = base,
    source_meta = source_meta(html_masquerade = TRUE)
  )
  hm <- out[out$code == "UNSUPPORTED_HTML_MASQUERADE", ]
  expect_identical(nrow(hm), 1L)
  expect_identical(hm$layer, "classification")
  expect_identical(hm$severity, "error")
})

test_that("feed children each yield an index-child UNSUPPORTED_FEED", {
  children <- c("https://example.com/feed.xml", "https://example.com/atom")
  out <- validate_protocol(
    empty_sitemap_rows(),
    subject_ref = base,
    source_meta = source_meta(feed_children = children)
  )
  uf <- out[out$code == "UNSUPPORTED_FEED", ]
  expect_identical(nrow(uf), 2L)
  expect_true(all(uf$subject_type == "index-child"))
  # Ordinal `-`: these come from the traversal problems table, which records a
  # child that may sit arbitrarily deep BELOW `base`, so its position in the
  # base document does not exist to be recorded.
  expect_identical(
    uf$subject_ref,
    paste0(base, "#index-child:-:", ref_encode_payload(children))
  )
})

test_that("diagnostics are produced even with no rows", {
  out <- validate_protocol(
    empty_sitemap_rows(),
    subject_ref = base,
    source_meta = source_meta(unsupported_root = "feed")
  )
  expect_identical(out$code, "UNSUPPORTED_ROOT")
})

test_that("no source_meta yields no classification diagnostics", {
  out <- validate_protocol(rows_for("https://example.com/a"))
  expect_false(any(out$layer == "classification"))
  expect_false(any(grepl("^UNSUPPORTED_|^ENCODING_", out$code)))
})

test_that("an all-default source_meta yields no diagnostics", {
  out <- validate_protocol(
    empty_sitemap_rows(),
    subject_ref = base,
    source_meta = source_meta()
  )
  expect_identical(nrow(out), 0L)
})

test_that("diagnostics co-exist with protocol findings over real rows", {
  out <- validate_protocol(
    sitemap_rows(loc = "https://example.com/a", changefreq = "fortnightly"),
    subject_ref = base,
    source_meta = source_meta(
      bom_encoding = "UTF-8",
      declared_encoding = "UTF-16"
    )
  )
  expect_true("PROTOCOL_CHANGEFREQ_INVALID" %in% out$code)
  expect_true("ENCODING_BOM_DECLARATION_CONFLICT" %in% out$code)
  expect_setequal(out$layer, c("protocol", "classification"))
})

# --- D.6 classification diagnostics: encoding conflicts --------------------

# The conflict rows only. `validate_encoding()` also produces the UTF-8
# conformance and BOM-presence codes, which are about the document rather than
# about two signals disagreeing and are covered in test-encoding-facts.R. These
# tests are about the CONFLICT predicate, so they look at nothing else — a
# non-UTF-8 BOM necessarily accompanies most conflict cases and would otherwise
# be asserted over and over here for no gain.
enc_conflicts <- function(out) out[endsWith(out$code, "CONFLICT"), ]

test_that("BOM vs XML declaration is the specialized conflict (info)", {
  out <- enc_conflicts(validate_encoding(
    source_meta(bom_encoding = "UTF-8", declared_encoding = "UTF-16"),
    base
  ))
  expect_identical(out$code, "ENCODING_BOM_DECLARATION_CONFLICT")
  expect_identical(out$severity, "info")
  expect_false(out$is_strict_only)
  expect_identical(out$layer, "classification")
})

test_that("an HTTP-charset disagreement is the general ENCODING_CONFLICT", {
  out <- enc_conflicts(validate_encoding(
    source_meta(declared_encoding = "UTF-8", http_charset = "ISO-8859-1"),
    base
  ))
  expect_identical(out$code, "ENCODING_CONFLICT")
  expect_identical(out$severity, "info")
})

test_that("a three-way mismatch emits both encoding findings", {
  out <- enc_conflicts(validate_encoding(
    source_meta(
      bom_encoding = "UTF-16",
      declared_encoding = "UTF-8",
      http_charset = "UTF-8"
    ),
    base
  ))
  expect_setequal(
    out$code,
    c("ENCODING_BOM_DECLARATION_CONFLICT", "ENCODING_CONFLICT")
  )
})

test_that("equivalent encoding spellings do not conflict", {
  out <- validate_encoding(
    source_meta(
      bom_encoding = "UTF-8",
      declared_encoding = "utf8",
      http_charset = "utf-8"
    ),
    base
  )
  # All three agree AND all three are UTF-8, so nothing at all is reported
  # except the mark's own presence.
  expect_identical(out$code, "ENCODING_BOM_DETECTED")
})

# --- SITE-zarjabyz: the comparison is family-aware ------------------------

test_that("a byte-order-neutral declaration matches either UTF-16 BOM", {
  # XML 1.0 §4.3.3: a UTF-16 entity must begin with a BOM, and it is the MARK,
  # not the declaration, that fixes the byte order. encoding="UTF-16" plus a
  # UTF-16 BOM is therefore the canonical form, not a conflict.
  for (bom in c("UTF-16LE", "UTF-16BE")) {
    out <- validate_encoding(
      source_meta(bom_encoding = bom, declared_encoding = "UTF-16"),
      base
    )
    expect_identical(nrow(enc_conflicts(out)), 0L)
  }
})

test_that("a byte-order-specific declaration still conflicts with the BOM", {
  out <- enc_conflicts(validate_encoding(
    source_meta(bom_encoding = "UTF-16LE", declared_encoding = "UTF-16BE"),
    base
  ))
  expect_identical(out$code, "ENCODING_BOM_DECLARATION_CONFLICT")
})

test_that("UTF-32 compares on the same terms as UTF-16", {
  neutral <- validate_encoding(
    source_meta(bom_encoding = "UTF-32LE", declared_encoding = "UTF-32"),
    base
  )
  expect_identical(nrow(enc_conflicts(neutral)), 0L)
  crossed <- enc_conflicts(validate_encoding(
    source_meta(bom_encoding = "UTF-32LE", declared_encoding = "UTF-32BE"),
    base
  ))
  expect_identical(crossed$code, "ENCODING_BOM_DECLARATION_CONFLICT")
})

test_that("the HTTP-charset arm is family-aware too", {
  ok <- validate_encoding(
    source_meta(bom_encoding = "UTF-16LE", http_charset = "UTF-16"),
    base
  )
  expect_identical(nrow(enc_conflicts(ok)), 0L)
  crossed <- enc_conflicts(validate_encoding(
    source_meta(bom_encoding = "UTF-16LE", http_charset = "UTF-16BE"),
    base
  ))
  expect_identical(crossed$code, "ENCODING_CONFLICT")
})

test_that("a compatible declaration leaves the resolved encoding alone", {
  # Only the finding goes away; the BOM still wins the resolution cascade, so
  # the resolved label keeps naming the byte order the document actually has.
  meta <- source_meta(bom_encoding = "UTF-16LE", declared_encoding = "UTF-16")
  expect_identical(
    resolve_encoding(
      norm_encoding(meta$bom_encoding),
      norm_encoding(meta$declared_encoding),
      NA_character_,
      meta
    ),
    "UTF-16LE"
  )
})

test_that("only UTF-16/UTF-32 labels split off a byte-order suffix", {
  # Guard against over-widening: an unrelated label that happens to end in
  # "le"/"be" is its own family and must not compare equal to its stem.
  expect_identical(encoding_family("utf8")$family, "utf8")
  expect_true(is.na(encoding_family("utf8")$order))
  expect_identical(encoding_family("shiftjisbe")$family, "shiftjisbe")
  expect_true(encoding_conflict("shiftjis", "shiftjisbe"))
  expect_true(is.na(encoding_family(NA_character_)$family))
})

test_that("a single encoding signal never conflicts", {
  out <- validate_encoding(source_meta(declared_encoding = "UTF-8"), base)
  expect_identical(nrow(out), 0L)
})

test_that("NULL source_meta producers return empty classification findings", {
  expect_identical(nrow(validate_classification(NULL, base)), 0L)
  expect_identical(nrow(validate_encoding(NULL, base)), 0L)
})

test_that("HTTP charset alone resolves encoding without a conflict", {
  # bom + declaration both absent: resolution falls through to the HTTP-charset
  # branch and, with a single signal, emits no finding.
  out <- validate_encoding(source_meta(http_charset = "UTF-8"), base)
  expect_identical(nrow(out), 0L)
})

test_that("NA / empty feed children are skipped", {
  out <- validate_classification(
    source_meta(feed_children = c(NA_character_, "")),
    base
  )
  expect_identical(nrow(out), 0L)
})

test_that("encoding normalization helpers handle absent input", {
  # norm_encoding maps missing input to NA; encoding_signal_label renders it as
  # the literal "absent" for diagnostic messages.
  expect_true(is.na(norm_encoding(NULL)))
  expect_true(is.na(norm_encoding(character(0))))
  expect_identical(encoding_signal_label(NULL), "absent")
  expect_identical(encoding_signal_label(character(0)), "absent")
})

test_that("classification diagnostics are deterministic across calls", {
  meta <- source_meta(
    unsupported_root = "rss",
    feed_children = c("https://example.com/a", "https://example.com/b"),
    bom_encoding = "UTF-8",
    declared_encoding = "UTF-16"
  )
  call <- function() {
    validate_protocol(
      empty_sitemap_rows(),
      subject_ref = base,
      source_meta = meta
    )
  }
  expect_identical(call(), call())
})

test_that("the baseline establishes authority from its own evidence set", {
  # sitemaps.org accepts the cross-submit mechanisms; the google arm is tested
  # separately because it additionally gates on the submission channel.
  spec <- list(
    ruleset = "sitemaps.org",
    context = list(authority_evidence = "same_location_default")
  )
  expect_true(loc_authority_established(spec))
})

test_that("a verified property set with no scope covers nothing", {
  # Authority is established, but without a bound property there is no host to
  # compare against, so coverage is withheld rather than assumed.
  spec <- list(
    ruleset = "google",
    context = list(
      authority_evidence = "verified_property_set",
      submission_channel = "search_console_api",
      property_scope = NA_character_
    )
  )
  expect_identical(
    loc_authority_covers(spec, c("https://a.example", "https://b.example")),
    c(FALSE, FALSE)
  )
})

# --- SITE-koqdjmte: the subject_ref grammar --------------------------------

test_that("the base keeps the document's actual scheme", {
  # Defect 1 of the old grammar: it stripped the scheme, so an http and an
  # https document collapsed onto one ref — two documents, one identity.
  http <- sitemap_subject_ref("http://example.com/s.xml")
  https <- sitemap_subject_ref("https://example.com/s.xml")

  expect_identical(http, "http://example.com/s.xml")
  expect_identical(https, "https://example.com/s.xml")
  expect_false(identical(http, https))
})

test_that("a local path is used verbatim as the base", {
  # Not dressed up as file://: a relative path has no correct authority form and
  # an absolute one would make the ref machine-dependent.
  expect_identical(
    sitemap_subject_ref("/var/tmp/sitemap.xml"),
    "/var/tmp/sitemap.xml"
  )
  expect_identical(sitemap_subject_ref("a/b/sitemap.xml"), "a/b/sitemap.xml")
})

test_that("an absent base stays NA", {
  expect_identical(sitemap_subject_ref(NA_character_), NA_character_)
  expect_identical(sitemap_subject_ref(""), NA_character_)
  expect_identical(sitemap_subject_ref(NULL), NA_character_)
})

test_that("payload encoding keeps only the unreserved set", {
  expect_identical(ref_encode_payload("abcXYZ090-._~"), "abcXYZ090-._~")
  expect_identical(
    ref_encode_payload("https://a.example/p?q=1&r=2#f"),
    "https%3A%2F%2Fa.example%2Fp%3Fq%3D1%26r%3D2%23f"
  )
  # Uppercase hex per RFC 3986 §2.1, over UTF-8 bytes for a non-ASCII payload.
  expect_identical(ref_encode_payload("café"), "caf%C3%A9")
  expect_identical(ref_encode_payload(" "), "%20")
})

test_that("payload encoding is vectorized and NA-preserving", {
  expect_identical(
    ref_encode_payload(c("a/b", NA_character_, "c")),
    c("a%2Fb", NA_character_, "c")
  )
  expect_identical(ref_encode_payload(character(0)), character(0))
})

test_that("an already-encoded payload is encoded again, not passed through", {
  # utils::URLencode() returns its input unchanged when it already contains a
  # %XX, which would make encoding non-total and the ref ambiguous again. The
  # rule here is unconditional: `%` is not unreserved, so it becomes %25.
  expect_identical(ref_encode_payload("a%2Fb"), "a%252Fb")
})

test_that("an index-child ref carries the ordinal and the encoded child", {
  expect_identical(
    index_child_subject_ref("https://example.com/i.xml", 3L, "https://a/b.xml"),
    "https://example.com/i.xml#index-child:3:https%3A%2F%2Fa%2Fb.xml"
  )
})

test_that("two duplicate children get distinguishable refs", {
  # Defect 3: a child URL alone cannot address which occurrence is meant.
  dup <- "https://example.com/d.xml"
  refs <- index_child_subject_ref("https://e/i.xml", 1:2, c(dup, dup))

  expect_length(unique(refs), 2L)
})

test_that("an unestablished ordinal renders as a dash, not as blank", {
  expect_identical(
    index_child_subject_ref("https://e/i.xml", NA_integer_, "https://a/b.xml"),
    "https://e/i.xml#index-child:-:https%3A%2F%2Fa%2Fb.xml"
  )
})

test_that("a ref splits back into base, kind and payload unambiguously", {
  # The whole point of rule 2. The child URL contains a `#` and a `:`, which
  # under the old unencoded grammar made this ref un-parseable.
  child <- "https://example.com/b.xml#part:2"
  ref <- index_child_subject_ref("https://example.com/i.xml", 7L, child)

  base <- sub("#.*$", "", ref)
  fragment <- sub("^[^#]*#", "", ref)
  parts <- strsplit(fragment, ":", fixed = TRUE)[[1L]]

  expect_identical(base, "https://example.com/i.xml")
  expect_identical(parts[[1L]], "index-child")
  expect_identical(parts[[2L]], "7")
  expect_length(parts, 3L)
})

test_that("a fragment-only ref survives an absent base", {
  expect_identical(
    index_child_subject_ref(NA_character_, 1L, "https://a/b.xml"),
    "#index-child:1:https%3A%2F%2Fa%2Fb.xml"
  )
})

test_that("port recovery preserves host boundaries and strips line breaks", {
  expect_identical(codes_for("https://example.com :80"), "PROTOCOL_URL_NO_HOST")
  for (sep in c("\n", "\r", "\t")) {
    loc <- paste0("https://example.com:65", sep, "536/")
    expect_identical(codes_for(loc), "PROTOCOL_URL_BAD_PORT")
  }
  expect_identical(
    codes_for("https://user:pw@u:p@example.com:80:90/"),
    "PROTOCOL_URL_BAD_PORT"
  )
})
