base <- "https://example.com/sitemap.xml"
sm_url <- "https://example.com/sitemap.xml"

rows_for <- function(loc) sitemap_rows(loc = loc)

codes_for <- function(loc, sitemap_url = NA_character_) {
  validate_protocol(rows_for(loc), sitemap_url = sitemap_url)$code
}

txt_codes <- function(text) validate_text_protocol(text, base)$code

test_that("authority collapses only the default port for each scheme", {
  parsed <- parse_url_adapter(c(
    "http://example.com:80/a",
    "https://example.com:443/b",
    "https://example.com:80/c"
  ))
  expect_identical(
    loc_authority(parsed),
    c("http://example.com", "https://example.com", "https://example.com:80")
  )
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

# The XML and text paths use the same port recovery cases.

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
