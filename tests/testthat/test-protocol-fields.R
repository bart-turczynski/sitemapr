base <- "https://example.com/sitemap.xml"
sm_url <- "https://example.com/sitemap.xml"

rows_for <- function(loc) sitemap_rows(loc = loc)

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
  expect_identical(unique(pri$severity), "info")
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
  expect_identical(pri$severity, "info")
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
  expect_identical(cf$severity, "info")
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
  expect_identical(lm$severity, "warning")
  expect_identical(lm$subject_ref, paste0(base, "#entry:2"))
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

test_that("a year, a month and a day are not one identical lastmod", {
  codes <- function(lastmod) {
    loc <- sprintf("https://example.com/%d", seq_along(lastmod))
    validate_protocol(
      sitemap_rows(loc = loc, lastmod = lastmod),
      sitemap_url = sm_url
    )$code
  }
  code <- "PROTOCOL_LASTMOD_ALL_IDENTICAL"
  expect_false(code %in% codes(c("2024", "2024-01", "2024-01-01")))
  expect_true(code %in% codes(c("2024", " 2024 ", "2024")))
})

test_that("a message shows only the start of a long invalid value", {
  out <- validate_protocol(
    sitemap_rows(loc = "https://example.com/a", lastmod = strrep("x", 5000L)),
    sitemap_url = sm_url
  )
  message <- out$message[out$code == "PROTOCOL_LASTMOD_INVALID"]
  expect_match(message, "x...' is not a valid", fixed = TRUE)
  expect_lt(nchar(message), 300L)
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

test_that("the yandex tag limits start where Yandex says (#88)", {
  flagged <- function(loc = "https://example.com/a", ...) {
    out <- validate_tag_data_limits(
      sitemap_rows(loc = loc, ...),
      base = sm_url,
      ruleset = findings_ruleset_spec("yandex", ruleset_context())
    )
    nrow(out) == 1L
  }
  for (tag in c("lastmod", "changefreq", "priority")) {
    at <- function(n) {
      do.call(flagged, stats::setNames(list(strrep("1", n)), tag))
    }
    expect_false(at(100L))
    expect_true(at(101L))
  }
  # Bytes, not characters.
  expect_true(flagged(lastmod = strrep("\u00e9", 51L)))
  expect_false(flagged(lastmod = strrep("\u00e9", 50L)))

  loc <- function(n) paste0("https://ex.com/", strrep("a", n - 15L))
  expect_false(flagged(loc(1499L)))
  expect_true(flagged(loc(1500L)))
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
