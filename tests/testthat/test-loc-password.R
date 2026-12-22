# Exercise both XML producers without following index children.
loc_repeats <- function(report) {
  codes <- c("PROTOCOL_DUPLICATE_LOC", "PROTOCOL_URL_EQUIVALENT")
  report[report$code %in% codes, ]
}

test_that("XML repeats name the first matching entry in document order", {
  loc <- c(
    "https://u:alpha@example.com/",
    "relative",
    "https://example.com/",
    "https://u:beta@example.com/",
    "https://u:beta@EXAMPLE.com/",
    "https://u:beta@EXAMPLE.com/",
    "https://u:alpha@example.com:443/",
    "https://:alpha@example.com/",
    "https://:@example.com/",
    "https://:alpha@EXAMPLE.com/",
    "https://u@example.com/",
    "https://u:@example.com/",
    "https://u:alpha@example.com/?q=1"
  )
  base <- "https://example.com/sitemap.xml"
  pos <- c(5L, 6L, 7L, 9L, 10L, 12L)
  first <- c(4L, 5L, 1L, 3L, 8L, 11L)
  rows <- sitemap_rows(loc = loc)
  expect_no_warning(urls <- validate_protocol(rows, sitemap_url = base))
  expect_no_warning(index <- validate_index_locs(rows, base))
  expect_false("PROTOCOL_URL_OUT_OF_SCOPE" %in% urls$code)
  expect_identical(
    loc_repeats(urls)$subject_ref,
    paste0(base, "#entry:", pos)
  )
  expect_identical(
    loc_repeats(index)$subject_ref,
    paste0(base, "#index-child:", pos, ":", ref_encode_payload(loc[pos]))
  )
  for (out in list(loc_repeats(urls), loc_repeats(index))) {
    expect_identical(
      out$code,
      ifelse(pos == 6L, "PROTOCOL_DUPLICATE_LOC", "PROTOCOL_URL_EQUIVALENT")
    )
    expect_identical(
      sub(".*entry ([0-9]+).*", "\\1", out$message),
      as.character(first)
    )
    expect_identical(vapply(out$evidence, `[[`, "", "excerpt"), loc[pos])
    expect_false(any(grepl("alpha|beta", out$message)))
    expect_named(out, names(empty_protocol_findings()))
  }
})

test_that("password escapes compare by parsed component on XML validation", {
  auth <- c(
    "u:mark%zz",
    "u:mark%ZZ",
    "u:Mark%zz",
    "u:mark%zz",
    "u:mark%7e",
    "u:mark%7E",
    "u:mark~",
    "u%3a%zz:a:b@c%zz",
    "u%3A%zz:a%3ab%40c%zz",
    "u%3A%zz:a:b@c%ZZ",
    "u:mark%z%aa",
    "u:mark%z%AA",
    "u:mark%Z%AA"
  )
  loc <- paste0("https://", auth, "@example.com/a@b?q=%xx@z")
  file <- tempfile(fileext = ".xml")
  on.exit(unlink(file))
  writeLines(
    c(
      '<urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">',
      paste0("<url><loc>", loc, "</loc></url>"),
      "</urlset>"
    ),
    file
  )
  check_report <- function() {
    expect_no_warning(report <- validate_sitemap(file))
    out <- loc_repeats(report)
    eq <- out[out$code == "PROTOCOL_URL_EQUIVALENT", ]
    expect_identical(nrow(eq), 3L)
    expect_setequal(vapply(eq$evidence, `[[`, "", "excerpt"), loc[c(6, 9, 12)])
    expect_false(any(grepl("mark|a%3Ab", eq$message, ignore.case = TRUE)))
  }
  check_report()
  parsed <- parse_url_adapter(loc)
  expect_named(parsed, url_adapter_cols)
  keys <- build_loc_key(parsed)
  expect_false(any(grepl("mark|a%3Ab", keys, ignore.case = TRUE)))

  # Keep the older parser's case conversion covered on development rurl.
  real <- rurl::safe_parse_urls
  local_mocked_bindings(
    safe_parse_urls = function(...) {
      parsed <- real(...)
      i <- !is.na(parsed$password)
      parsed$password[i] <- url_old_rurl_case(parsed$password[i])
      parsed
    },
    .package = "rurl"
  )
  check_report()
})
