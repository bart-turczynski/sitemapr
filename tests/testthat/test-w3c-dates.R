# Every date but an RSS one is read by the W3C note on date and time formats:
# its six forms are valid, and nothing else is (#92).

w3c_valid <- c(
  "2024" = "2024-01-01 00:00:00",
  "2024-02" = "2024-02-01 00:00:00",
  "2024-02-29" = "2024-02-29 00:00:00",
  "2024-02-29T10:20Z" = "2024-02-29 10:20:00",
  "2024-02-29T23:20-01:30" = "2024-03-01 00:50:00",
  "2024-02-29T10:20:30+02:00" = "2024-02-29 08:20:30",
  "2024-02-29T10:20:30.5Z" = "2024-02-29 10:20:30.5",
  "1969-12-31T23:59:59Z" = "1969-12-31 23:59:59"
)
w3c_invalid <- c(
  "2023-02-29",
  "2024-13",
  "2024-00",
  "2024-04-31",
  "24-01-01",
  "2024-1-1",
  "20240101",
  "2024-01-01T10:20",
  "2024-01-01T10Z",
  "2024-01-01T1:2:3Z",
  "2024-01-01T10:20:30",
  "2024-01-01 10:20:30Z",
  "2024-01-01t10:20:30Z",
  "2024-01-01T10:20:30z",
  "2024-01-01T10:20:30+0100",
  "2024-01-01T10:20:30+24:00",
  "2024-01-01T24:00:00Z",
  "2024-01-01T23:59:60Z",
  "2024-01-01T10:20.5Z",
  "2024-01-01T10:20:30.Z",
  "not-a-date"
)

test_that("parse_lastmod() reads the six W3C forms and no other", {
  expect_identical(
    parse_lastmod(names(w3c_valid)),
    as.POSIXct(unname(w3c_valid), tz = "UTC", format = "%Y-%m-%d %H:%M:%OS")
  )
  expect_true(all(is.na(parse_lastmod(c(w3c_invalid, "", NA)))))
  expect_identical(parse_lastmod(" 2024 \n"), parse_lastmod("2024-01-01"))
  expect_identical(parse_lastmod(character()), parse_lastmod("2024")[0L])
})

# A document that uses each date once.
w3c_doc <- function(kind, dates) {
  loc <- sprintf("https://example.com/%d", seq_along(dates))
  core <- 'xmlns="http://www.sitemaps.org/schemas/sitemap/0.9"'
  shape <- switch(
    kind,
    urlset = c(
      sprintf("<urlset %s>", core),
      "<url><loc>%s</loc><lastmod>%s</lastmod></url>",
      "</urlset>"
    ),
    index = c(
      sprintf("<sitemapindex %s>", core),
      "<sitemap><loc>%s</loc><lastmod>%s</lastmod></sitemap>",
      "</sitemapindex>"
    ),
    atom = c(
      '<feed xmlns="http://www.w3.org/2005/Atom">',
      '<entry><link href="%s"/><updated>%s</updated></entry>',
      "</feed>"
    ),
    news = c(
      sprintf(
        '<urlset %s xmlns:n="http://www.google.com/schemas/sitemap-news/0.9">',
        core
      ),
      paste0(
        "<url><loc>%s</loc><n:news><n:publication><n:name>N</n:name>",
        "<n:language>en</n:language></n:publication>",
        "<n:publication_date>%s</n:publication_date><n:title>T</n:title>",
        "</n:news></url>"
      ),
      "</urlset>"
    )
  )
  path <- withr::local_tempfile(fileext = ".xml", .local_envir = parent.frame())
  entries <- sprintf(shape[[2L]], loc, dates)
  writeLines(c(shape[[1L]], entries, shape[[3L]]), path)
  path
}

test_that("every dated place accepts exactly the W3C forms", {
  dates <- c(names(w3c_valid), w3c_invalid)
  codes <- c(
    urlset = "PROTOCOL_LASTMOD_INVALID",
    index = "PROTOCOL_LASTMOD_INVALID",
    atom = "PROTOCOL_LASTMOD_INVALID",
    news = "PROTOCOL_NEWS_FIELD_INVALID"
  )
  for (kind in names(codes)) {
    out <- validate_sitemap(w3c_doc(kind, dates), offline = TRUE)
    out <- out[out$code == codes[[kind]], ]
    entry <- sub(".*#(entry|index-child):([0-9]+).*", "\\2", out$subject_ref)
    # Google wants the day of a news date (#153).
    short <- if (kind == "news") 1:2
    expect_setequal(
      as.integer(entry),
      c(short, length(w3c_valid) + seq_along(w3c_invalid))
    )
  }
})

test_that("read_sitemap() keeps every date it accepts", {
  want <- parse_lastmod(names(w3c_valid))
  for (kind in c("urlset", "atom")) {
    rows <- read_sitemap(w3c_doc(kind, names(w3c_valid)))
    expect_identical(rows$lastmod, want)
  }
})

test_that("a date without a time is date-only, whatever it leaves out", {
  path <- w3c_doc("urlset", names(w3c_valid))
  out <- validate_sitemap(path, mode = "strict")
  out <- out[out$code == "PROTOCOL_LASTMOD_DATE_ONLY", ]
  expect_identical(out$subject_ref, paste0(path, "#entry:", 1:3))
})

test_that("the schema still refuses the forms it does not have", {
  schema <- function(date) {
    validate_sitemap(w3c_doc("urlset", date), mode = "non-strict")$code
  }
  for (date in c("2024", "2024-02", "2024-02-29T10:20Z")) {
    expect_identical(schema(date), "SCHEMA_INVALID")
  }
  expect_identical(schema("2024-02-29T10:20:30Z"), character())
})
