# One date of more than 1,000 characters used to end the whole read or
# validation (#91).

long_date <- paste0("2024-01-01", strrep("x", 1100L))

long_date_file <- function(..., env = parent.frame()) {
  path <- withr::local_tempfile(fileext = ".xml", .local_envir = env)
  writeLines(paste0(...), path)
  path
}

# The finding a date gets, without its text.
date_finding <- function(path, code = "PROTOCOL_LASTMOD_INVALID") {
  f <- validate_sitemap(path, offline = TRUE)
  f <- f[f$code == code, ]
  list(f$severity, f$layer, f$subject_type, sub("^[^#]*", "", f$subject_ref))
}

expect_long_like_short <- function(before, after, ...) {
  long <- date_finding(long_date_file(before, long_date, after), ...)
  short <- date_finding(long_date_file(before, "not-a-date", after), ...)
  expect_length(long[[1L]], 1L)
  expect_identical(long, short)
}

test_that("parse_lastmod() takes a value of any length", {
  x <- c(
    long_date,
    paste0("2024-01-01", strrep("\u00e9", 1100L)),
    paste0("2024-01-01T00:00:00.", strrep("1", 1100L), "Z"),
    strrep("9", 1e5),
    "2024-01-01T00:00:00Z"
  )
  # A fraction of a second may have any number of digits (W3C NOTE-datetime).
  expect_identical(is.na(parse_lastmod(x)), c(TRUE, TRUE, FALSE, TRUE, FALSE))
})

test_that("a urlset with an over-long lastmod is read and reported", {
  before <- paste0(
    '<urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">',
    "<url><loc>https://example.com/a</loc><lastmod>2024-05-01</lastmod></url>",
    "<url><loc>https://example.com/b</loc><lastmod>"
  )
  after <- "</lastmod></url></urlset>"
  rows <- read_sitemap(long_date_file(before, long_date, after))
  expect_identical(
    rows$loc,
    c("https://example.com/a", "https://example.com/b")
  )
  expect_identical(is.na(rows$lastmod), c(FALSE, TRUE))
  expect_long_like_short(before, after)
})

test_that("an index with an over-long lastmod is read and reported", {
  before <- paste0(
    '<sitemapindex xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">',
    "<sitemap><loc>https://example.com/a.xml</loc><lastmod>"
  )
  after <- "</lastmod></sitemap></sitemapindex>"
  path <- long_date_file(before, long_date, after)
  expect_identical(nrow(read_sitemap(path, offline = TRUE)), 0L)
  expect_long_like_short(before, after)
})

test_that("an over-long news publication date is reported", {
  expect_long_like_short(
    paste0(
      '<urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9" ',
      'xmlns:n="http://www.google.com/schemas/sitemap-news/0.9">',
      "<url><loc>https://example.com/a</loc><n:news><n:publication>",
      "<n:name>N</n:name><n:language>en</n:language></n:publication>",
      "<n:publication_date>"
    ),
    "</n:publication_date><n:title>T</n:title></n:news></url></urlset>",
    code = "PROTOCOL_NEWS_FIELD_INVALID"
  )
})

test_that("a feed with an over-long date is read and reported", {
  feeds <- list(
    rss = c(
      paste0(
        '<rss version="2.0"><channel><item>',
        "<link>https://example.com/a</link><pubDate>"
      ),
      "</pubDate></item></channel></rss>"
    ),
    atom = c(
      paste0(
        '<feed xmlns="http://www.w3.org/2005/Atom"><entry>',
        '<link href="https://example.com/a"/><updated>'
      ),
      "</updated></entry></feed>"
    )
  )
  for (feed in feeds) {
    rows <- read_sitemap(long_date_file(feed[[1L]], long_date, feed[[2L]]))
    expect_identical(rows$loc, "https://example.com/a")
    expect_true(is.na(rows$lastmod))
    expect_long_like_short(feed[[1L]], feed[[2L]])
  }
})
