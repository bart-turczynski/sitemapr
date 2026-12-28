# An address far over the 2,048 characters that a sitemap allows, with many `.`
# and `..` in its path (#151). The time that rurl takes for them grows by the
# square of their number, so sitemapr resolves them before.

long_pad <- strrep("p", 2100L)

test_that("dots in a long address are resolved as the parser does it", {
  paths <- c(
    "/a/b/../c",
    "/a/b/..",
    "/a/b/../",
    "/a/./b/.",
    "/../../a",
    "/..",
    "/a//../b",
    "/a/%2e%2E/b/%2e/c",
    "/a/.%2e/b",
    "/a\\..\\b/./c",
    "/a/.../b..c/.d/..",
    "/a/b?x=/../y#/../z",
    "/a/b/../c#/./d",
    "/\u00e4/../\u00f6/./%C3%A4"
  )
  hosts <- c("https://a.test", "HTTP://User@A.test:8080", "https:\\\\a.test")
  short <- as.vector(outer(hosts, paths, paste0))
  # The same addresses as rurl alone has them: too short to be touched.
  plain <- parse_url_adapter(paste0(short, "?q"))
  expect_identical(url_drop_dots(short), short)
  # A segment before the path makes each long, and one `..` takes it away.
  at <- regexpr("(?<=test|8080)[/\\\\]", short, perl = TRUE)
  long <- paste0(
    substr(short, 1L, at - 1L),
    "/",
    long_pad,
    "/..",
    substring(short, at),
    "?q"
  )
  cols <- c("scheme", "host", "port", "path", "query", "fragment", "user")
  parsed <- parse_url_adapter(long)
  expect_identical(parsed[cols], plain[cols], ignore_attr = "row.names")
  expect_identical(parsed$original_url, long)
})

test_that("the parser never gets many dots in one long address", {
  asked <- new.env()
  real <- rurl::safe_parse_urls
  local_mocked_bindings(
    safe_parse_urls = function(url, ...) {
      asked$urls <- c(asked$urls, url)
      real(url, ...)
    },
    .package = "rurl"
  )
  dots <- c("a/../", "./", "a/%2e%2E/", "\t./", "a\\..\\")
  urls <- paste0("https://a.test/", strrep(dots, 20000L), "x")
  expect_identical(parse_url_adapter(urls)$path, rep("/x", length(dots)))
  expect_identical(max(nchar(asked$urls)), nchar("https://a.test/x"))
  ftp <- paste0("ftp://a.test/", strrep("a/../", 20000L), "x")
  expect_identical(url_drop_dots(ftp), "ftp://a.test/x")
  # What is no such address is left alone.
  other <- paste0("urn:", strrep("a/../", 500L))
  expect_identical(url_drop_dots(c(other, NA)), c(other, NA))
})

test_that("a sitemap with such an address is checked, and names it", {
  url <- paste0("https://a.test/", strrep("a/../", 20000L), "x")
  path <- withr::local_tempfile(fileext = ".txt")
  writeLines(url, path)
  found <- validate_sitemap(path)
  expect_true("PROTOCOL_TEXT_URL_TOO_LONG" %in% found$code)
  expect_identical(read_sitemap(path)$loc, url)
})
