# Emulate the rurl 3.1.0 scan on just the parsed user name. The scan is
# idempotent, so this also works when that release is installed.
local_old_user_case <- function(env = parent.frame()) {
  real <- rurl::safe_parse_urls
  testthat::local_mocked_bindings(
    safe_parse_urls = function(...) {
      parsed <- real(...)
      keep <- !is.na(parsed$user)
      parsed$user[keep] <- sitemapr_test_ns$url_old_rurl_case(parsed$user[keep])
      parsed
    },
    .package = "rurl",
    .env = env
  )
}

expect_user_keys <- function() {
  urls <- c(
    "https://example.com/",
    "http://us%zz@example.com/",
    "http://us%ZZ@example.com/",
    "http://u%zZ%7e%41%2f@example.com/",
    "http://u%3a%40%z%aa:p%XX@example.com:8080/a@b?q=%ab@c#%xx@d",
    "http://a@b%\tz\nz:pw%zz@example.com/",
    "https:/u%zz@example.com/p%XX@x?q=%yy@y#%xx@z",
    "http://ü %%zz%zü@example.com/",
    "http://example.com/%zz@x?q=%zz@y#%zz@z",
    "http://u%z@example.com/",
    "http://u%@example.com/"
  )
  parsed <- sitemapr_test_ns$parse_url_adapter(urls)
  expect_identical(
    sitemapr_test_ns$build_loc_key(parsed),
    c(
      "https://example.com/",
      "http://us%zz@example.com/",
      "http://us%ZZ@example.com/",
      "http://u%zZ%7E%41%2F@example.com/",
      "http://u%3A%40%z%AA@example.com:8080/a@b?q=%AB@c",
      "http://a%40b%zz@example.com/",
      "https://u%zz@example.com/p%XX@x?q=%yy@y",
      "http://%C3%BC%20%%zz%z%C3%BC@example.com/",
      "http://example.com/%zz@x?q=%zz@y",
      "http://u%z@example.com/",
      "http://u%@example.com/"
    )
  )
}

test_that("user name escapes key consistently across rurl versions", {
  expect_user_keys()
  local_old_user_case()
  expect_user_keys()
})

test_that("only valid user name escapes compare without regard to hex case", {
  f <- tempfile(fileext = ".xml")
  on.exit(unlink(f))
  users <- c("us%zz", "us%ZZ", "us%7e", "us%7E", "us~")
  writeLines(
    c(
      '<urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">',
      paste0("<url><loc>http://", users, "@example.com/</loc></url>"),
      "</urlset>"
    ),
    f
  )
  check_report <- function() {
    report <- validate_sitemap(f)
    equivalent <- report$code == "PROTOCOL_URL_EQUIVALENT"
    expect_identical(sum(equivalent), 1L)
    expect_match(report$message[equivalent], "us%7E@", fixed = TRUE)
    expect_identical(sum(report$code == "PROTOCOL_URL_INVALID_ESCAPE"), 2L)
    expect_identical(sum(report$code == "PROTOCOL_URL_USERINFO"), 5L)
  }
  check_report()
  local_old_user_case()
  check_report()
})
