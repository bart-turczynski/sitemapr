# The one rule for "same site" (url_origin()), checked for every pair of
# awkward URLs through each of the functions that rely on it (#77).

# Each URL with the site it is on, NA when it names none.
# In pairs and not as names: R translates a name into the encoding of the
# session, where the C locale has no "\u00e4" (#166).
origin_table <- list(
  c("https://example.com/", "https://example.com"),
  c("https://EXAMPLE.com:443/", "https://example.com"),
  c("HTTPS://Example.com/", "https://example.com"),
  c("https://example.com:0443/", "https://example.com"),
  c("https://example.com:/", "https://example.com"),
  c("https://u@example.com/", "https://example.com"),
  c("https://user:pw@example.com:443/", "https://example.com"),
  c("http://example.com:80/", "http://example.com"),
  c("https://example.com:80/", "https://example.com:80"),
  c("http://example.com:443/", "http://example.com:443"),
  c("https://example.com:8443/", "https://example.com:8443"),
  c("https://example.com:08443/", "https://example.com:8443"),
  c("https://example.com:0/", "https://example.com:0"),
  c("https://example.com./", "https://example.com."),
  c("https://ex\u00e4mple.com/", "https://xn--exmple-cua.com"),
  c("https://xn--exmple-cua.com/", "https://xn--exmple-cua.com"),
  c("https://[::1]:443/", "https://[::1]"),
  c("https://[::1]/", "https://[::1]"),
  c("https://[::1]:8443/", "https://[::1]:8443"),
  c("https://127.0.0.1/", "https://127.0.0.1"),
  c("https://0x7f.1/", "https://127.0.0.1"),
  c("https://example.com:99999/", NA),
  c("https://example.com:abc/", NA),
  c("https://a b/", NA),
  c("mailto:a@example.com", NA),
  c("/sitemap.xml", NA)
)
origin_urls <- enc2utf8(vapply(origin_table, `[[`, "", 1L))
origin_cases <- vapply(origin_table, `[[`, "", 2L)
origin_pairs <- expand.grid(
  a = seq_along(origin_urls),
  b = seq_along(origin_urls)
)
origin_same <- with(origin_pairs, {
  !is.na(origin_cases[a]) &
    !is.na(origin_cases[b]) &
    origin_cases[a] == origin_cases[b]
})
origin_label <- function(wrong) {
  paste(
    origin_urls[origin_pairs$a[wrong]],
    origin_urls[origin_pairs$b[wrong]]
  )
}

test_that("url_origin() names the site of each URL", {
  parsed <- parse_url_adapter(origin_urls)
  origin <- ifelse(is.na(parsed$host), NA, url_origin(parsed))
  expect_identical(origin, origin_cases)
})

test_that("credentials stay on the same site for every pair", {
  got <- mapply(
    fetch_same_origin,
    origin_urls[origin_pairs$a],
    origin_urls[origin_pairs$b],
    USE.NAMES = FALSE
  )
  # A URL always shares an origin with itself, even one that names no site.
  want <- origin_same | origin_pairs$a == origin_pairs$b
  expect_identical(origin_label(got != want), character(0))
})

test_that("index children are in scope on the same site only, for every pair", {
  ruleset <- findings_ruleset_spec("sitemaps.org", ruleset_context())
  got <- unlist(lapply(
    origin_urls,
    index_child_out_of_scope,
    child_locs = origin_urls,
    ruleset = ruleset
  ))
  # `a` is the child here; one that names no site is not evaluated.
  want <- !origin_same & !is.na(origin_cases[origin_pairs$a])
  expect_identical(origin_label(got != want), character(0))
})

test_that("identity keys agree with the site for every pair", {
  named <- which(!is.na(origin_cases))
  # The same path everywhere, and no userinfo, which is part of the key.
  parsed <- parse_url_adapter(origin_urls[named])
  parsed$user <- NA_character_
  expect_identical(
    build_loc_key(parsed),
    paste0(origin_cases[named], "/")
  )
  expect_identical(
    vapply(origin_urls[named], throttle_host_key, "", USE.NAMES = FALSE),
    sub("^https?://", "", origin_cases[named])
  )
})
