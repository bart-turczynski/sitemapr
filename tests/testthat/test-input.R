# Tests for the input-normalization slice (SITE-qebdxvlt).
# These blocks replaced the deleted input_normalization.feature scenarios.

source_records <- function(...) {
  sitemapr_test_call("create_source_records", ...)
}

test_that("explicit https URL preserved, provenance submitted-directly", {
  rec <- source_records("https://example.com/sitemap.xml")

  expect_identical(nrow(rec), 1L)
  expect_identical(rec$provenance, "submitted-directly")
  expect_identical(rec$scheme, "https")
  expect_true(startsWith(rec$normalized_url, "https://"))
  expect_false(rec$scheme_inferred)
  # original retained alongside normalized
  expect_identical(rec$original_input, "https://example.com/sitemap.xml")
  expect_identical(rec$normalized_url, "https://example.com/sitemap.xml")
})

test_that("explicit http scheme is preserved with no substitution", {
  rec <- source_records("http://example.com/sitemap.xml")

  expect_identical(rec$scheme, "http")
  expect_true(startsWith(rec$normalized_url, "http://"))
  expect_false(rec$scheme_inferred)
})

test_that("schemeless input receives https and is flagged inferred", {
  rec <- source_records("example.com", as = "site")

  expect_true(startsWith(rec$normalized_url, "https://"))
  expect_true(rec$scheme_inferred)
  expect_identical(rec$original_input, "example.com")
})

test_that("site root URL is reduced to its origin", {
  rec <- source_records(
    "https://example.com/blog/post-1",
    as = "site"
  )

  expect_identical(rec$normalized_url, "https://example.com")
})

test_that("unicode host is normalized via IDNA, original retained", {
  rec <- source_records(
    "https://münchen.de/sitemap.xml",
    as = "site"
  )

  expect_identical(rec$host, "xn--mnchen-3ya.de")
  expect_identical(rec$original_input, "https://münchen.de/sitemap.xml")
})

test_that("host and scheme are lowercased", {
  rec <- source_records("HTTPS://EXAMPLE.COM/sitemap.xml")

  expect_identical(rec$normalized_url, "https://example.com/sitemap.xml")
  expect_identical(rec$scheme, "https")
  expect_identical(rec$host, "example.com")
})

test_that("path dot-segments are resolved", {
  rec <- source_records(
    "https://example.com/a/../sitemaps/./sitemap.xml"
  )

  expect_identical(rec$path, "/sitemaps/sitemap.xml")
})

test_that("local file path is classified, no existence required", {
  rec <- source_records("/path/to/sitemap.xml")

  expect_identical(rec$provenance, "submitted-directly")
  expect_true(rec$is_local_file)
  expect_identical(rec$normalized_url, "/path/to/sitemap.xml")
  expect_false(file.exists("/path/to/sitemap.xml"))
})

test_that("URL vector produces multiple submitted-list records", {
  rec <- source_records(c(
    "https://example.com/sitemap1.xml",
    "https://example.com/sitemap2.xml"
  ))

  expect_identical(nrow(rec), 2L)
  expect_true(all(rec$provenance == "submitted-list"))
})

test_that("duplicate URLs in a vector collapse to one record", {
  rec <- source_records(c(
    "https://example.com/sitemap.xml",
    "https://example.com/sitemap.xml"
  ))

  expect_identical(nrow(rec), 1L)
})

test_that("submitted-list cap names itself and its option", {
  urls <- sprintf("https://example.com/sitemap-%02d.xml", 1:26)

  expect_error(
    source_records(urls),
    regexp = "sitemapr.max_sources",
    class = "sitemapr_submitted_list_cap_error"
  )
})

test_that("URLs differing only by port are distinct", {
  rec <- source_records(c(
    "https://example.com:8080/sitemap.xml",
    "https://example.com:9090/sitemap.xml"
  ))

  expect_identical(nrow(rec), 2L)
  expect_length(unique(rec$loc_key), 2L)
})

test_that("normalized_url preserves a contentful query (SITE-vrgszbnu)", {
  rec <- source_records(
    "https://example.com/sitemap.php?page=2"
  )
  # The fetch URL must keep the query, or a dynamic sitemap is fetched wrong.
  expect_identical(rec$normalized_url, "https://example.com/sitemap.php?page=2")
})

test_that("normalized_url preserves a non-default port", {
  rec <- source_records(
    "https://example.com:8443/sitemap.xml"
  )
  expect_identical(rec$normalized_url, "https://example.com:8443/sitemap.xml")
})

test_that("normalized_url drops the fragment (never fetched)", {
  rec <- source_records(
    "https://example.com/sitemap.xml#section"
  )
  expect_identical(rec$normalized_url, "https://example.com/sitemap.xml")
})

test_that("a default port is identity-equivalent to no port", {
  rec <- source_records(c(
    "https://example.com:443/sitemap.xml",
    "https://example.com/sitemap.xml"
  ))
  # The two collapse to one source record after dedup on the identity key.
  expect_identical(nrow(rec), 1L)
})

test_that("normalized_url equals the identity key for a sitemap source", {
  rec <- source_records(
    "https://example.com:8443/sitemap.xml?page=2"
  )
  expect_identical(rec$normalized_url, rec$loc_key)
})

test_that("a stray percent keeps sitemap fetch targets distinct", {
  origin <- "https://example.com"
  rec <- source_records(paste0(origin, c("/%%32%30", "/%20", "/%4%31")))
  expect_identical(
    rec$normalized_url,
    paste0(origin, c("/%%320", "/%20", "/%4%31"))
  )
  expect_identical(rec$normalized_url, rec$loc_key)
})

test_that("a non-character `x` raises sitemapr_input_type_error", {
  expect_error(
    source_records(42L),
    class = "sitemapr_input_type_error"
  )
  expect_error(
    source_records(list("a")),
    class = "sitemapr_input_type_error"
  )
})

test_that("an empty character `x` raises sitemapr_input_empty_error", {
  expect_error(
    source_records(character(0)),
    class = "sitemapr_input_empty_error"
  )
})

test_that("an unparseable URL raises sitemapr_input_parse_error", {
  # "https://" carries an explicit scheme but no host, so parse_url_adapter()
  # reports parse_status "error" and normalize_one() aborts.
  expect_error(
    source_records("https://"),
    class = "sitemapr_input_parse_error"
  )
})

test_that("a scheme with a slip in it is not read as a host", {
  # The host would be "https", which then got the login of the site.
  wrong <- c(
    "https:/site.test/s.xml",
    "HTTP:/site.test/",
    "https:\\\\site.test\\s.xml",
    " https:site.test",
    "https//site.test/s.xml",
    "https;//site.test/s.xml",
    "http?://site.test/s.xml",
    "\"https://site.test/s.xml\"",
    "\ufeffhttps://site.test/s.xml",
    "https://https://site.test/s.xml",
    "http://https:/site.test/s.xml",
    "htps:/site.test/",
    "ht\ttps://site.test/",
    "https://a.test/s.xml, https://me:secret@site.test/s.xml",
    "https://a.test/s.xml,ftp://me:secret@site.test/s.xml",
    "https://a.test/s.xml|https:/me:secret@site.test/s.xml",
    "https://a.test/s.xml\u00a0<https://me:secret@site.test/s.xml>"
  )
  for (x in wrong) {
    expect_error(
      source_records(x),
      "Could not parse input as a URL",
      class = "sitemapr_input_parse_error",
      info = x
    )
    expect_error(
      discover_sitemaps_from_bytes("https://site.test/1", source_url = x),
      class = "sitemapr_input_parse_error",
      info = x
    )
  }
  right <- c(
    "https.test:8080/a",
    "http.test//a",
    "a.test/x:/y",
    "a.test?u=b://",
    "a.test/?u=https://me@b.test/"
  )
  for (x in right) {
    expect_identical(source_records(x)$host, sub("[:/?].*$", "", x), info = x)
  }
  expect_identical(source_records("https://site.test:/a")$host, "site.test")
})

test_that("a path with an \"@\" is no address, unless it holds a login", {
  paths <- c(
    "//tmp/me@home/s.xml",
    "/a:b@c/s.xml",
    "\\\\server@SSL\\share\\me@home.xml",
    "\\\\server\\share\\10:30@home.xml",
    "C:/me:a@home/s.xml",
    "C://me@home/s.xml",
    "~/me:a@home/s.xml",
    "../me@home/s.xml",
    "maps\\me@home.xml",
    "file:///tmp/a:b@c.xml",
    "file://C:/me@home/s.xml",
    "file://C:\\me@home\\s.xml"
  )
  logins <- c(
    "//me:se/cret@site.test/s.xml",
    "//me:secret%40site.test/s.xml",
    "//me:secret\uff20site.test/s.xml",
    "\\\\me:secret@site.test\\s.xml",
    "me:secret@site.test\\s.xml",
    "me:se\\cret@site.test\\s.xml",
    "me@site.test\\s.xml",
    "file://me:secret@site.test/s.xml",
    "file://me:se/cret@site.test/s.xml",
    "file://me@site.test/s.xml"
  )
  expect_identical(is_local_file_input(paths), rep(TRUE, length(paths)))
  expect_identical(is_local_file_input(logins), rep(FALSE, length(logins)))
})

test_that("a host rurl warns about is accepted on either parse path", {
  # SITE-xuhfmlvu: `%41` sends this one to rurl (warning-invalid-tld); the
  # fast path reports the same status for a plain URL on the same host.
  for (x in c("https://example.test/a%41", "https://example.test/a")) {
    rec <- source_records(x)
    expect_identical(rec$host, "example.test", info = x)
  }
})

test_that("an ftp input is still refused as unparseable", {
  # rurl calls it ok-ftp, a usable parse; the http(s) check keeps the abort.
  expect_error(
    source_records("ftp://example.com/s.xml"),
    "Could not parse input as a URL: ftp://example.com/s.xml",
    fixed = TRUE,
    class = "sitemapr_input_parse_error"
  )
})

# ---- local-file classification (SITE-oexcvvbn) ------------------------------

is_local <- function(x) {
  sitemapr_test_call("is_local_file_input", x)
}

test_that("a POSIX absolute path is local whether or not it exists", {
  missing <- "/sitemapr-no-such-dir/sitemap.xml"
  expect_false(file.exists(missing))
  expect_true(is_local(missing))
})

test_that("a file:// URL is local and its scheme is stripped", {
  expect_true(is_local("file:///sitemapr-no-such-dir/sitemap.xml"))
  expect_true(is_local("FILE:///sitemapr-no-such-dir/sitemap.xml"))

  rec <- source_records("file:///sitemapr-no-such-dir/sitemap.xml")
  expect_true(rec$is_local_file)
  expect_identical(rec$normalized_url, "/sitemapr-no-such-dir/sitemap.xml")
})

test_that("a bare host and a host:port stay URL candidates", {
  expect_false(is_local("example.com"))
  expect_false(is_local("example.com:8080"))
  expect_false(is_local("example.com/sitemap.xml"))
  expect_false(is_local("https://example.com/sitemap.xml"))

  rec <- source_records("example.com:8080/sitemap.xml")
  expect_false(rec$is_local_file)
  expect_identical(rec$host, "example.com")
  expect_identical(rec$port, 8080L)
  expect_true(rec$scheme_inferred)
})

test_that("Windows drive-letter and UNC paths are local on every platform", {
  # None of these exist on the test machine, so only the absolute-path rule
  # can classify them; before SITE-oexcvvbn they fell through to the bare-host
  # branch and aborted with sitemapr_input_parse_error.
  win <- c(
    "C:\\sitemapr-no-such-dir\\x.xml",
    "C:/sitemapr-no-such-dir/x.xml",
    "d:\\sitemapr-no-such-dir\\x.xml",
    "\\\\host\\share\\x.xml"
  )
  expect_false(any(file.exists(win)))
  expect_identical(is_local(win), rep(TRUE, length(win)))
})

test_that("a Windows absolute path yields a local source record", {
  for (p in c("C:\\Temp\\missing.xml", "\\\\fileserver\\share\\missing.xml")) {
    rec <- source_records(p)
    expect_true(rec$is_local_file)
    expect_identical(rec$normalized_url, p)
    expect_identical(rec$loc_key, p)
    expect_false(rec$scheme_inferred)
  }
})

test_that("a drive letter without its slash is not an absolute path", {
  # `C:x.xml` is drive-relative on Windows, and `a:8080` is a host:port.
  expect_false(is_local("a:8080"))
  expect_false(is_local("C:sitemapr-no-such-file.xml"))
})

test_that("a file given by two paths is one source", {
  dir <- withr::local_tempdir()
  withr::local_dir(dir)
  writeLines("https://a.test/1", "s.txt")
  paths <- c("s.txt", "./s.txt", file.path(dir, "s.txt"))
  expect_identical(create_source_records(paths)$original_input, "s.txt")
  expect_identical(nrow(read_sitemaps(paths)), 1L)
  # Two that are missing are two mistakes.
  expect_identical(nrow(create_source_records(c("./a.xml", "./b.xml"))), 2L)
})
