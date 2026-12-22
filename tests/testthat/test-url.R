test_that("parse_url_adapter emits Punycode host for Unicode input", {
  parsed <- sitemapr_test_ns$parse_url_adapter("https://münchen.de/")
  expect_identical(parsed$host, "xn--mnchen-3ya.de")
})

test_that("parse_url_adapter preserves rurl's empty-input schema", {
  parsed <- sitemapr_test_ns$parse_url_adapter(character(0))

  expect_s3_class(parsed, "data.frame")
  expect_identical(nrow(parsed), 0L)
  expect_true(all(c("original_url", "scheme", "host") %in% names(parsed)))
})

test_that("parse_url_adapter maps an IRI path to its percent-encoded URI", {
  parsed <- sitemapr_test_ns$parse_url_adapter(
    "https://example.com/パス?q=テスト"
  )
  expect_identical(parsed$path, "/%E3%83%91%E3%82%B9")
  expect_identical(parsed$query, "q=%E3%83%86%E3%82%B9%E3%83%88")
})

test_that("parse_url_adapter leaves an ASCII path/query untouched", {
  parsed <- sitemapr_test_ns$parse_url_adapter(
    "https://example.com/sitemap.php?page=2&type=products"
  )
  expect_identical(parsed$path, "/sitemap.php")
  expect_identical(parsed$query, "page=2&type=products")
})

test_that("parse_url_adapter does not double-encode an existing %XX octet", {
  parsed <- sitemapr_test_ns$parse_url_adapter("https://example.com/a%20b/x")
  expect_identical(parsed$path, "/a%20b/x")
})

test_that("parse_url_adapter resolves dot-segments in the path", {
  parsed <- sitemapr_test_ns$parse_url_adapter(
    "https://example.com/a/../sitemaps/./sitemap.xml"
  )
  expect_identical(parsed$path, "/sitemaps/sitemap.xml")
})

test_that("build_loc_key retains the port", {
  parsed <- sitemapr_test_ns$parse_url_adapter("https://example.com:8443/p")
  key <- sitemapr_test_ns$build_loc_key(parsed)
  expect_true(grepl("8443", key, fixed = TRUE))
})

test_that("build_loc_key distinguishes URLs that differ only by port", {
  parsed <- sitemapr_test_ns$parse_url_adapter(
    c("https://example.com/p", "https://example.com:8443/p")
  )
  keys <- sitemapr_test_ns$build_loc_key(parsed)
  expect_false(keys[[1]] == keys[[2]])
})

test_that("build_loc_key keeps query/port/userinfo that clean_url drops", {
  url <- "https://user@example.com:8443/p?q=1"
  parsed <- sitemapr_test_ns$parse_url_adapter(url)
  key <- sitemapr_test_ns$build_loc_key(parsed)

  expect_true(grepl("8443", key, fixed = TRUE))
  expect_true(grepl("?q=1", key, fixed = TRUE))
  expect_true(grepl("user@", key, fixed = TRUE))

  # rurl's clean_url display helper drops exactly these components (sitemapr
  # does not carry it in its canonical column set), proving the key is distinct.
  clean_url <- rurl::safe_parse_urls(
    url,
    url_standard = "whatwg",
    host_encoding = "idna",
    path_normalization = "dot_segments",
    case_handling = "lower_host",
    path_encoding = "encode"
  )$clean_url
  expect_false(grepl("8443", clean_url, fixed = TRUE))
  expect_false(grepl("q=1", clean_url, fixed = TRUE))
})

test_that("build_loc_key keeps a contentful query verbatim (SITE-vrgszbnu)", {
  parsed <- sitemapr_test_ns$parse_url_adapter(
    "https://example.com/sitemap.php?page=2&type=products"
  )
  expect_identical(
    sitemapr_test_ns$build_loc_key(parsed),
    "https://example.com/sitemap.php?page=2&type=products"
  )
})

test_that("build_loc_key drops the fragment (not part of fetch or identity)", {
  parsed <- sitemapr_test_ns$parse_url_adapter(
    "https://example.com/sitemap.xml#frag"
  )
  key <- sitemapr_test_ns$build_loc_key(parsed)
  expect_identical(key, "https://example.com/sitemap.xml")
  expect_false(grepl("#", key, fixed = TRUE))
})

test_that("two URLs differing only by fragment share one identity", {
  parsed <- sitemapr_test_ns$parse_url_adapter(
    c("https://example.com/s", "https://example.com/s#a")
  )
  keys <- sitemapr_test_ns$build_loc_key(parsed)
  expect_identical(keys[[1]], keys[[2]])
})

test_that("build_loc_key collapses the scheme's default port to identity", {
  http_pair <- sitemapr_test_ns$build_loc_key(
    sitemapr_test_ns$parse_url_adapter(
      c("http://example.com:80/s", "http://example.com/s")
    )
  )
  expect_identical(http_pair[[1]], http_pair[[2]])

  https_pair <- sitemapr_test_ns$build_loc_key(
    sitemapr_test_ns$parse_url_adapter(
      c("https://example.com:443/s", "https://example.com/s")
    )
  )
  expect_identical(https_pair[[1]], https_pair[[2]])
})

test_that("a non-default port is still retained and distinguishing", {
  keys <- sitemapr_test_ns$build_loc_key(sitemapr_test_ns$parse_url_adapter(
    c("https://example.com:8443/s", "https://example.com/s")
  ))
  expect_true(grepl(":8443", keys[[1]], fixed = TRUE))
  expect_false(keys[[1]] == keys[[2]])
})

test_that("a mismatched default port (http:443) is not collapsed", {
  key <- sitemapr_test_ns$build_loc_key(
    sitemapr_test_ns$parse_url_adapter("http://example.com:443/s")
  )
  expect_true(grepl(":443", key, fixed = TRUE))
})

# --- ADR-005: rurl fast-path gate ------------------------------------------
# parse_url_adapter() routes plain-ASCII no-op URLs through a cheap regex split
# and only invokes rurl where canonicalization can change the URL. The fast path
# must be byte-identical to rurl on every column sitemapr consumes.

test_that("a default port is NA on the fast path and the rurl path alike", {
  urls <- c(
    "https://example.com:443/x",
    "http://example.com:80/",
    "HTTP://example.com:80/",
    "https://example.com:8443/x",
    "http://example.com:443/",
    "https://café.example:443/x",
    "http://1.2.3.4:80/",
    "ftp://example.com:21/f"
  )
  want <- c(NA, NA, NA, 8443L, 443L, NA, NA, NA)
  expect_identical(sitemapr_test_ns$parse_url_adapter(urls)$port, want)
  expect_identical(sitemapr_test_ns$rurl_parse(urls)$port, want)
})

test_that("a 0x hex last label is not a fast-path DNS name", {
  expect_identical(
    sitemapr_test_ns$url_host_is_dns_name(
      c("0x7f.0x1", "1.0xa", "example.0x", "example.com", "a.0xg")
    ),
    c(FALSE, FALSE, FALSE, TRUE, TRUE)
  )
})

# SITE-xuhfmlvu: the fast path defers an out-of-range or over-long port to
# rurl, so an invalid port is rurl's parse error on both paths. A URL the fast
# path keeps reports "ok-fast", usable like rurl's ok and host warnings.
test_that("an out-of-range port is a parse error on the fast path too", {
  urls <- c("http://a.com:65536/", "http://a.com:99999/")
  fast <- sitemapr_test_ns$parse_url_adapter(urls)
  expect_identical(fast$parse_status, c("error", "error"))
  slow <- sitemapr_test_ns$rurl_parse(urls)
  expect_identical(fast$parse_status, slow$parse_status)
  expect_identical(fast$host, c(NA_character_, NA_character_))
})

test_that("a port of more than 5 digits is never coerced on the fast path", {
  expect_no_warning(
    out <- sitemapr_test_ns$parse_url_adapter("http://a.com:99999999999/")
  )
  expect_identical(out$parse_status, "error")
})

test_that("the fast path resolves only ports of 1 to 5 digits in range", {
  auth <- c("a.com:65535", "a.com:65536", "a.com:00080", "a.com:000080", "a.c")
  expect_identical(
    sitemapr_test_ns$url_fast_authority(auth)$colon_ok,
    c(TRUE, FALSE, TRUE, FALSE, TRUE)
  )
})

test_that("the fast and rurl paths agree on a port corpus", {
  urls <- paste0(
    "http://a.com",
    c(
      ":65535",
      ":65536",
      ":99999",
      ":0",
      ":080",
      ":00080",
      ":00000000080",
      ":99999999999",
      ":",
      ":80x"
    ),
    "/"
  )
  fast <- sitemapr_test_ns$parse_url_adapter(urls)
  slow <- sitemapr_test_ns$rurl_parse(urls)
  for (col in c("host", "port")) {
    expect_identical(fast[[col]], slow[[col]], info = col)
  }
  expect_identical(
    sitemapr_test_ns$url_parse_usable(fast$parse_status),
    sitemapr_test_ns$url_parse_usable(slow$parse_status)
  )
  # A zero-padded valid port parses (WHATWG); it is not an error.
  expect_identical(fast$parse_status[[6L]], "ok-fast")
  expect_identical(fast$port[[1L]], 65535L)
})

test_that("the fast path reports ok-fast, usable like rurl, per host", {
  hosts <- c(
    "localhost",
    "example.test",
    "a.local",
    "a..b",
    "-a.com",
    "xn--a.com",
    "example.com",
    "co.uk"
  )
  urls <- paste0("https://", hosts, "/p")
  fc <- sitemapr_test_ns$url_fast_components_vec(urls)
  expect_true(all(fc$resolved))
  fast <- sitemapr_test_ns$parse_url_adapter(urls)
  expect_identical(fast$parse_status, rep("ok-fast", length(urls)))
  slow <- sitemapr_test_ns$rurl_parse(urls)
  # rurl classifies these hosts (ok, no-tld, invalid-tld, public suffix);
  # every class is usable, so both paths accept the same hosts.
  expect_true(all(sitemapr_test_ns$url_parse_usable(slow$parse_status)))
  expect_identical(
    sitemapr_test_ns$url_parse_usable(fast$parse_status),
    sitemapr_test_ns$url_parse_usable(slow$parse_status)
  )
  expect_identical(fast$host, slow$host)
})

test_that("url_parse_usable accepts ok* and the host warnings only", {
  status <- c(
    "ok",
    "ok-ftp",
    "ok-scheme-relative",
    "ok-fast",
    "warning-no-tld",
    "warning-invalid-tld",
    "warning-public-suffix",
    "error",
    "warning-userinfo",
    NA
  )
  expect_identical(
    sitemapr_test_ns$url_parse_usable(status),
    c(rep(TRUE, 7L), FALSE, FALSE, FALSE)
  )
})

# parse_status the adapter must report: "ok-fast" on the rows its fast path
# keeps, rurl's own value on the rows it defers. A kept row's rurl status
# must be usable too, so the fast path never accepts what rurl rejects.
expect_fast_status <- function(urls, fast, slow) {
  kept <- !sitemapr_test_ns$url_needs_rurl(urls)
  kept[kept] <- sitemapr_test_ns$url_fast_components_vec(urls[kept])$resolved
  expect_true(any(kept))
  expect_false(all(kept))
  expect_identical(
    as.character(fast$parse_status),
    ifelse(kept, "ok-fast", as.character(slow$parse_status))
  )
  expect_true(all(sitemapr_test_ns$url_parse_usable(slow$parse_status[kept])))
}

test_that("parse_url_adapter fast path matches rurl on read columns", {
  read_cols <- c(
    "original_url",
    "scheme",
    "host",
    "port",
    "path",
    "query",
    "user",
    "is_ip_host"
  )
  corpus <- c(
    # fast-eligible
    "https://example.com/p/q",
    "https://example.com/search?q=a&b=c",
    "HTTPS://Example.COM/Path",
    "https://example.com:8080/p",
    "https://example.com:443/p",
    "https://sub.example.co.uk/a/b/c",
    "https://example.com/tilde~ok-dash_dot.html",
    "https://example.com/",
    "https://example.com",
    "https://localhost/p",
    "https://example.com/a?x=1#frag",
    # must defer to rurl
    "https://example.com/café",
    "https://café.com/p",
    "https://example.com/p%41q",
    "https://example.com/a/../b",
    "https://example.com/a//b",
    "https://example.com/(paren)",
    "https://example.com/p?u=1+2",
    "https://example.com/a?k=v;w=z",
    "https://1.2.3.4/x",
    "https://2130706433/x",
    "https://user:pw@example.com/p",
    "ftp://example.com/p",
    "https://example.com/a b",
    "not a url",
    NA_character_
  )
  fast <- sitemapr_test_ns$parse_url_adapter(corpus)
  slow <- sitemapr_test_ns$rurl_parse(corpus)
  for (col in read_cols) {
    expect_identical(
      as.character(fast[[col]]),
      as.character(slow[[col]]),
      info = col
    )
  }
  expect_fast_status(corpus, fast, slow)
})

test_that("parse_url_adapter fast path is differentially equivalent to rurl", {
  skip_on_cran()
  set.seed(42)
  read_cols <- c(
    "original_url",
    "scheme",
    "host",
    "port",
    "path",
    "query",
    "user",
    "is_ip_host"
  )
  scheme <- c("https", "http", "HTTP", "ftp", "")
  host <- c(
    "example.com",
    "sub.ex.co.uk",
    "localhost",
    "1.2.3.4",
    "2130706433",
    "xn--caf-dma.com",
    "café.com",
    "EXAMPLE.COM",
    "a-b.example.io",
    "[::1]"
  )
  port <- c(
    "",
    ":80",
    ":443",
    ":8080",
    ":x",
    ":65535",
    ":65536",
    ":99999",
    ":00080",
    ":00000000080"
  )
  path <- c(
    "",
    "/",
    "/a/b",
    "/a/../b",
    "/a//b",
    "/p%41",
    "/(x)",
    "/t~_-.d",
    "/é",
    "/a;b",
    "/a b"
  )
  query <- c("", "?q=1", "?a=1&b=2", "?u=1+2", "?k=v;w", "?x=%20", "?z=9&ok=y")
  frag <- c("", "#f", "#sec 1")
  gen <- function() {
    paste0(
      sample(scheme, 1),
      if (runif(1) < 0.85) "://" else ":",
      if (runif(1) < 0.1) "user:pw@" else "",
      sample(host, 1),
      sample(port, 1),
      sample(path, 1),
      sample(query, 1),
      sample(frag, 1)
    )
  }
  urls <- c(vapply(seq_len(2000L), function(i) gen(), character(1)), "http://")
  fast <- sitemapr_test_ns$parse_url_adapter(urls)
  slow <- sitemapr_test_ns$rurl_parse(urls)
  for (col in read_cols) {
    expect_identical(
      as.character(fast[[col]]),
      as.character(slow[[col]]),
      info = col
    )
  }
  expect_fast_status(urls, fast, slow)
})

test_that("url_needs_rurl flags exactly the non-no-op URLs", {
  expect_false(
    sitemapr_test_ns$url_needs_rurl("https://example.com/a/b?x=1&y=2")
  )
  expect_true(sitemapr_test_ns$url_needs_rurl("https://example.com/café"))
  expect_true(sitemapr_test_ns$url_needs_rurl("https://example.com/p%20q"))
  expect_true(sitemapr_test_ns$url_needs_rurl("https://user@example.com/p"))
  expect_true(sitemapr_test_ns$url_needs_rurl("https://example.com/(x)"))
})

test_that("an IP-literal host is never resolved on the fast path", {
  # is_ip_host feeds SSRF checks (R/ssrf.R); the fast path must defer every
  # IP-literal form to rurl rather than guess (resolved == FALSE).
  ip_literals <- c(
    "https://1.2.3.4/x",
    "https://2130706433/x",
    "https://[::1]/x"
  )
  resolved <- sitemapr_test_ns$url_fast_components_vec(ip_literals)$resolved
  expect_false(any(resolved))
})

# SITE-vrqvqxph: rurl_parse() pins url_standard = "whatwg", so the keys do not
# change with the installed rurl (3.1.0 defaults differ from rurl main's).
test_that("URL keys follow the WHATWG standard whatever rurl's default is", {
  key <- function(u) {
    sitemapr_test_ns$build_loc_key(sitemapr_test_ns$parse_url_adapter(u))
  }
  path_of <- function(u) sitemapr_test_ns$parse_url_adapter(u)$path

  expect_identical(path_of("http://example.com/a%2Fb"), "/a%2Fb")
  expect_identical(path_of("http://example.com/a//b"), "/a//b")
  expect_identical(path_of("http://example.com/%2e%2e/x"), "/x")
  expect_identical(path_of("http://example.com/a b"), "/a%20b")
  expect_identical(
    sitemapr_test_ns$parse_url_adapter("http://127.1/")$host,
    "127.0.0.1"
  )

  # An encoded slash is not a separator, so these two are different pages.
  expect_false(identical(
    key("http://example.com/a%2Fb"),
    key("http://example.com/a/b")
  ))
})

test_that("keys keep the RFC 3986 equivalences and the WHATWG distinctions", {
  key <- function(p) {
    u <- paste0("http://example.com", p)
    sitemapr_test_ns$build_loc_key(sitemapr_test_ns$parse_url_adapter(u))
  }
  same <- list(
    c("/%41", "/A"),
    c("/%7Eu", "/~u"),
    c("/a%2fb", "/a%2Fb"),
    c("/ü", "/%c3%bc")
  )
  for (p in same) {
    expect_identical(key(p[1]), key(p[2]), info = paste(p, collapse = " "))
  }
  expect_false(identical(key("/a%2Fb"), key("/a/b")))
  expect_false(identical(key("/a//b"), key("/a/b")))
  # The query has its hex case normalized and nothing decoded.
  expect_identical(key("/?q=%c3%bc"), key("/?q=%C3%BC"))
  expect_false(identical(key("/?q=%7E"), key("/?q=~")))
  # A malformed escape is left as written.
  expect_identical(
    sitemapr_test_ns$parse_url_adapter("http://example.com/a%zz")$path,
    "/a%zz"
  )
})

test_that("a stray percent cannot form a new triplet in a URL key", {
  key <- function(urls) {
    sitemapr_test_ns$build_loc_key(sitemapr_test_ns$parse_url_adapter(urls))
  }
  origin <- "https://example.com"
  paths <- c("/%%32%30", "/%20", "/%%41%42", "/%AB", "/%4%31", "/%41")
  keys <- key(paste0(origin, paths))
  expect_identical(
    keys,
    paste0(origin, c("/%%320", "/%20", "/%%41B", "/%AB", "/%4%31", "/A"))
  )
  expect_identical(key(keys), keys)
})

test_that("path decoding resumes beyond an incomplete escape", {
  normalize <- sitemapr_test_ns$url_normalize_triplets
  paths <- c(
    "%%%41",
    "%a%6b",
    "%a%2f",
    "%z%41",
    "%/%41",
    "%41%42%",
    "%41%a",
    NA
  )
  once <- normalize(paths)
  expect_identical(
    once,
    c("%%%41", "%a%6B", "%a%2F", "%zA", "%/A", "AB%", "A%a", NA)
  )
  expect_identical(normalize(once), once)
  expect_identical(normalize("%%32%30", decode = FALSE), "%%32%30")
})

# SITE-ufnqdmck: CRAN rurl 3.0.1 and 3.1.0 upper-case the two bytes after every
# `%` of the query (and userinfo), valid or not, in a left-to-right scan that
# consumes three bytes per `%` (rurl's `.web_uppercase_pct()`); rurl main keeps
# a malformed escape as written. Emulate the old scan over the query of
# whatever rurl is installed (it is idempotent), so these tests see CRAN rurl's
# query anywhere. Real 3.1.0 encodes a high byte in lower case before its scan
# (`%c3`, which the scan then upper-cases); keys are the same either way.
old_rurl_scan <- function(x) {
  vapply(
    x,
    function(s) {
      if (is.na(s)) {
        return(s)
      }
      b <- as.integer(charToRaw(s))
      i <- 1L
      while (i <= length(b)) {
        if (b[i] == 0x25L && i + 2L <= length(b)) {
          low <- b[i + 1:2] >= 0x61L & b[i + 1:2] <= 0x7AL
          b[i + 1:2][low] <- b[i + 1:2][low] - 32L
          i <- i + 3L
        } else {
          i <- i + 1L
        }
      }
      rawToChar(as.raw(b))
    },
    "",
    USE.NAMES = FALSE
  )
}

local_old_rurl <- function(env = parent.frame()) {
  real <- rurl::safe_parse_urls
  testthat::local_mocked_bindings(
    safe_parse_urls = function(url, ...) {
      p <- real(url, ...)
      p$query <- old_rurl_scan(p$query)
      p
    },
    .package = "rurl",
    .env = env
  )
}

test_that("the old-rurl emulation upper-cases as rurl 3.1.0 does", {
  expect_identical(
    old_rurl_scan(c("q=%zz", "q=%%2e", "q=%z", "q=%z%41", "q=%%zz", NA)),
    c("q=%ZZ", "q=%%2e", "q=%z", "q=%Z%41", "q=%%Zz", NA)
  )
})

test_that("a malformed query escape keys the same under any rurl", {
  local_old_rurl()
  key <- function(p) {
    u <- paste0("http://example.com", p)
    sitemapr_test_ns$build_loc_key(sitemapr_test_ns$parse_url_adapter(u))
  }
  # WHATWG: a malformed escape keeps its case; valid triplets are upper-cased.
  expect_identical(key("/?q=%zz"), "http://example.com/?q=%zz")
  expect_identical(key("/?q=%ZZ"), "http://example.com/?q=%ZZ")
  expect_identical(key("/?q=%Zz"), "http://example.com/?q=%Zz")
  expect_identical(key("/?q=%c3%zz"), "http://example.com/?q=%C3%zz")
  expect_identical(key("/?q=%z%41"), "http://example.com/?q=%z%41")
  expect_identical(key("/?q=%%zz"), "http://example.com/?q=%%zz")
  expect_identical(key("/?q=%%2e"), "http://example.com/?q=%%2E")
  expect_identical(key("/?q=%zü"), "http://example.com/?q=%z%C3%BC")
  expect_identical(key("/?q=%zz x"), "http://example.com/?q=%zz%20x")
  expect_identical(key("/?q=%zz#%zz"), "http://example.com/?q=%zz")
  expect_identical(key("/?q=%z"), "http://example.com/?q=%z")
  expect_identical(key("/?q=%"), "http://example.com/?q=%")
  # WHATWG drops a tab or newline from the input before parsing.
  expect_identical(key("/?q=%\tzz"), "http://example.com/?q=%zz")
  expect_identical(key("/?q=%z\nz"), "http://example.com/?q=%zz")
  # A malformed path escape is left as written under either rurl.
  expect_identical(key("/a%zz"), "http://example.com/a%zz")
})

test_that("a malformed query escape keys as written under installed rurl", {
  key <- function(p) {
    u <- paste0("http://example.com", p)
    sitemapr_test_ns$build_loc_key(sitemapr_test_ns$parse_url_adapter(u))
  }
  expect_identical(key("/?q=%zz"), "http://example.com/?q=%zz")
  expect_false(identical(key("/?q=%zz"), key("/?q=%ZZ")))
})

test_that("restoring a malformed escape's case leaves the rest alone", {
  restore <- sitemapr_test_ns$url_query_keep_malformed
  expect_identical(
    restore(
      c("q=%ZZ", "q=%ZZ", NA, "q=%ZZ", "q=%ZZ%ZZ", "q=%zz%zz"),
      c(
        "http://h/?q=%zz",
        NA,
        "http://h/?q=%zz",
        "http://h/#?q=%zz",
        "http://h/?q=%zz",
        "http://h/?q=%zz"
      )
    ),
    # The last two rows' counts disagree: both take rurl 3.1.0's spelling,
    # which is the same whichever rurl gave the query.
    c("q=%zz", "q=%ZZ", NA, "q=%ZZ", "q=%ZZ%ZZ", "q=%ZZ%ZZ")
  )
})

test_that("a resolved URL keeps the malformed escapes of its source", {
  restore <- sitemapr_test_ns$url_serialized_keep_malformed
  expect_identical(
    restore(
      c(
        "http://h/x?q=%ZZ#%ZZ",
        "http://h/x?q=%ZZ",
        "http://h/x?q=%ZZ",
        "http://h/x",
        NA
      ),
      c("/x?q=%zz#f", "#f", "http://h/a?q=%zz", "/x", NA),
      c(
        "http://h/a?q=%zz",
        "http://h/a?q=%zz",
        "http://h/a?q=%ZZ",
        "http://h/a?q=%zz",
        NA
      )
    ),
    # A Location without a query (`#f`) keeps the base's, so its spelling.
    c(
      "http://h/x?q=%zz#%ZZ",
      "http://h/x?q=%zz",
      "http://h/x?q=%zz",
      "http://h/x",
      NA
    )
  )
})

test_that("PROTOCOL_URL_EQUIVALENT ignores a malformed escape's case", {
  local_old_rurl()
  f <- tempfile(fileext = ".xml")
  on.exit(unlink(f))
  writeLines(
    c(
      '<?xml version="1.0" encoding="UTF-8"?>',
      '<urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">',
      "<url><loc>http://example.com/?q=%zz</loc></url>",
      "<url><loc>http://example.com/?q=%ZZ</loc></url>",
      "</urlset>"
    ),
    f
  )
  expect_false("PROTOCOL_URL_EQUIVALENT" %in% validate_sitemap(f)$code)
})

test_that("PROTOCOL_URL_EQUIVALENT fires for equivalent percent variants", {
  codes <- function(paths) {
    f <- tempfile(fileext = ".xml")
    on.exit(unlink(f))
    writeLines(
      c(
        '<?xml version="1.0" encoding="UTF-8"?>',
        '<urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">',
        sprintf("<url><loc>http://example.com%s</loc></url>", paths),
        "</urlset>"
      ),
      f
    )
    validate_sitemap(f)$code
  }
  expect_false("PROTOCOL_URL_EQUIVALENT" %in% codes(c("/a%2Fb", "/a/b")))
  malformed <- codes(c("/%%32%30", "/%20"))
  expect_false("PROTOCOL_URL_EQUIVALENT" %in% malformed)
  expect_true("PROTOCOL_URL_INVALID_ESCAPE" %in% malformed)
  expect_true("PROTOCOL_URL_EQUIVALENT" %in% codes(c("/%7Eu", "/~u")))
})
