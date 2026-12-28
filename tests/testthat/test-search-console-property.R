# The properties of Search Console (#132). The rules and most examples are from
# Google's page "Add a website or platform property to Search Console"
# (support.google.com/webmasters, answer 34592).

covers <- function(properties, urls) {
  property_covers(properties, parse_url_adapter(urls))
}

test_that("a domain property covers the domain and its subdomains", {
  urls <- c(
    "http://example.com/dresses/1234",
    "https://m.example.com/any/path/here",
    "http://support.m.example.com",
    "https://www.example.com:8443/a",
    "https://notexample.com/",
    "https://example.com.evil.test/",
    "https://example.org/example.com/"
  )
  expected <- c(TRUE, TRUE, TRUE, TRUE, FALSE, FALSE, FALSE)
  expect_identical(covers("sc-domain:example.com", urls), expected)
  expect_identical(covers("SC-Domain:EXAMPLE.com", urls), expected)
  # "A child domain doesn't contain data about the parent domain."
  expect_identical(
    covers("sc-domain:m.example.com", urls[1:4]),
    c(FALSE, TRUE, TRUE, FALSE)
  )
  expect_true(
    covers("sc-domain:b\u00fccher.example", "https://a.xn--bcher-kva.example/")
  )
})

test_that("a URL-prefix property covers what starts with it", {
  urls <- c(
    "https://example.com/pets/",
    "https://example.com/pets/cats?a=siamese&b=in-stock",
    "HTTPS://EXAMPLE.COM:443/pets/supplies/food/crickets",
    "http://example.com/pets/",
    "https://m.example.com/pets/",
    "https://example.com:8443/pets/",
    "https://example.com/petshop/",
    "https://example.com/pets/../shop/",
    "https://example.com"
  )
  expect_identical(
    covers("https://example.com/pets/", urls),
    c(TRUE, TRUE, TRUE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE)
  )
  # Without a path it is the whole site.
  whole <- c(TRUE, TRUE, TRUE, FALSE, FALSE, FALSE, TRUE, TRUE, TRUE)
  expect_identical(covers("https://example.com/", urls), whole)
  expect_identical(covers("https://example.com", urls), whole)
})

test_that("several properties cover what one of them covers", {
  expect_identical(
    covers(
      c("sc-domain:a.test", "https://b.test/shop/"),
      c("https://x.a.test/", "https://b.test/shop/1", "https://b.test/", "junk")
    ),
    c(TRUE, TRUE, FALSE, FALSE)
  )
  expect_false(covers(NA_character_, "https://a.test/"))
  # The name of a domain can start with "www".
  expect_true(covers("sc-domain:www.com", "https://a.www.com/"))
  expect_true(covers("https://a.test/@name/", "https://a.test/@name/1"))
})

test_that("a thousand properties are parsed together", {
  parses <- new.env(parent = emptyenv())
  parses$n <- 0L
  parse <- rurl_parse
  local_mocked_bindings(rurl_parse = function(...) {
    parses$n <- parses$n + 1L
    parse(...)
  })
  rules <- property_rules(sprintf("sc-domain:b%d.test", 1:1000))
  expect_identical(rules$host[1000L], "b1000.test")
  expect_identical(parses$n, 1L)
})

test_that("a name that is no property is refused, with what to write", {
  refused <- function(property, message) {
    cnd <- rlang::catch_cnd(ruleset_context_gsc(property))
    expect_s3_class(cnd, "sitemapr_invalid_ruleset_context")
    expect_match(conditionMessage(cnd), message, fixed = TRUE)
    conditionMessage(cnd)
  }
  refused("example.com", "sc-domain:example.com")
  refused("//example.com/", "sc-domain:example.com")
  refused("ftp://example.com/", "sc-domain:example.com")
  refused("https://example.com/pets", "ends with \"/\"")
  refused("https://example.com/?a=1", "ends with \"/\"")
  refused("https://example.com/#a", "ends with \"/\"")
  refused("https://example.com:99999/", "cannot be read")
  refused("sc-domain:", "without a protocol")
  refused("sc-domain:https://example.com", "without a protocol")
  refused("sc-domain:example.com/", "without a protocol")
  refused("sc-domain:example.com:8443", "without a protocol")
  refused("sc-domain:www.example.com", "no `www.`")
  refused("sc-domain:co.uk", "public suffix")
  refused("sc-domain:com", "public suffix")
  refused("sc-domain:localhost", "has no suffix")
  refused("sc-domain:*.example.com", "a \"*\"")
  refused("sc-domain:.example.com", "no domain")
  refused("sc-domain:example..com", "no domain")
  refused("sc-domain:example.com.", "no domain")
  refused("sc-domain:127.0.0.1", "no domain")
  # One bad name among good ones is enough.
  refused(c("https://example.com/", "example.org"), "\"example.org\"")
  # No login and no control character gets into the message.
  shown <- refused("https://ada:secret@example.com/", "leave out the login")
  expect_no_match(shown, "secret")
  expect_no_match(refused("sc-domain:a\033[2J", "without"), "\033")
  for (property in c(
    "https://us/er:secret@a.test/",
    "https://us/er:se/secret@a.test/",
    "https://ada:secret\uff20a.test/",
    "user:se/secret@a.test/",
    "sc-domain:ada:secret@a.test"
  )) {
    expect_no_match(refused(property, "`property_scope`"), "secret")
  }
})

test_that("a path with a colon and an \"@\" is no login", {
  for (property in c(
    "https://b.test:8443/@team/",
    "https://b.test/a:b@c/"
  )) {
    expect_identical(
      ruleset_context_gsc(property)$property_scope,
      property
    )
  }
})

test_that("a check accepts what the properties cover, and no more", {
  file <- "https://a.test/sitemap.xml"
  urls <- c(
    "https://b.test/shop/1",
    "https://b.test/blog/1",
    "https://m.c.test/1",
    "https://a.test/1"
  )
  outside <- function(property, ruleset = "google") {
    found <- validate_protocol(
      sitemap_rows(loc = urls),
      sitemap_url = file,
      rulesets = ruleset_specs(ruleset, ruleset_context_gsc(property))
    )
    found <- found[found$code == "PROTOCOL_URL_OUT_OF_SCOPE", ]
    as.integer(sub(".*#entry:", "", found$subject_ref))
  }
  expect_identical(outside("https://b.test/"), 3L)
  expect_identical(outside("https://b.test/shop/"), 2:3)
  expect_identical(outside("sc-domain:c.test"), 1:2)
  expect_identical(outside(c("https://b.test/shop/", "sc-domain:c.test")), 2L)
  # Bing and Yandex know no such rule.
  expect_identical(outside("sc-domain:c.test", "bing"), 1:3)
})

test_that("a listed sitemap on another site needs a property that covers it", {
  oos <- function(property) {
    index_child_out_of_scope(
      "https://a.test/index.xml",
      c("https://b.test/shop/s.xml", "https://b.test/s.xml"),
      findings_ruleset_spec("google", ruleset_context_gsc(property))
    )
  }
  expect_identical(oos("https://b.test/shop/"), c(FALSE, TRUE))
  expect_identical(oos("sc-domain:b.test"), c(FALSE, FALSE))
  expect_identical(oos("sc-domain:c.test"), c(TRUE, TRUE))
})

test_that("several properties are kept with the findings and the settings", {
  properties <- c("sc-domain:b.test", "https://c.test/")
  path <- withr::local_tempfile(
    lines = "<urlset><url><loc>https://a.test/</loc></url></urlset>",
    fileext = ".xml"
  )
  found <- validate_sitemap_ruleset(
    path,
    sitemap_ruleset = "google",
    ruleset_context = ruleset_context_gsc(properties)
  )
  expect_identical(found$context[[1L]]$property_scope, properties)
  expect_match(
    findings_manifest(found)$settings[["context"]],
    "property_scope: sc-domain:b.test https://c.test/",
    fixed = TRUE
  )
})
