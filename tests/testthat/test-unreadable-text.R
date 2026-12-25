# Text whose bytes are not what its encoding says (#126). Up to R 4.1 enc2utf8()
# writes such a byte as `<ff>`, so a check after it passes; later versions keep
# it, and each of R's text functions stops at it with a message of its own,
# which quotes the text. An address may hold a login.

marked <- function(text, encoding) {
  Encoding(text) <- encoding
  text
}

error_of <- function(expr) {
  tryCatch(
    {
      expr
      NULL
    },
    error = function(cnd) cnd
  )
}

expect_unread <- function(cnd, class, info) {
  expect_s3_class(cnd, class)
  text <- paste(utils::capture.output(print(cnd)), collapse = "\n")
  expect_match(text, "UTF-8 text", info = info)
  expect_no_match(text, "secret", info = info)
}

test_that("readable_text() reads by the mark, before it converts", {
  # Without a mark the session's encoding decides, and it may be another one.
  skip_if_not(l10n_info()[["UTF-8"]])
  expect_identical(readable_text(c("a", NA, "\u00e9")), c("a", NA, "\u00e9"))
  for (mark in c("unknown", "UTF-8", "bytes")) {
    expect_identical(
      readable_text(marked(c("a", "x\xff"), mark)),
      c("a", NA),
      info = mark
    )
  }
  # Valid UTF-8 marked as bytes is text again.
  expect_identical(readable_text(marked("\xc3\xa9", "bytes")), "\u00e9")
  # Latin-1 gives every byte a meaning but five.
  expect_identical(enc2utf8(readable_text(marked("\xe9", "latin1"))), "\u00e9")
  expect_identical(readable_text(marked("\x81", "latin1")), NA_character_)
  expect_identical(readable_text(character()), character())
})

test_that("an address that is not readable is one error everywhere", {
  skip_if_not(l10n_info()[["UTF-8"]])
  calls <- list(
    read_sitemap = read_sitemap,
    read_sitemaps = function(x) read_sitemaps(c("https://ok.test/", x)),
    validate_sitemap = validate_sitemap,
    validate_sitemaps = validate_sitemaps,
    validate_sitemap_ruleset = function(x) {
      validate_sitemap_ruleset(x, "google")
    },
    audit_sitemap = audit_sitemap,
    audit_root = function(x) audit_sitemap(x, from = "root"),
    sitemap_tree = sitemap_tree,
    probe_url = probe_url,
    offline = function(x) read_sitemap(x, offline = TRUE)
  )
  for (name in names(calls)) {
    for (mark in c("unknown", "UTF-8", "bytes")) {
      x <- marked("https://user:secret@site.test/\xff", mark)
      expect_unread(
        error_of(calls[[name]](x)),
        "sitemapr_input_parse_error",
        info = paste(name, mark)
      )
    }
  }
})

test_that("an address that cannot be parsed is shown without its login", {
  cnd <- error_of(read_sitemap("https://user:secret@[bad/?key=secret"))
  expect_s3_class(cnd, "sitemapr_input_parse_error")
  expect_no_match(conditionMessage(cnd), "secret")
  expect_no_match(cnd$input, "secret")
})

test_that("settings that are not readable are refused by name", {
  skip_if_not(l10n_info()[["UTF-8"]])
  bad <- "secret\xff"
  policy <- "sitemapr_invalid_request_policy"
  site <- "https://site.test/s.xml"
  expect_unread(
    error_of(request_policy(headers = list(`X-A` = bad))),
    policy,
    "headers"
  )
  expect_unread(
    error_of(request_policy(auth = request_auth_bearer(bad))),
    policy,
    "auth"
  )
  expect_s3_class(error_of(request_policy(carry = bad)), policy)
  expect_unread(
    error_of(audit_sitemap(site, checks = bad)),
    "sitemapr_bad_input",
    "checks"
  )
  expect_unread(
    error_of(sitemap_tree("https://site.test/", robots_txt = bad)),
    "sitemapr_bad_input",
    "robots_txt"
  )
  expect_unread(
    error_of(gsc_submission(paste0("https://site.test/", bad))),
    "sitemapr_invalid_ruleset_context",
    "property_scope"
  )
  cnd <- error_of(read_sitemap(site, user_agent = bad))
  expect_s3_class(cnd, "sitemapr_bad_input")
  expect_no_match(conditionMessage(cnd), "secret")
})

test_that("an offline call names a Latin-1 address that is no file", {
  cnd <- error_of(read_sitemap(
    marked("https://me:pw@site.test/\xe9", "latin1"),
    offline = TRUE
  ))
  expect_s3_class(cnd, "sitemapr_offline")
  expect_match(
    conditionMessage(cnd),
    "'https://site.test/\u00e9'",
    fixed = TRUE
  )
})

test_that("a redirect to an address that is not UTF-8 is refused", {
  asked <- new.env(parent = emptyenv())
  httr2::local_mocked_responses(function(req) {
    asked$urls <- c(asked$urls, req$url)
    httr2::response(
      302L,
      url = req$url,
      headers = list(Location = "/caf\xe9.xml?q=\xff")
    )
  })
  cnd <- error_of(read_sitemap("https://site.test/s.xml"))
  # ssrfr's code for an address it cannot read is "parse".
  expect_s3_class(cnd, "sitemapr_ssrf_blocked")
  expect_match(conditionMessage(cnd), "(parse", fixed = TRUE)
  expect_true(validUTF8(conditionMessage(cnd)))
  expect_identical(asked$urls, "https://site.test/s.xml")
  # The chain keeps the address, with those bytes escaped.
  found <- audit_sitemap("https://site.test/s.xml")$findings
  expect_true(all(validUTF8(unlist(found$message))))
  expect_match(found$message[[1L]], "caf%E9.xml?q=%FF", fixed = TRUE)
})
