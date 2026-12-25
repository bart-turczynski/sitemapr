# Text whose bytes are not what its encoding says (#126). Up to R 4.1 enc2utf8()
# writes such a byte as `<ff>`, so a check after it passes; later versions keep
# it, and each of R's text functions stops at it with a message of its own,
# which quotes the text. An address may hold a login.

marked <- function(text, encoding) {
  Encoding(text) <- encoding
  text
}

# The first of `locales` that this machine has, or skip the test: the names of
# one encoding differ between systems. From pslr's helper-locale.R.
local_first_ctype <- function(locales, env = parent.frame()) {
  for (locale in locales) {
    active <- suppressWarnings(
      withr::with_locale(c(LC_CTYPE = locale), Sys.getlocale("LC_CTYPE"))
    )
    if (identical(active, locale)) {
      # R on Windows warns about every encoding but UTF-8.
      suppressWarnings(
        withr::local_locale(c(LC_CTYPE = locale), .local_envir = env)
      )
      return(invisible(locale))
    }
  }
  skip(paste("none of these is available:", toString(locales)))
}

latin1_ctype <- c(
  "en_US.ISO8859-1",
  "en_US.ISO-8859-1",
  "English_United States.1252"
)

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

# In the C locale no byte above 7f is text of the session. Windows drops its top
# bit in a conversion, other systems write it as `<c3>` (#129).
test_that("a session in the C locale keeps text in UTF-8 as it is", {
  withr::local_locale(LC_CTYPE = "C")
  cafe <- marked("caf\xc3\xa9", "unknown")
  bytes <- charToRaw("caf\xc3\xa9")
  expect_identical(charToRaw(check_robots_txt(cafe)), bytes)
  expect_identical(charToRaw(readable_text(cafe)), bytes)
  auth <- request_auth_basic("me", cafe)
  expect_identical(request_auth_value(auth), "Basic bWU6Y2Fmw6k=")
  token <- request_auth_value(request_auth_bearer(cafe))
  expect_identical(charToRaw(token), c(charToRaw("Bearer "), bytes))
  expect_identical(charToRaw(check_user_agent_arg(cafe, "a")), bytes)

  for (bad in c("caf\xb1", "caf\x80")) {
    bad <- marked(bad, "unknown")
    expect_identical(readable_text(bad), NA_character_)
    expect_s3_class(error_of(check_robots_txt(bad)), "sitemapr_bad_input")
  }
  expect_identical(
    charToRaw(enc2utf8(readable_text(marked("caf\xe9", "latin1")))),
    bytes
  )
})

test_that("a rule outside ASCII holds in the C locale too", {
  skip_if_not_installed("robotstxtr")
  withr::local_locale(LC_CTYPE = "C")
  scripted_net(list(
    "https://site.test/s.xml" = net_sitemap("https://site.test/caf%C3%A9")
  ))
  robots <- c(
    "User-agent: *",
    "Disallow: /caf\xc3\xa9",
    "Sitemap: https://site.test/s.xml"
  )
  audit <- audit_sitemap(
    "https://site.test/",
    from = "root",
    use_known_paths = FALSE,
    robots_txt = marked(robots, "unknown"),
    checks = "robots"
  )
  expect_true("ROBOTS_DISALLOWED" %in% audit$findings$code)
})

test_that("the C locale still opens a file by the bytes of its name", {
  skip_on_os("windows")
  withr::local_locale(LC_CTYPE = "C")
  path <- file.path(
    withr::local_tempdir(),
    marked("caf\xc3\xa9.txt", "unknown")
  )
  writeLines("https://site.test/1", path)
  skip_if_not(file.exists(path))
  expect_identical(nrow(read_sitemap(path)), 1L)
})

test_that("an address outside ASCII gives no warning in the C locale", {
  withr::local_locale(LC_CTYPE = "C")
  for (x in c("https://site.test/caf\xc3\xa9", "caf\xc3\xa9.test/s.xml")) {
    expect_no_warning(
      record <- create_source_records(marked(x, "unknown"))
    )
    expect_false(record$is_local_file)
  }
})

# Windows has this fault in the C locale, where "b\xb1.test" became the other
# host "b1.test" (#129).
test_that("a byte is refused where the session drops its top bit", {
  local_mocked_bindings(session_drops_top_bit = function() TRUE)
  expect_identical(
    readable_text(marked(c("b\xb1.test", "caf\xc3\xa9", "a"), "unknown")),
    c(NA, "caf\u00e9", "a")
  )
})

test_that("text in a Latin-1 session is read as R reads it", {
  # As Windows-1252: \x9a is an s with a caron, not a control character.
  local_first_ctype(latin1_ctype)
  host <- marked("\x9akoda.\xe9.test", "unknown")
  expect_identical(readable_text(host), "\u0161koda.\u00e9.test")
  record <- create_source_records("\x9akoda.test/s.xml")
  expect_identical(record$normalized_url, "https://xn--koda-f6a.test/s.xml")
  # A byte that has no character there is no text.
  expect_identical(readable_text(marked("b\x81", "unknown")), NA_character_)
  # Text in UTF-8 is read as such in every session.
  expect_identical(readable_text(marked("\xc3\xa9", "unknown")), "\u00e9")
})

test_that("text in a Russian or Japanese session is read in its encoding", {
  # They have no Latin letters with accents, but they are not ASCII either.
  local({
    local_first_ctype(c("ru_RU.CP1251", "ru_RU.cp1251", "Russian_Russia.1251"))
    text <- readable_text(marked("\xec\xe8\xf0", "unknown"))
    expect_identical(text, "\u043c\u0438\u0440")
    # This byte has no character there.
    text <- readable_text(marked("b\x98", "unknown"))
    expect_identical(text, NA_character_)
  })
  local_first_ctype(c("ja_JP.SJIS", "ja_JP.SHIFT_JIS", "Japanese_Japan.932"))
  text <- readable_text(marked("\x93\xfa", "unknown"))
  expect_identical(text, "\u65e5")
  # R stops there at UTF-8 text without its mark.
  record <- create_source_records("https://site.test/\u65e5\u672c.xml")
  expect_identical(
    record$normalized_url,
    "https://site.test/%E6%97%A5%E6%9C%AC.xml"
  )
  expect_true(create_source_records("/no/\u65e5\u672c.xml")$is_local_file)
})

test_that("a session in Latin-1 finds a file by either name", {
  dir <- withr::local_tempdir()
  writeLines("https://site.test/1", file.path(dir, "caf\u00e9.txt"))
  local_first_ctype(latin1_ctype)
  # The name on the disk is in UTF-8, and has no mark in the listing. Windows
  # lists it in the encoding of the session.
  path <- list.files(dir, full.names = TRUE)
  utf8 <- if (validUTF8(path)) marked(path, "UTF-8") else enc2utf8(path)
  found <- function(path) nrow(read_sitemap(path))
  expect_identical(found(path), 1L)
  expect_identical(found(utf8), 1L)
  expect_identical(found(paste0("file://", path)), 1L)
  expect_identical(found(paste0("file://", utf8)), 1L)
  # Beside it one whose name is in Latin-1, where the system allows that.
  other <- file.path(dir, marked("caf\xe9.txt", "unknown"))
  try(
    suppressWarnings(writeLines(sprintf("https://b.test/%d", 1:2), other)),
    silent = TRUE
  )
  if (length(list.files(dir)) == 2L) {
    expect_identical(found(other), 2L)
    expect_identical(found(path), 1L)
  }
})
