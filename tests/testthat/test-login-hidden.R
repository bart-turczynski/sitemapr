# An address can hold a login, "https://user:password@site.test/". Such an
# address is refused, and no error, warning, result, report or printout shows
# the password (#126) or the user name (#145), however the address is written.
# One table: every form of the address in each place that shows one. A password
# with a character that ends a part of an address has "hunter2" on both sides
# of it.

skip_on_cran()

skip_if_not_installed("httr2")

lh_url <- "https://user:hunter2@site.test/s.xml"

lh_forms <- c(
  "as it is" = lh_url,
  "upper-case scheme" = "HTTPS://user:hunter2@site.test/s.xml",
  "no scheme" = "user:hunter2@site.test/s.xml",
  "two slashes" = "//user:hunter2@site.test/s.xml",
  "angle brackets" = paste0("<", lh_url, ">"),
  "quotes" = paste0("\"", lh_url, "\""),
  "a space before" = paste0(" ", lh_url),
  "a tab before" = paste0("\t", lh_url),
  "a line break before" = paste0("\n", lh_url),
  "a no-break space before" = paste0("\u00a0", lh_url),
  "a byte order mark" = paste0("\ufeff", lh_url),
  "a word before" = paste("see", lh_url),
  "a tab in the scheme" = "ht\ttps://user:hunter2@site.test/s.xml",
  "a line break in the login" = "https://user:hunter2\nhunter2@site.test/s.xml",
  "one slash" = "https:/user:hunter2@site.test/s.xml",
  "no colon" = "https//user:hunter2@site.test/s.xml",
  "backslashes" = "https:\\\\user:hunter2@site.test\\s.xml",
  "scheme twice" = paste0("https://", lh_url),
  "full-width @" = "https://user:hunter2\uff20site.test/s.xml",
  "small @" = "https://user:hunter2\ufe6bsite.test/s.xml",
  "encoded @" = "https://user:hunter2%40site.test/s.xml",
  "@ encoded twice" = "https://user:hunter2%2540site.test/s.xml",
  "encoded colon and @" = "https://user%3Ahunter2%40site.test/s.xml",
  # The parser takes all of these two for the user name (#145).
  "encoded colon" = "https://user%3Ahunter2@site.test/s.xml",
  "full-width colon" = "https://user\uff1ahunter2@site.test/s.xml",
  "a slash in it" = "https://user:hunter2/hunter2@site.test/s.xml",
  "a question mark in it" = "https://user:hunter2?hunter2@site.test/s.xml",
  "a hash in it" = "https://user:hunter2#hunter2@site.test/s.xml",
  "an @ in it" = "https://user:hunter2@hunter2@site.test/s.xml",
  "digits before a slash" = "https://user:99999/hunter2@site.test/s.xml",
  "a bad host" = "https://user:hunter2@[bad/s.xml",
  "a bad address" = "https://user:hunter2@999.1.1.1/s.xml",
  "a bad port" = "https://user:hunter2@site.test:99999/s.xml",
  "no port after its colon" = "https://user:hunter2@site.test:/s.xml",
  "two slashes, encoded @" = "//user:hunter2%40site.test/s.xml",
  "two slashes, full-width @" = "//user:hunter2\uff20site.test/s.xml",
  "two backslashes" = "\\\\user:hunter2@site.test\\s.xml",
  "a file address" = "file://user:hunter2@site.test/s.xml",
  "a host before" = paste0("https://site.test,", lh_url),
  "an address before" = paste0("https://site.test/a.xml, ", lh_url),
  "two addresses, a slash in it" = paste0(
    "https://site.test/a.xml,https://user:hunter2/hunter2@site.test/s.xml"
  ),
  "two addresses, quotes" = paste0("https://site.test/a.xml, \"", lh_url, "\""),
  "two addresses, a mail address in it" = paste0(
    "https://site.test/a.xml, https://me@b.test:hunter2@site.test/s.xml"
  ),
  "two addresses, a domain in it" = paste0(
    "https://site.test/a.xml, https://IT\\user:hunter2@site.test/s.xml"
  ),
  "two addresses, a space in it" = paste0(
    "https://site.test/a.xml, https://us er:hunter2@site.test/s.xml"
  ),
  "two addresses, spaces in it" = paste0(
    "https://site.test/a.xml, https://us er:hun hunter2@site.test/s.xml"
  ),
  "two addresses, a long user name" = paste0(
    "https://site.test/a.xml, https://",
    strrep("u", 5000L),
    ":hunter2@site.test/s.xml"
  ),
  "two addresses, no slashes" = paste0(
    "https://site.test/a.xml, https:user:hunter2@site.test/s.xml"
  ),
  "a file address, a domain in it" = "file://IT\\user:hunter2@site.test/s.xml",
  "another scheme" = "ftp://user:hunter2@site.test/s.xml",
  "an internal host" = "https://user:hunter2@10.0.0.7/s.xml",
  # A token as the user name, without a password (#145).
  "a user name alone" = "https://hunter2@site.test/s.xml",
  "a user name, an empty password" = "https://hunter2:@site.test/s.xml",
  "a user name, no scheme" = "hunter2@site.test/s.xml",
  "a user name, two slashes" = "//hunter2@site.test/s.xml",
  "a user name, two slashes, no path" = "//hunter2@site.test",
  "a user name, three slashes" = "https:///hunter2@site.test/s.xml",
  "a user name, one slash" = "https:/hunter2@site.test/s.xml",
  "a user name, no colon" = "https//hunter2@site.test/s.xml",
  "a user name, angle brackets" = "<https://hunter2@site.test/s.xml>",
  "a user name, encoded @" = "https://hunter2%40site.test/s.xml",
  "a user name, full-width @" = "https://hunter2\uff20site.test/s.xml",
  "a user name, a bad port" = "https://hunter2@site.test:99999/s.xml",
  "a user name, a bad port, no scheme" = "hunter2@site.test:99999/s.xml",
  "a user name, no colon, no path" = "https//hunter2@site.test",
  "a user name, two slashes, bad port" = "//hunter2@site.test:99999",
  "a user name, a file address" = "file://hunter2@site.test/s.xml",
  "a user name, an internal host" = "https://hunter2@10.0.0.7/s.xml"
)

# All that `f()` shows, as text: its warnings and messages, and its result or
# its error. The backtrace of an error quotes the caller's own call.
lh_shown <- function(f) {
  told <- new.env()
  keep <- function(cnd) {
    told$all <- c(told$all, list(condition_fields(cnd)))
    rlang::cnd_muffle(cnd)
  }
  result <- withCallingHandlers(
    tryCatch(f(), error = condition_fields),
    warning = keep,
    message = keep
  )
  shown_text(list(result, told$all))
}

lh_expect_hidden <- function(f, form, place) {
  expect_no_match(lh_shown(f), "hunter2", info = paste(place, form, sep = ", "))
}

lh_index <- function(child) {
  child <- gsub("&", "&amp;", child, fixed = TRUE)
  net_answer(
    sprintf(
      paste0(
        "<sitemapindex xmlns=\"http://www.sitemaps.org/schemas/sitemap/0.9\">",
        "<sitemap><loc>%s</loc></sitemap></sitemapindex>"
      ),
      gsub("<", "&lt;", child, fixed = TRUE)
    ),
    "application/xml"
  )
}

test_that("a wrong Content-Encoding does not show the login (#143)", {
  # Only an address that was fetched gets here, so the other forms can't.
  for (form in c("as it is", "upper-case scheme")) {
    undecoded <- function() {
      fetch_abort_content_coding(
        list(current = lh_forms[[form]]),
        fake_failure("protocol-error", check = "content-coding", status = 200L)
      )
    }
    lh_expect_hidden(undecoded, form, "content coding")
  }
})

test_that("no function shows the login of the address it was given", {
  net <- scripted_net(list(
    "https://site.test/gone.xml" = net_answer("", status = 404L)
  ))
  audit <- suppressWarnings(audit_sitemap("https://site.test/gone.xml"))
  page <- net_sitemap("https://site.test/p")$body
  # These read the address each in its own way, so each gets every form.
  each <- list(
    read_sitemap = function(url) read_sitemap(url),
    probe_url = function(url) probe_url(url),
    discover_sitemaps = function(url) discover_sitemaps(url),
    from_bytes = function(url) {
      discover_sitemaps_from_bytes(page, source_url = url)
    },
    report_title = function(url) report_title_input(NULL, url),
    property = function(url) ruleset_context(property_scope = url)
  )
  for (place in names(each)) {
    for (form in names(lh_forms)) {
      url <- lh_forms[[form]]
      lh_expect_hidden(function() each[[place]](url), form, place)
    }
  }
  # These pass it on.
  some <- c(
    "as it is",
    "angle brackets",
    "a slash in it",
    "a bad address",
    "a user name alone",
    "a user name, no scheme"
  )
  others <- list(
    read_sitemaps = function(url) read_sitemaps(url),
    validate_sitemap = function(url) validate_sitemap(url),
    validate_sitemaps = function(url) validate_sitemaps(url),
    audit_sitemap = function(url) audit_sitemap(url),
    audit_root = function(url) audit_sitemap(url, from = "root"),
    tree_sitemap = function(url) discover_sitemaps(url, from = "sitemap"),
    report = function(url) as.character(report_sitemap(url, audit = audit))
  )
  for (place in names(others)) {
    for (form in some) {
      url <- lh_forms[[form]]
      lh_expect_hidden(function() others[[place]](url), form, place)
    }
  }
  # None of them asked the site with that login.
  expect_no_match(as.character(net$log()$url), "hunter2")
})

test_that("a text that has to be an address shows no user name", {
  # Without a scheme and a path each could be a name, where a name will do.
  net <- scripted_net(list())
  for (url in c(
    "hunter2@site.test",
    "hunter2@site.test:99999",
    "hunter2@999.1.1.1",
    "hunter2%40site.test",
    "hunter2\uff20site.test",
    "<hunter2@site.test>"
  )) {
    for (call in list(
      read_sitemap,
      probe_url,
      discover_sitemaps,
      function(url) ruleset_context(property_scope = url)
    )) {
      lh_expect_hidden(function() call(url), url, "no path")
    }
  }
  expect_null(net$log())
})

# As a redirect, each of these is an address on the same site with a user name
# in its path, where it can be a name such as "@name". It is requested there.
lh_paths <- c(
  "a user name, no scheme",
  "a user name, one slash",
  "a user name, no colon",
  "a user name, no colon, no path",
  "a user name, angle brackets",
  "a user name, a bad port, no scheme"
)

test_that("no function shows a login that a server puts into an address", {
  moved <- "https://site.test/moved.xml"
  for (form in names(lh_forms)) {
    # A header and a line of robots.txt have no line breaks.
    url <- gsub("\n", " ", lh_forms[[form]], fixed = TRUE)
    scripted_net(list(
      "https://site.test/moved.xml" = net_moved(url),
      "https://site.test/robots.txt" = net_answer(paste("Sitemap:", url))
    ))
    if (!form %in% lh_paths) {
      lh_expect_hidden(function() read_sitemap(moved), form, "redirect")
    }
    site <- "https://site.test"
    lh_expect_hidden(
      function() discover_sitemaps(site, use_known_paths = FALSE),
      form,
      "robots.txt"
    )
  }
  some <- c(
    "as it is",
    "a slash in it",
    "a bad address",
    "a user name alone",
    "scheme twice",
    "an address before"
  )
  for (form in some) {
    url <- lh_forms[[form]]
    net <- scripted_net(list(
      "https://site.test/moved.xml" = net_moved(url),
      "https://site.test/i.xml" = lh_index(url),
      "https://site.test/robots.txt" = net_answer(paste("Sitemap:", url))
    ))
    none <- fetch_limits(max_redirects = 0)
    calls <- list(
      limit = function() read_sitemap(moved, limits = none),
      probe = function() probe_url(moved),
      audit = function() audit_sitemap(moved),
      root = function() audit_sitemap("https://site.test/", from = "root"),
      index = function() read_sitemap("https://site.test/i.xml"),
      tree = function() discover_sitemaps(moved, from = "sitemap"),
      child = function() audit_sitemap("https://site.test/i.xml")$problems,
      checks = function() {
        audit <- suppressWarnings(audit_sitemap("https://site.test/i.xml"))
        findings_source_checks(audit_findings(audit))
      }
    )
    for (place in names(calls)) {
      lh_expect_hidden(calls[[place]], form, place)
    }
    # A limit can leave the address out before anything looks at it (#172).
    scripted_net(list(
      "https://site.test/robots.txt" = net_answer(
        paste("Sitemap:", c("https://site.test/i.xml", url), collapse = "\n")
      ),
      "https://site.test/i.xml" = lh_index("https://site.test/j.xml"),
      "https://site.test/j.xml" = lh_index(url)
    ))
    for (limits in list(
      index_limits(max_depth = 1),
      index_limits(max_total_sitemaps = 2)
    )) {
      site <- "https://site.test/"
      left <- list(
        tree = function() discover_sitemaps(site, index_limits = limits),
        audit = function() {
          audit_sitemap(site, from = "root", index_limits = limits)
        }
      )
      for (place in names(left)) {
        lh_expect_hidden(left[[place]], form, paste("left out", place))
      }
    }
    # Two addresses in one text are a path of the first site, as in a browser.
    if (!form %in% c("scheme twice", "an address before")) {
      expect_no_match(net$asked(), "hunter2")
    }
  }
})

test_that("an escaped login in the place of a server is no path", {
  urls <- c(
    "\\\\user%3Ahunter2%40site.test\\s.xml",
    "\\\\user%253ahunter2%2540site.test\\s.xml",
    "\\\\user%3Ahunter2@site.test\\s.xml"
  )
  expect_identical(is_path(urls), rep(FALSE, 3L))
  for (url in urls) {
    for (call in list(read_sitemap, discover_sitemaps, probe_url)) {
      lh_expect_hidden(function() call(url), url, "server")
    }
  }
  paths <- c("\\\\server\\a%3Ab%40c.xml", "\\\\server@SSL@8443\\s.xml")
  expect_identical(is_path(paths), rep(TRUE, 2L))
})

test_that("text without a login stays as it is", {
  addresses <- c(
    "https://site.test/?note=see https://b.test at 10:30 by me@c.test/",
    "https://site.test/?q=use https: or http: me@b.test",
    "https://site.test:8443/a:b@c.xml",
    "https://site.test/a,b/c:d@e.xml",
    "https://[2001:db8::1]:8443/@name",
    "https://site.test/?to=https://b.test/@name",
    "https://site.test/a,https://me@b.test/",
    "https://site.test/a,https://me@b.test:8443/@name",
    "https://site.test/?from=2026-01-01 00:00:00&by=me@b.test",
    "https://site.test/my file:v2@x.xml",
    "https://site.test/a.xml, https://b.test/@name",
    "https://site.test/a.xml, https://b.test:8443/@name",
    "https://site.test/a.xml, https://[2001:db8::1]:8443/@name"
  )
  for (x in addresses) {
    expect_identical(hide_login(x), x)
    expect_identical(refused_source_ref(x), x)
    expect_false(scheme_mistyped(x), info = x)
  }
  names <- c(
    "sitemap@2x.xml",
    "bytes from me@home",
    "me@the site.xml",
    "/@name/s.xml",
    "/a/img@2x/s.xml",
    "my dir/@name/s.xml",
    "img@2x/s.xml"
  )
  for (x in names) {
    expect_identical(hide_login(x), x)
    expect_identical(refused_source_ref(x), x)
  }
  for (x in c(addresses, names, "/tmp/a:b@c.xml")) {
    expect_identical(report_source_label(x), x)
  }
})

test_that("the search for a second address takes a long text", {
  slashes <- strrep("\\", 20000L)
  url <- paste0("https://a.test/, https:", slashes, "me@b.test")
  expect_silent(expect_false(two_addresses(url)))
  expect_true(two_addresses(sub("me@", "me:pw@", url, fixed = TRUE)))
  # Each of these beginnings could have a user name up to the end (#145).
  for (part in c(" a\\\\", ",a//x:y", " a//b:c", ",a//b.c d")) {
    url <- paste0("https://a.test/", strrep(part, 5000L), "me@b.test/x")
    took <- system.time(two_addresses(url))[["user.self"]]
    expect_lt(took, 5)
  }
})

test_that("a refused address is shown with a mark in place of its user name", {
  scripted_net(list())
  url <- "https://ghp_abc@site.test/s.xml"
  shown <- "https://redacted:@site.test/s.xml"
  other <- "https://ghp_xyz@site.test/s.xml"
  audit <- suppressWarnings(audit_sitemap(c(url, other)))
  row <- found(audit_findings(audit), "FETCH_SSRF_BLOCKED")
  expect_setequal(row$subject_ref, sitemap_subject_ref(shown))
  expect_no_match(shown_text(audit), "ghp_")
  expect_identical(discover_sitemaps(url, from = "sitemap")$sitemap_url, shown)
  # The key still tells the two apart.
  sources <- create_source_records(c(url, other))
  expect_identical(sources$normalized_url, c(shown, shown))
  expect_identical(anyDuplicated(sources$loc_key), 0L)
})

test_that("the mark for a user name stays out of the rest of an address", {
  urls <- c(
    "https://site.test/s.xml?to=https://one@b.test/x",
    "https://site.test/s.xml?to=https://two@b.test/x"
  )
  expect_identical(create_source_records(urls)$normalized_url, urls)
  expect_identical(
    hide_key_login("https://me@site.test/?to=https://me@b.test/"),
    "https://redacted:@site.test/?to=https://me@b.test/"
  )
})

test_that("a user name in an address that a sitemap lists stays", {
  url <- "https://me@site.test/p"
  scripted_net(list("https://site.test/s.xml" = net_sitemap(url)))
  audit <- audit_sitemap("https://site.test/s.xml")
  expect_identical(audit_urls(audit)$loc, url)
})

test_that("no error repeats a login given as any argument", {
  scripted_net(list())
  url <- "https://me:s3cret@a.test/"
  coded <- "me%3As3cret%40a.test"
  forms <- list(
    url,
    c(k = url),
    c("a", url),
    list(url),
    rlang::set_names("v", url),
    coded,
    c("a", coded),
    rlang::set_names("v", coded),
    rlang::set_names(NA_character_, coded)
  )
  audit <- audit_sitemap(op_file(urlset_xml("https://a.test/1")))
  required <- function(fun) {
    names(Filter(rlang::is_missing, as.list(formals(fun))))
  }
  # What the call needs besides, good enough to come to the argument in hand.
  filler <- function(arg, name) {
    if (grepl("^(audit_[^s]|compare_|print|summary)", name)) {
      return(audit)
    }
    switch(
      arg,
      source_url = "https://a.test/s.xml",
      bytes = "<urlset/>",
      "./missing.xml"
    )
  }
  said <- function(fun, args) {
    heard <- new_entries()
    withCallingHandlers(
      tryCatch(
        do.call(fun, args),
        error = function(e) add_entry(heard, conditionMessage(e))
      ),
      warning = function(w) {
        add_entry(heard, conditionMessage(w))
        invokeRestart("muffleWarning")
      }
    )
    unlist(entry_list(heard))
  }
  shown <- character()
  for (name in getNamespaceExports("sitemapr")) {
    fun <- getExportedValue("sitemapr", name)
    for (arg in setdiff(names(formals(fun)), "...")) {
      others <- setdiff(required(fun), c("...", arg))
      args <- lapply(rlang::set_names(others), filler, name)
      for (form in forms) {
        args[[arg]] <- form
        if (any(grepl("s3cret", said(fun, args), fixed = TRUE))) {
          shown <- c(shown, paste(name, arg))
        }
      }
    }
  }
  expect_identical(shown, character())
})
