# An address can hold a login, "https://user:password@site.test/". Such an
# address is refused, and no error, warning, result, report or printout shows
# the password, however the address is written (#126). One table: every form of
# the address in each place that shows one. A password with a character that
# ends a part of an address has "hunter2" on both sides of it.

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
  "a file address, a domain in it" = "file://IT\\user:hunter2@site.test/s.xml",
  "another scheme" = "ftp://user:hunter2@site.test/s.xml",
  "an internal host" = "https://user:hunter2@10.0.0.7/s.xml"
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
    sitemap_tree = function(url) sitemap_tree(url),
    from_bytes = function(url) sitemap_tree_from_bytes(page, source_url = url),
    report_title = function(url) report_title_input(NULL, url)
  )
  for (place in names(each)) {
    for (form in names(lh_forms)) {
      url <- lh_forms[[form]]
      lh_expect_hidden(function() each[[place]](url), form, place)
    }
  }
  # These pass it on.
  some <- c("as it is", "angle brackets", "a slash in it", "a bad address")
  others <- list(
    read_sitemaps = function(url) read_sitemaps(url),
    validate_sitemap = function(url) validate_sitemap(url),
    validate_sitemaps = function(url) validate_sitemaps(url),
    audit_sitemap = function(url) audit_sitemap(url),
    audit_root = function(url) audit_sitemap(url, from = "root"),
    tree_sitemap = function(url) sitemap_tree(url, from = "sitemap"),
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

# As a redirect, each of these is an address with the login in its path: on the
# same site, and requested there, or a file.
lh_paths <- c(
  "angle brackets",
  "quotes",
  "a no-break space before",
  "a byte order mark",
  "a word before",
  "one slash",
  "no colon",
  "scheme twice",
  "an address before",
  "two addresses, a slash in it",
  "two addresses, quotes",
  "two addresses, a mail address in it",
  "two addresses, a domain in it",
  "a file address, a domain in it"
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
    # The tree itself lists an address that robots.txt gives and that is one.
    lh_expect_hidden(
      function() {
        discover_robots_sitemaps("https://site.test")
        NULL
      },
      form,
      "robots.txt"
    )
  }
  for (form in c("as it is", "a slash in it", "a bad address")) {
    url <- lh_forms[[form]]
    net <- scripted_net(list(
      "https://site.test/moved.xml" = net_moved(url),
      "https://site.test/i.xml" = lh_index(url)
    ))
    none <- fetch_limits(max_redirects = 0)
    calls <- list(
      limit = function() read_sitemap(moved, limits = none),
      probe = function() probe_url(moved),
      audit = function() audit_sitemap(moved),
      tree = function() sitemap_tree(moved, from = "sitemap"),
      child = function() audit_sitemap("https://site.test/i.xml")$problems,
      checks = function() {
        audit <- suppressWarnings(audit_sitemap("https://site.test/i.xml"))
        findings_source_checks(audit_findings(audit))
      }
    )
    for (place in names(calls)) {
      lh_expect_hidden(calls[[place]], form, place)
    }
    expect_no_match(net$asked(), "hunter2")
  }
})

test_that("text without a login stays as it is", {
  addresses <- c(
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
    expect_false(scheme_mistyped(x), info = x)
  }
  names <- c("sitemap@2x.xml", "bytes from me@home", "me@the site.xml")
  for (x in names) {
    expect_identical(hide_login(x), x)
    expect_identical(refused_source_ref(x), x)
  }
  for (x in c(addresses, names, "/tmp/a:b@c.xml")) {
    expect_identical(report_source_label(x), x)
  }
})
