# The robots check under the caller's safety settings, and what it does without
# their login (seor ADR 0016 §1 to §3, #125). helper-scripted-net.R plays the
# network for sitemapr and robotstxtr alike.

skip_on_cran()

rs_site <- "https://site.test"
rs_at <- function(...) paste0(rs_site, ...)

# Values that may appear in no result, message or printout.
rs_login <- "s3cret-login"
rs_key <- "s3cret-key"

rs_policy <- function(..., headers = list(`X-Key` = rs_key)) {
  request_policy(auth = request_auth_bearer(rs_login), headers = headers, ...)
}

rs_audit <- function(x = rs_at("/"), from = "root", ...) {
  audit_sitemap(
    x,
    from = from,
    checks = "robots",
    use_known_paths = FALSE,
    ...
  )
}

# A site whose robots.txt answers `rules` to the login and `other` without it.
rs_guarded <- function(rules, other, ...) {
  routes <- list(...)
  routes[[rs_at("/robots.txt")]] <- function(req, field) {
    if (is.na(field("authorization"))) other else rules
  }
  if (is.null(routes[[rs_at("/s.xml")]])) {
    routes[[rs_at("/s.xml")]] <- net_sitemap(rs_at("/private/1"), rs_at("/2"))
  }
  routes
}

rs_rules <- function(...) {
  net_robots(paste("Sitemap:", rs_at("/s.xml")), "User-agent: *", ...)
}

rs_note <- "ROBOTS_HEADER_HELD_BACK"

expect_no_secret <- function(x) {
  text <- shown_text(x)
  expect_no_match(text, rs_login, fixed = TRUE)
  expect_no_match(text, rs_key, fixed = TRUE)
}

# ---- the settings ------------------------------------------------------------

test_that("the robots check follows a downgrade at \"crawler\", as reads do", {
  skip_if_no_robots_check()
  plain <- function(path) paste0("http://site.test", path)
  net <- scripted_net(list(
    "https://site.test/s.xml" = net_moved(plain("/s.xml"), 301L),
    "https://site.test/robots.txt" = net_moved(plain("/robots.txt"), 301L),
    "http://site.test/s.xml" = net_sitemap(rs_at("/private/1"), rs_at("/2")),
    "http://site.test/robots.txt" = net_robots(
      "User-agent: *",
      "Disallow: /private"
    )
  ))
  res <- validate_sitemap(
    rs_at("/s.xml"),
    check_robots = TRUE,
    policy = request_policy(safety_level = "crawler")
  )
  expect_identical(nrow(found(res, "ROBOTS_DISALLOWED")), 1L)
  expect_identical(nrow(found(res, "ROBOTS_INDETERMINATE")), 0L)

  # At "strict" the sitemap itself is refused; a robots.txt that redirects down
  # is refused with the same code.
  net <- scripted_net(list(
    "https://site.test/s.xml" = net_sitemap(rs_at("/private/1")),
    "https://site.test/robots.txt" = net_moved(plain("/robots.txt"), 301L)
  ))
  res <- validate_sitemap(rs_at("/s.xml"), check_robots = TRUE)
  refused <- found(res, "ROBOTS_INDETERMINATE")
  expect_identical(found_reason(refused), "downgrade")
  expect_match(refused$message, "refused: downgrade; host site.test")
  expect_identical(refused$evidence[[1L]]$excerpt, "refused (downgrade)")
  expect_identical(net$asked("^http:"), character())
})

test_that("a listed range is open to the robots check, and no other", {
  skip_if_no_robots_check()
  net <- scripted_net(list(
    "http://10.20.0.7/s.xml" = net_sitemap(
      "http://10.20.0.7/private/1",
      "http://10.30.0.7/x"
    ),
    "http://10.20.0.7/robots.txt" = net_robots(
      "User-agent: *",
      "Disallow: /private"
    ),
    "http://10.30.0.7/robots.txt" = net_robots("User-agent: *", "Disallow: /")
  ))
  res <- validate_sitemap(
    "http://10.20.0.7/s.xml",
    check_robots = TRUE,
    policy = request_policy(fetch_allow_ranges = "10.20.0.0/16")
  )
  blocked <- found(res, "ROBOTS_DISALLOWED")
  expect_match(blocked$message, "http://10.20.0.7/private/1", fixed = TRUE)
  refused <- found(res, "ROBOTS_INDETERMINATE")
  expect_identical(found_reason(refused), "private")
  expect_match(refused$message, "host 10.30.0.7", fixed = TRUE)
  expect_identical(net$asked("10.30"), character())
})

test_that("a robots.txt redirect is held to the listed range", {
  skip_if_no_robots_check()
  routes <- list(
    "https://site.test/s.xml" = net_sitemap(rs_at("/private/1")),
    "https://site.test/robots.txt" = net_moved("http://10.20.0.7/robots.txt"),
    "http://10.20.0.7/robots.txt" = net_robots(
      "User-agent: *",
      "Disallow: /private"
    )
  )
  policy <- request_policy(
    fetch_allow_ranges = "10.20.0.0/16",
    safety_level = "crawler"
  )
  check <- function(policy) {
    validate_sitemap(rs_at("/s.xml"), check_robots = TRUE, policy = policy)
  }
  # Into the range.
  scripted_net(routes)
  expect_identical(nrow(found(check(policy), "ROBOTS_DISALLOWED")), 1L)

  # Without the range the same redirect is refused, and named by its host.
  net <- scripted_net(routes)
  refused <- found(
    check(request_policy(safety_level = "crawler")),
    "ROBOTS_INDETERMINATE"
  )
  expect_identical(found_reason(refused), "private")
  expect_match(refused$message, "host 10.20.0.7", fixed = TRUE)
  expect_identical(net$asked("10[.]20"), character())

  # From inside the range out of it, to an address and to cloud metadata.
  for (to in c("http://10.30.0.7/robots.txt", "http://169.254.169.254/x")) {
    routes[["http://10.20.0.7/robots.txt"]] <- net_moved(to)
    net <- scripted_net(routes)
    refused <- found(check(policy), "ROBOTS_INDETERMINATE")
    expect_identical(nrow(refused), 1L, info = to)
    expect_match(refused$message, refused_host(to), fixed = TRUE)
    expect_false(to %in% net$asked(), info = to)
  }
})

test_that("both requests for robots.txt name themselves alike", {
  skip_if_no_robots_check()
  routes <- list(
    "https://site.test/robots.txt" = rs_rules("Disallow: /private"),
    "https://site.test/s.xml" = net_sitemap(rs_at("/private/1"))
  )
  net <- scripted_net(routes)
  rs_audit(user_agent = "my-audit/1.0")
  log <- net$log()
  asked <- log$user_agent[log$url == rs_at("/robots.txt")]
  expect_identical(asked, c("my-audit/1.0", "my-audit/1.0"))
  # A User-Agent among the policy's headers wins over the argument, as in
  # sitemapr's own requests.
  net <- scripted_net(routes)
  rs_audit(
    user_agent = "my-audit/1.0",
    policy = request_policy(headers = list(`User-Agent` = "policy/2.0"))
  )
  expect_identical(unique(net$log()$user_agent), "policy/2.0")
})

test_that("a policy edited after request_policy() is checked again", {
  policy <- request_policy()
  policy$safety_level <- "none"
  expect_error(robots_fetch_settings(policy, "ua"), "safety_level")
  policy <- request_policy()
  policy$fetch_allow_ranges <- "10.0.0.0"
  expect_error(robots_fetch_settings(policy, "ua"), "fetch_allow_ranges")
})

# ---- a robotstxtr without the settings ---------------------------------------

rs_old_robotstxtr <- function(env = parent.frame()) {
  local_mocked_bindings(
    robotstxtr_takes_settings = function() FALSE,
    .env = env
  )
}

test_that("an old robotstxtr makes no request, and the check says so", {
  skip_if_not_installed("robotstxtr")
  rs_old_robotstxtr()
  routes <- list(
    "https://site.test/robots.txt" = rs_rules("Disallow: /private"),
    "https://site.test/s.xml" = net_sitemap(
      rs_at("/private/1"),
      "https://other.test/x"
    )
  )
  net <- scripted_net(routes)
  heard <- expect_warning(
    res <- validate_sitemap(rs_at("/s.xml"), check_robots = TRUE),
    class = "sitemapr_robots_unavailable"
  )
  expect_match(conditionMessage(heard), "robotstxtr (>= 0.4.0)", fixed = TRUE)
  expect_match(conditionMessage(heard), "All other checks go on.")
  expect_identical(net$asked("robots"), character())
  expect_false(any(startsWith(res$code, "ROBOTS")))

  # A robots.txt the caller supplies takes no request, so its site is checked.
  net <- scripted_net(routes)
  heard <- expect_warning(
    res <- rs_audit(
      robots_txt = c(
        paste("Sitemap:", rs_at("/s.xml")),
        "User-agent: *",
        "Disallow: /private"
      )
    ),
    class = "sitemapr_robots_unavailable"
  )
  expect_match(conditionMessage(heard), "every site but the one")
  expect_identical(net$asked("robots"), character())
  blocked <- found(res$findings, "ROBOTS_DISALLOWED")
  expect_match(blocked$message, rs_at("/private/1"), fixed = TRUE)
  expect_identical(nrow(found(res$findings, "ROBOTS_INDETERMINATE")), 0L)
})

test_that("robotstxtr 0.3.1's arguments are not taken for enough", {
  skip_if_not_installed("robotstxtr")
  local_mocked_bindings(
    robots_evaluate_url_v1 = function(url, ssrf_guard = TRUE) {
      stop("a request was made")
    },
    .package = "robotstxtr"
  )
  expect_false(robotstxtr_takes_settings())
  scripted_net(list("https://site.test/s.xml" = net_sitemap(rs_at("/1"))))
  expect_warning(
    validate_sitemap(rs_at("/s.xml"), check_robots = TRUE),
    class = "sitemapr_robots_unavailable"
  )
})

# ---- the login ---------------------------------------------------------------

test_that("a site that answers 401 is judged by the copy read with the login", {
  skip_if_no_robots_check()
  for (status in c(401L, 403L)) {
    net <- scripted_net(rs_guarded(
      rs_rules("Disallow: /private"),
      net_page(status = status)
    ))
    res <- rs_audit(policy = rs_policy())
    blocked <- found(res$findings, "ROBOTS_DISALLOWED")
    expect_match(blocked$message, rs_at("/private/1"), fixed = TRUE)
    expect_identical(nrow(found(res$findings, "ROBOTS_INDETERMINATE")), 0L)
    note <- found(res$findings, rs_note)
    expect_identical(nrow(note), 1L)
    expect_match(note$message, sprintf("It got HTTP %d, so it used", status))
    expect_match(note$message, "without 'X-Key', 'Authorization' of")
    # The check asked as a crawler does.
    log <- net$log()
    log <- log[log$url == rs_at("/robots.txt"), ]
    expect_identical(is.na(log$login), c(FALSE, TRUE))
    expect_identical(is.na(log$key), c(FALSE, TRUE))
    expect_no_secret(res)
  }
})

test_that("any other answer to the check stands, and the result says so", {
  skip_if_no_robots_check()
  www <- "https://www.site.test"
  answers <- list(
    absent = list(net_answer("", status = 404L), "It got HTTP 404, and"),
    page = list(net_page(), "got a different file"),
    to_page = list(net_moved(rs_at("/login")), "got a different file"),
    internal = list(net_moved("http://10.0.0.5/"), "It got no answer, and"),
    www = list(net_moved(file.path(www, "robots.txt")), "got a different file"),
    blocks = list(
      net_robots("User-agent: *", "Disallow: /"),
      "got a different file"
    )
  )
  more <- list(
    "https://site.test/login" = net_page(),
    "https://www.site.test/robots.txt" = net_robots(
      "User-agent: *",
      "Disallow: /"
    )
  )
  blocked <- c(
    absent = 0L,
    page = 0L,
    to_page = 0L,
    internal = 0L,
    www = 2L,
    blocks = 2L
  )
  for (name in names(answers)) {
    routes <- rs_guarded(rs_rules("Disallow: /private"), answers[[name]][[1L]])
    net <- scripted_net(c(routes, more))
    res <- rs_audit(policy = rs_policy())
    expect_identical(
      nrow(found(res$findings, "ROBOTS_DISALLOWED")),
      blocked[[name]],
      info = name
    )
    expect_identical(
      nrow(found(res$findings, "ROBOTS_INDETERMINATE")),
      if (name == "internal") 2L else 0L,
      info = name
    )
    note <- found(res$findings, rs_note)
    expect_identical(nrow(note), 1L, info = name)
    expect_match(note$message, answers[[name]][[2L]], info = name)
    # Nothing of the caller's went anywhere but to the site they named.
    log <- net$log()
    elsewhere <- !startsWith(log$url, paste0(rs_site, "/"))
    expect_true(all(is.na(log$login[elsewhere])), info = name)
    expect_true(all(is.na(log$key[elsewhere])), info = name)
    expect_identical(net$asked("10[.]0"), character())
    expect_no_secret(res)
  }
})

test_that("a refused redirect is the same answer with and without a login", {
  # The check has the status of the redirect, and the refused read has none.
  asked <- list(status = 302L, whole = FALSE, body = raw())
  read <- list(status = NA_integer_, whole = FALSE, body = NULL)
  expect_identical(
    robots_compare_reads(asked, read),
    "It got no answer, as did the search for sitemaps with them."
  )
})

test_that("the login's copy is not used where it may be another site's", {
  skip_if_no_robots_check()
  # With the login robots.txt leads to another site, so the copy is that
  # site's, read without the login. The check's own 401 stands.
  routes <- rs_guarded(
    net_moved("https://cdn.test/robots.txt"),
    net_page(status = 401L),
    "https://cdn.test/robots.txt" = rs_rules("Disallow: /private")
  )
  net <- scripted_net(routes)
  res <- rs_audit(policy = rs_policy())
  expect_identical(nrow(found(res$findings, "ROBOTS_DISALLOWED")), 0L)
  log <- net$log()
  expect_true(all(is.na(log$login[grepl("cdn", log$url, fixed = TRUE)])))

  # A web page in place of the file has no rules to use either.
  page <- rs_rules("Disallow: /private")
  page$body <- c(charToRaw("<!DOCTYPE html>\n"), as.raw(page$body))
  page$headers[["Content-Type"]] <- "text/html"
  scripted_net(rs_guarded(page, net_page(status = 401L)))
  res <- audit_sitemap(
    rs_at("/"),
    from = "root",
    checks = "robots",
    policy = rs_policy()
  )
  expect_identical(nrow(found(res$findings, rs_note)), 1L)
  expect_identical(nrow(found(res$findings, "ROBOTS_DISALLOWED")), 0L)

  # Nor does it where a redirect of the check ends in a 401: that is the answer
  # of another address.
  routes <- rs_guarded(
    rs_rules("Disallow: /private"),
    net_moved(rs_at("/login")),
    "https://site.test/login" = net_page(status = 401L)
  )
  scripted_net(routes)
  res <- rs_audit(policy = rs_policy())
  expect_identical(nrow(found(res$findings, "ROBOTS_DISALLOWED")), 0L)
  expect_identical(nrow(found(res$findings, "ROBOTS_INDETERMINATE")), 2L)
  # That a login page allows every URL would contradict these two.
  expect_match(
    found(res$findings, rs_note)$message,
    paste(
      "It got HTTP 401, and the search for sitemaps got HTTP 200 with them.",
      "The check goes by what it got itself. To check by the other, pass its",
      "text as `robots_txt`."
    ),
    fixed = TRUE
  )
})

test_that("a Basic login appears in no result, warning or error", {
  skip_if_no_robots_check()
  policy <- request_policy(auth = request_auth_basic("me", rs_login))
  coded <- base64_encode(paste0("me:", rs_login))
  net <- scripted_net(rs_guarded(
    rs_rules("Disallow: /private"),
    net_page(status = 401L),
    "https://site.test/gone" = net_page(status = 401L),
    "https://site.test/i.xml" = net_answer(
      index_xml(rs_at("/gone")),
      "application/xml"
    )
  ))
  heard <- new.env(parent = emptyenv())
  res <- withCallingHandlers(
    list(
      rs_audit(policy = policy),
      probe_url(rs_at("/gone"), policy = policy),
      # Only the status of a child is a warning (#146).
      read_sitemap(rs_at("/i.xml"), policy = policy),
      tryCatch(
        read_sitemap(rs_at("/gone"), policy = policy),
        error = condition_fields
      )
    ),
    warning = function(cnd) {
      heard$text <- c(heard$text, conditionMessage(cnd))
      invokeRestart("muffleWarning")
    }
  )
  expect_true(any(grepl(coded, net$log()$login, fixed = TRUE)))
  expect_gt(length(heard$text), 0L)
  text <- paste(c(shown_text(res), heard$text), collapse = "\n")
  expect_no_match(text, rs_login, fixed = TRUE)
  expect_no_match(text, coded, fixed = TRUE)
})

test_that("a sitemap given alone gets the call that reads both", {
  skip_if_no_robots_check()
  net <- scripted_net(rs_guarded(
    rs_rules("Disallow: /private"),
    net_page(status = 401L)
  ))
  res <- validate_sitemap(
    rs_at("/s.xml"),
    check_robots = TRUE,
    policy = rs_policy()
  )
  note <- found(res, rs_note)
  expect_identical(nrow(note), 1L)
  expect_match(
    note$message,
    paste(
      "audit_sitemap(\"https://site.test\", from = \"root\",",
      "checks = \"robots\", policy = <the policy>)"
    ),
    fixed = TRUE
  )
  expect_identical(note$subject_ref, "https://site.test#report:robots-headers")
  # Not one request for robots.txt had the login.
  log <- net$log()
  expect_true(all(is.na(log$login[grepl("robots", log$url, fixed = TRUE)])))
  expect_no_secret(res)
})

test_that("the note names each site once, and only those the login goes to", {
  skip_if_no_robots_check()
  routes <- list(
    "https://site.test/s.xml" = net_sitemap(
      rs_at("/1"),
      rs_at("/2"),
      "https://other.test/x"
    ),
    "https://site.test/robots.txt" = net_robots("User-agent: *", "Disallow:"),
    "https://other.test/robots.txt" = net_robots("User-agent: *", "Disallow:")
  )
  scripted_net(routes)
  res <- validate_sitemap(
    rs_at("/s.xml"),
    check_robots = TRUE,
    policy = rs_policy()
  )
  expect_identical(
    found(res, rs_note)$subject_ref,
    "https://site.test#report:robots-headers"
  )
  # Without a login or a header there is nothing to say.
  scripted_net(routes)
  res <- validate_sitemap(rs_at("/s.xml"), check_robots = TRUE)
  expect_identical(nrow(found(res, rs_note)), 0L)
  scripted_net(routes)
  res <- validate_sitemap(
    rs_at("/s.xml"),
    check_robots = TRUE,
    policy = request_policy(headers = list(`User-Agent` = "mine/1"))
  )
  expect_identical(nrow(found(res, rs_note)), 0L)

  # Every site in a file of the caller's gets their login with its pages, so
  # each is named whose page was read.
  file <- withr::local_tempfile(fileext = ".xml")
  writeBin(routes[["https://site.test/s.xml"]]$body, file)
  pages <- list(net_page(), net_page(), net_page())
  names(pages) <- c(rs_at("/1"), rs_at("/2"), "https://other.test/x")
  routes <- c(routes, pages)
  scripted_net(routes)
  res <- validate_sitemap(file, check_robots = TRUE, policy = rs_policy())
  expect_identical(nrow(found(res, rs_note)), 0L)
  scripted_net(routes)
  res <- validate_sitemap(
    file,
    check_robots = TRUE,
    inspect_pages = TRUE,
    policy = rs_policy()
  )
  expect_setequal(
    found(res, rs_note)$subject_ref,
    paste0(
      c("https://site.test", "https://other.test"),
      "#report:robots-headers"
    )
  )
  expect_no_secret(res)
  net <- scripted_net(routes)
  res <- validate_sitemap(
    file,
    check_robots = TRUE,
    inspect_pages = TRUE,
    page_sample = 1L,
    policy = rs_policy()
  )
  page <- setdiff(net$log()$url, net$asked("robots"))
  expect_length(page, 1L)
  expect_identical(
    found(res, rs_note)$subject_ref,
    paste0(url_site(page), "#report:robots-headers")
  )
})

test_that("a site the caller named gets the advice when `carry` has it all", {
  skip_if_no_robots_check()
  routes <- list(
    "https://site.test/s.xml" = net_sitemap(rs_at("/1")),
    "https://site.test/robots.txt" = net_robots("User-agent: *", "Disallow:")
  )
  scripted_net(routes)
  policy <- request_policy(headers = list(`X-Key` = rs_key), carry = "X-Key")
  res <- validate_sitemap(rs_at("/s.xml"), check_robots = TRUE, policy = policy)
  expect_match(
    found(res, rs_note)$message,
    "audit_sitemap(\"https://site.test\"",
    fixed = TRUE
  )
})

test_that("the check of the sitemap itself says why it has no answer", {
  skip_if_no_robots_check()
  scripted_net(list(
    "https://site.test/s.xml" = net_sitemap("https://pages.test/a"),
    "https://site.test/robots.txt" = net_moved("http://site.test/robots.txt"),
    "https://pages.test/robots.txt" = net_robots("User-agent: *", "Disallow:")
  ))
  res <- audit_sitemap(rs_at("/s.xml"), checks = "robots")
  rows <- findings_evidence(res$findings)
  expect_match(
    rows$reason[rows$stage == "robots-sitemap"],
    "gave no decision (the request for it was refused: downgrade; host",
    fixed = TRUE
  )
})

test_that("a site that got a `carry` header is named with that header alone", {
  skip_if_no_robots_check()
  child <- "https://child.test/c.xml"
  scripted_net(list(
    "https://site.test/i.xml" = net_answer(
      sprintf(
        paste0(
          "<sitemapindex ",
          "xmlns=\"http://www.sitemaps.org/schemas/sitemap/0.9\">",
          "<sitemap><loc>%s</loc></sitemap></sitemapindex>"
        ),
        child
      ),
      "application/xml"
    ),
    "https://child.test/c.xml" = net_sitemap("https://child.test/1"),
    "https://child.test/robots.txt" = net_robots("User-agent: *", "Disallow:"),
    "https://site.test/robots.txt" = net_robots("User-agent: *", "Disallow:")
  ))
  res <- validate_sitemap(
    rs_at("/i.xml"),
    check_robots = TRUE,
    policy = rs_policy(carry = "X-Key")
  )
  # The index's own address is checked against its robots.txt too.
  note <- found(res, rs_note)
  expect_identical(
    note$subject_ref,
    paste0(
      c("https://child.test", "https://site.test"),
      "#report:robots-headers"
    )
  )
  note <- note[1L, ]
  expect_match(note$message, "'x-key'", ignore.case = TRUE)
  expect_no_match(note$message, "authorization", ignore.case = TRUE)
  # Whoever wrote the index chose that site, so no advice to send it the login.
  expect_no_match(note$message, "audit_sitemap", fixed = TRUE)
  expect_no_secret(res)
})
