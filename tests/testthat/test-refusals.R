# A refused request gives its reason everywhere (seor ADR 0016 §4, #125): the
# code of ssrfr in a field of its own, and the refused host in the message. And
# an audit from a site's root that read nothing says why.

skip_on_cran()

rf_site <- "https://site.test"
rf_inside <- "http://10.20.0.7/s.xml"
rf_unread <- "http://999.1.1.1/s.xml"

rf_index <- function(...) {
  net_answer(
    paste0(
      "<sitemapindex xmlns=\"http://www.sitemaps.org/schemas/sitemap/0.9\">",
      paste0("<sitemap><loc>", c(...), "</loc></sitemap>", collapse = ""),
      "</sitemapindex>"
    ),
    "application/xml"
  )
}

rf_cnd <- function(expr) {
  tryCatch(
    {
      expr
      NULL
    },
    error = function(cnd) cnd
  )
}

test_that("one refused address has its code and host in every function", {
  net <- scripted_net(list(
    "https://site.test/i.xml" = rf_index(rf_inside),
    "https://site.test/moved.xml" = net_moved("https://10.20.0.7/s.xml"),
    "https://site.test/robots.txt" = net_robots(paste("Sitemap:", rf_inside)),
    "https://site.test/pages.xml" = net_sitemap(file.path(rf_site, "p")),
    "https://site.test/p" = net_moved("https://10.20.0.7/p"),
    "https://ok.test/s.xml" = net_sitemap("https://ok.test/1")
  ))

  cnd <- rf_cnd(read_sitemap(rf_inside))
  expect_s3_class(cnd, "sitemapr_ssrf_blocked")
  expect_identical(cnd$reason, "private")
  expect_identical(cnd$host, "10.20.0.7")
  expect_match(
    conditionMessage(cnd),
    "was refused (private; host 10.20.0.7)",
    fixed = TRUE
  )
  # After a redirect it is not the host the caller typed.
  cnd <- rf_cnd(read_sitemap(file.path(rf_site, "moved.xml")))
  expect_identical(cnd$host, "10.20.0.7")
  expect_match(conditionMessage(cnd), "host 10.20.0.7", fixed = TRUE)

  said <- function(table) {
    row <- table[!is.na(table$reason_code), ]
    expect_identical(unique(row$reason_code), "private")
    row
  }
  problems_of <- function(x) {
    row <- said(sitemap_problems(x))
    expect_match(row$message, "host 10.20.0.7", fixed = TRUE)
  }
  problems_of(read_sitemaps(c(rf_inside, "https://ok.test/s.xml")))
  problems_of(read_sitemap(file.path(rf_site, "i.xml")))

  finding_of <- function(findings, code) {
    row <- found(findings, code)
    expect_identical(nrow(row), 1L)
    expect_identical(found_reason(row), "private")
    expect_match(row$message, "host 10.20.0.7", fixed = TRUE)
  }
  finding_of(
    validate_sitemaps(c(rf_inside, "https://ok.test/s.xml")),
    "FETCH_SSRF_BLOCKED"
  )
  finding_of(
    validate_sitemap(file.path(rf_site, "i.xml")),
    "FETCH_SSRF_BLOCKED"
  )
  finding_of(audit_sitemap(rf_inside)$findings, "FETCH_SSRF_BLOCKED")
  audit <- audit_sitemap(rf_site, from = "root", use_known_paths = FALSE)
  finding_of(audit$findings, "FETCH_SSRF_BLOCKED")
  expect_identical(said(audit_tree(audit))$reason, "blocked")
  finding_of(
    validate_sitemap(file.path(rf_site, "pages.xml"), inspect_pages = TRUE),
    "PAGE_SSRF_BLOCKED"
  )

  for (tree in list(
    discover_sitemaps(rf_site, use_known_paths = FALSE),
    discover_sitemaps(rf_inside, from = "sitemap"),
    discover_sitemaps(file.path(rf_site, "i.xml"), from = "sitemap")
  )) {
    expect_identical(said(tree)$reason, "blocked")
  }

  probe <- probe_url(rf_inside)
  expect_identical(probe$reason_code, "private")
  expect_match(probe$suggested_next, "fetch_allow_ranges", fixed = TRUE)
  expect_match(probe$problems$message, "host 10.20.0.7", fixed = TRUE)
  expect_identical(probe$problems$reason_code, "private")

  expect_identical(net$asked("10[.]20"), character())
})

test_that("a robots finding for a refused address has the code too", {
  skip_if_no_robots_check()
  scripted_net(list(
    "https://site.test/s.xml" = net_sitemap("http://10.20.0.7/1")
  ))
  row <- found(
    validate_sitemap(file.path(rf_site, "s.xml"), check_robots = TRUE),
    "ROBOTS_INDETERMINATE"
  )
  row <- row[!is.na(found_reason(row)), ]
  expect_identical(found_reason(row), "private")
  expect_match(row$message, "refused: private; host 10.20.0.7", fixed = TRUE)
})

test_that("a finding says what to do about a refused address", {
  scripted_net(list(
    "https://site.test/i.xml" = rf_index(rf_inside),
    "https://site.test/down.xml" = net_moved("http://site.test/s.xml")
  ))
  row <- found(
    validate_sitemap(file.path(rf_site, "i.xml")),
    "FETCH_SSRF_BLOCKED"
  )
  expect_match(row$remediation_hint, "fetch_allow_ranges", fixed = TRUE)
  audit <- audit_sitemap(file.path(rf_site, "down.xml"))
  row <- found(audit$findings, "FETCH_SSRF_BLOCKED")
  expect_match(row$remediation_hint, "safety_level", fixed = TRUE)
})

test_that("the advice fits the code", {
  codes <- ssrfr::ssrf_vocabulary("reason_codes")$code
  ranges <- vapply(codes, refusal_advice, "")
  ranges <- codes[grepl("fetch_allow_ranges", ranges, fixed = TRUE)]
  expect_setequal(ranges, listable_reasons)
  addresses <- c(
    "http://127.0.0.1/",
    "http://10.0.0.1/",
    "http://169.254.1.1/",
    "http://100.64.0.1/",
    "http://0.0.0.0/",
    "http://224.0.0.1/",
    "http://240.0.0.1/",
    "http://[::ffff:127.0.0.1]/",
    "http://[64:ff9b::7f00:1]/",
    "http://[2002:7f00:1::]/"
  )
  open <- ssrfr::ssrf_policy(allow_ranges = c("0.0.0.0/0", "::/0"))
  for (url in addresses) {
    code <- ssrfr::ssrf_inspect_url(url, ssrfr::ssrf_policy())$code
    lifted <- is.na(ssrfr::ssrf_inspect_url(url, open)$code)
    expect_identical(code %in% listable_reasons, lifted, info = url)
  }
})

test_that("a refused host has its address beside it", {
  expect_identical(
    refusal_text("private", "intranet.test", "10.20.0.7"),
    "private; host intranet.test at 10.20.0.7"
  )
  expect_identical(
    refusal_text("private", "10.20.0.7", "10.20.0.7"),
    "private; host 10.20.0.7"
  )
  expect_identical(refusal_text("parse"), "parse")
})

test_that("a login that a server puts into an address is shown nowhere", {
  to <- c(
    "http://user:hunter2@inner.test/s.xml",
    "https://user:hunter2@inner.test/s.xml",
    "https://user:hunter2@999.1.1.1/s.xml",
    "https://user:hunt/er2@inner.test/s.xml"
  )
  for (url in to) {
    scripted_net(list(
      "https://site.test/s.xml" = net_moved(url),
      "https://site.test/i.xml" = rf_index(url)
    ))
    shown <- shown_text(list(
      condition_fields(rf_cnd(read_sitemap(file.path(rf_site, "s.xml")))),
      condition_fields(rf_cnd(read_sitemap(
        file.path(rf_site, "s.xml"),
        limits = fetch_limits(max_redirects = 0)
      ))),
      probe_url(file.path(rf_site, "s.xml")),
      audit_sitemap(file.path(rf_site, "s.xml"))$findings,
      audit_sitemap(file.path(rf_site, "i.xml"))$problems
    ))
    expect_no_match(shown, "hunt", info = url)
  }
})

test_that("the login in the caller's own address is not in a result", {
  net <- scripted_net(list())
  url <- "https://user:hunter2@site.test/s.xml"
  probe <- probe_url(url)
  expect_identical(probe$url, file.path(rf_site, "s.xml"))
  # The advice holds for an address that a server gave too.
  expect_match(probe$suggested_next, "pass a login of your own")
  page <- net_sitemap(file.path(rf_site, "p"))$body
  tree <- discover_sitemaps_from_bytes(page, source_url = url)
  expect_identical(tree$sitemap_url, file.path(rf_site, "s.xml"))
  expect_no_match(shown_text(list(probe, tree)), "hunter2")
  expect_null(net$log())
  # A report on what was read before does not ask for the address.
  audit <- audit_sitemap(file.path(rf_site, "gone.xml"))
  page <- paste(as.character(report_sitemap(url, audit = audit)), collapse = "")
  expect_match(page, "Sitemap report . https://site.test/s.xml")
  expect_no_match(page, "hunter2")
})

test_that("a server cannot write into a message", {
  scripted_net(list(
    "https://site.test/s.xml" = net_moved(
      "http://a b/ was refused (private; host 10.0.0.1)\033[2J"
    )
  ))
  cnd <- rf_cnd(read_sitemap(file.path(rf_site, "s.xml")))
  expect_identical(cnd$reason, "parse")
  expect_match(conditionMessage(cnd), "b/%20was%20refused", fixed = TRUE)
  expect_no_match(conditionMessage(cnd), "\033", fixed = TRUE)
  # Nor with C1 controls and marks that turn the direction of the text.
  expect_identical(
    escape_controls("\u00e9\u0085\u202eb"),
    "\u00e9%C2%85%E2%80%AEb"
  )
  # A bad line of robots.txt is quoted without its login, and not whole.
  lines <- paste0(
    "Sitemap: ",
    c(
      "\033[2Jall fine",
      "htp://user:hunter2@a.test/s",
      strrep("x", 1000L),
      "https:/user:hunter2@a.test/s.xml",
      "<https://user:hunter2@a.test/s.xml>",
      "https//user:hunter2@a.test/s.xml",
      "https://user%3Ahunter2%40a.test/s.xml",
      "https://user:99999/hunter2@a.test/s.xml"
    )
  )
  cnd <- rlang::catch_cnd(parse_robots_sitemaps(paste(lines, collapse = "\n")))
  expect_s3_class(cnd, "sitemapr_robots_bad_directive")
  expect_match(
    conditionMessage(cnd),
    "%1B[2Jall%20fine, htp://a.t",
    fixed = TRUE
  )
  expect_no_match(conditionMessage(cnd), "hunter2|x{201}")
})

test_that("a robots.txt refused in the search for sitemaps is a problem", {
  # A usual address works, so nothing else would tell that one is missing.
  net <- scripted_net(list(
    "https://site.test/robots.txt" = net_moved("https://10.20.0.7/robots.txt"),
    "https://site.test/sitemap.xml" = net_sitemap(file.path(rf_site, "p"))
  ))
  audit <- audit_sitemap(rf_site, from = "root")
  for (problems in list(
    audit$problems,
    sitemap_problems(discover_sitemaps(rf_site))
  )) {
    row <- problems[which(problems$reason_code == "private"), ]
    expect_identical(row$subject_ref, file.path(rf_site, "robots.txt"))
    expect_match(row$message, "refused (private; host 10.20.0.7)", fixed = TRUE)
    expect_match(row$message, "Hint: this is an internal or reserved address")
  }
  expect_identical(nrow(audit$urls), 1L)
  expect_identical(net$asked("10[.]20"), character())

  # One that is missing or fails is none.
  for (answer in list(net_answer("", status = 404L), net_timeout())) {
    scripted_net(list(
      "https://site.test/robots.txt" = answer,
      "https://site.test/sitemap.xml" = net_sitemap(file.path(rf_site, "p"))
    ))
    expect_identical(nrow(audit_sitemap(rf_site, from = "root")$problems), 0L)
  }
})

test_that("a finding has no reason code where nothing was refused", {
  scripted_net(list(
    "https://site.test/s.xml" = net_answer("", status = 410L),
    "https://ok.test/s.xml" = net_sitemap("https://ok.test/1")
  ))
  sources <- file.path(c(rf_site, "https://ok.test"), "s.xml")
  res <- audit_sitemap(sources)
  row <- found(res$findings, "FETCH_FAILED")
  expect_named(row$evidence[[1L]], c("excerpt", "line", "column"))
  expect_identical(row$remediation_hint, NA_character_)
  expect_true(all(is.na(sitemap_problems(read_sitemaps(sources))$reason_code)))
  tree <- discover_sitemaps(sources[[1L]], from = "sitemap")
  expect_identical(tree$reason_code, NA_character_)
})

test_that("an address that cannot be read is a failed fetch, not a refusal", {
  net <- scripted_net(list(
    "https://site.test/robots.txt" = net_robots(
      "Sitemap: https://site.test/gone.xml"
    ),
    "https://site.test/gone.xml" = net_moved("https://999.1.1.1/s.xml"),
    "https://site.test/i.xml" = rf_index(rf_unread),
    "https://site.test/pages.xml" = net_sitemap(
      file.path(rf_site, "p"),
      rf_unread
    ),
    "https://site.test/p" = net_moved("https://999.1.1.1/p")
  ))
  code <- ssrfr::ssrf_inspect_url(rf_unread, ssrfr::ssrf_policy())$code
  expect_true(code %in% fetch_unreadable_reasons)

  tree <- discover_sitemaps(rf_site, use_known_paths = FALSE)
  expect_identical(tree$reason, "unreachable")
  expect_identical(tree$reason_code, code)

  read <- validate_sitemap(file.path(rf_site, "i.xml"))
  row <- found(read, "FETCH_FAILED")
  expect_identical(found_reason(row), code)
  expect_match(row$message, "cannot be read")

  pages <- validate_sitemap(
    file.path(rf_site, "pages.xml"),
    inspect_pages = TRUE
  )
  expect_identical(nrow(found(pages, "PAGE_SSRF_BLOCKED")), 0L)
  row <- found(pages, "PAGE_FETCH_FAILED")
  expect_identical(unique(found_reason(row)), code)
  expect_match(row$message, "unreadable")
})

# ---- an audit from the root that read nothing --------------------------------

rf_unread_site <- function(audit) {
  row <- audit$findings
  expect_identical(nrow(row), 1L)
  row
}

test_that("an audit of a refused site says so", {
  net <- scripted_net(list())
  audit <- audit_sitemap("https://10.20.0.7/", from = "root")
  row <- rf_unread_site(audit)
  expect_identical(row$code, "FETCH_SSRF_BLOCKED")
  expect_identical(found_reason(row), "private")
  expect_match(row$message, "refused (private; host 10.20.0.7)", fixed = TRUE)
  expect_match(row$message, "https://10.20.0.7/robots.txt", fixed = TRUE)
  expect_null(net$log())

  # Without robots.txt too: the usual addresses were refused.
  audit <- audit_sitemap(
    "https://10.20.0.7/",
    from = "root",
    use_robots = FALSE
  )
  expect_identical(rf_unread_site(audit)$code, "FETCH_SSRF_BLOCKED")
  # A redirect of the whole site to an internal address names that address.
  scripted_net(list("https://site.test" = net_moved("https://10.20.0.7/")))
  row <- rf_unread_site(audit_sitemap(rf_site, from = "root"))
  expect_identical(row$code, "FETCH_SSRF_BLOCKED")
  expect_match(row$message, "host 10.20.0.7", fixed = TRUE)
})

test_that("an audit of a site that answers 401 says whether it had a login", {
  scripted_net(list("https://site.test" = net_page(status = 401L)))
  row <- rf_unread_site(audit_sitemap(rf_site, from = "root"))
  expect_identical(row$code, "FETCH_FAILED")
  expect_match(row$message, "HTTP 401", fixed = TRUE)
  expect_match(row$message, "It carried no login.", fixed = TRUE)

  policy <- request_policy(auth = request_auth_bearer("s3cret-login"))
  scripted_net(list("https://site.test" = net_page(status = 401L)))
  audit <- audit_sitemap(rf_site, from = "root", policy = policy)
  row <- rf_unread_site(audit)
  expect_match(row$message, "It carried 'Authorization'", ignore.case = TRUE)
  expect_no_match(shown_text(audit), "s3cret-login", fixed = TRUE)

  # On the way to another site the login stays behind, which may be the reason.
  scripted_net(list(
    "https://site.test" = function(req, field) {
      net_moved(sub("site.test", "www.site.test", req$url, fixed = TRUE))
    },
    "https://www.site.test" = net_page(status = 401L)
  ))
  audit <- audit_sitemap(rf_site, from = "root", policy = policy)
  row <- found(audit$findings, "FETCH_FAILED")
  expect_match(row$message, "does not get 'Authorization'", ignore.case = TRUE)
  # A header in `carry` went there.
  carried <- request_policy(
    auth = request_auth_bearer("s3cret-login"),
    headers = list(`X-Key` = "k"),
    carry = "X-Key"
  )
  audit <- audit_sitemap(rf_site, from = "root", policy = carried)
  row <- found(audit$findings, "FETCH_FAILED")
  expect_match(row$message, "does not get 'Authorization' of")
})

test_that("an audit of a site that times out or is dead says so", {
  scripted_net(list("https://site.test" = net_timeout()))
  row <- rf_unread_site(audit_sitemap(rf_site, from = "root"))
  expect_identical(row$code, "FETCH_TIMEOUT")
  expect_match(row$message, "No sitemap of https://site.test could be read")

  # Nobody knows whether a dead one got the login.
  scripted_net(list())
  policy <- request_policy(auth = request_auth_bearer("s3cret-login"))
  audit <- audit_sitemap(rf_site, from = "root", policy = policy)
  row <- rf_unread_site(audit)
  expect_identical(row$code, "FETCH_FAILED")
  expect_no_match(row$message, "carried")
})

test_that("a site that answered and has no sitemap gets no finding", {
  scripted_net(list("https://site.test" = net_answer("", status = 404L)))
  audit <- audit_sitemap(rf_site, from = "root")
  expect_identical(nrow(audit$findings), 0L)
  # robots.txt was read, and names no sitemap.
  scripted_net(list(
    "https://site.test/robots.txt" = net_robots("User-agent: *", "Disallow:"),
    "https://site.test" = net_answer("", status = 404L)
  ))
  audit <- audit_sitemap(rf_site, from = "root")
  expect_identical(nrow(audit$findings), 0L)
})
