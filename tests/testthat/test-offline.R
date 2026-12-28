# `offline = TRUE` keeps a call to the files at hand (#69, ADR-015).

of_code <- "INDEX_CHILDREN_NOT_READ"

# Fails a test that fetches anything, with a mock that would answer.
of_no_web <- function(env = parent.frame()) {
  httr2::local_mocked_responses(
    function(req) stop("fetched ", req$url),
    env = env
  )
}

test_that("offline, an index is checked alone and says what was not read", {
  of_no_web()
  bad <- '<sitemap><loc>/x.xml</loc><lastmod>yesterday</lastmod></sitemap>'
  index <- op_file(sub(
    "</sitemapindex>",
    paste0(bad, "</sitemapindex>"),
    op_index("a.xml", "b.xml"),
    fixed = TRUE
  ))
  notice <- "Offline: the 3 sitemaps this index lists were not read."
  expect_silent(rows <- read_sitemap(index, offline = TRUE))
  expect_identical(nrow(rows), 0L)
  expect_identical(sitemap_sources(rows)$final_url, index)
  expect_identical(sitemap_problems(rows)$message, notice)
  expect_identical(sitemap_problems(rows)$severity, "warning")

  findings <- validate_sitemap(index, offline = TRUE)
  expect_in(
    c("PROTOCOL_URL_NOT_ABSOLUTE", "PROTOCOL_LASTMOD_INVALID"),
    findings$code
  )
  found <- findings[findings$code == of_code, ]
  expect_identical(found$severity, "info")
  expect_identical(found$subject_type, "report")
  expect_identical(found$subject_ref, paste0(index, "#report:offline"))
  expect_identical(found$message, notice)

  for (collect in c(TRUE, FALSE)) {
    audit <- audit_sitemap(index, offline = TRUE, collect = collect)
    expect_identical(audit_findings(audit), findings)
    expect_identical(audit_problems(audit), sitemap_problems(rows))
  }

  one <- validate_sitemap(op_file(op_index("a.xml")), offline = TRUE)
  expect_match(one$message, "the 1 sitemap this index lists was not read")
  # Two ways to write one address are one sitemap, as they are online.
  same <- sub("//example", "//EXAMPLE", op_index("a.xml"), fixed = TRUE)
  same <- op_file(sub(
    "</sitemapindex>",
    paste0(
      "<sitemap><loc>",
      op_url("a.xml"),
      "</loc></sitemap></sitemapindex>"
    ),
    same,
    fixed = TRUE
  ))
  one <- sitemap_problems(read_sitemap(same, offline = TRUE))
  expect_match(one$message, "the 1 sitemap this index lists was not read")
})

test_that("offline, the checks of an index's children are left open", {
  of_no_web()
  index <- op_file(op_index("a.xml"))
  checks <- check_verdicts(validate_sitemap(index, offline = TRUE))
  verdict <- function(code) checks$verdict[checks$code == code]
  expect_identical(verdict(of_code), "fired")
  expect_identical(verdict("FETCH_FAILED"), "not-run")
  expect_identical(verdict("INDEX_CYCLE_DETECTED"), "not-run")
  expect_identical(verdict("PROTOCOL_URL_NOT_ABSOLUTE"), "partial")
  expect_identical(verdict("PROTOCOL_LOC_MISSING"), "partial")
  at <- match("INDEX_CYCLE_DETECTED", checks$code)
  expect_identical(checks$missed[[at]], of_code)
  # Only the notice says so.
  expect_identical(sum(checks$verdict == "fired"), 1L)

  html <- as.character(report_sitemap(index, offline = TRUE))
  expect_match(html, "the 1 sitemap this index lists was not read")
})

test_that("offline changes nothing for a sitemap that needs no web", {
  of_no_web()
  files <- list(
    op_file(op_urlset("1", "2")),
    op_file(paste0(op_url("1"), "\n"), ".txt"),
    op_file(op_gzip(op_tar(list("a.xml" = op_urlset("1")))), ".tar.gz")
  )
  for (file in files) {
    expect_identical(read_sitemap(file, offline = TRUE), read_sitemap(file))
    findings <- validate_sitemap(file, offline = TRUE)
    # But for the record of the setting itself.
    settings <- findings_settings(findings)
    expect_identical(settings[["offline"]], "TRUE")
    settings[["offline"]] <- "FALSE"
    expect_identical(
      run_manifest_set_settings(findings, settings),
      validate_sitemap(file)
    )
  }
})

test_that("a source that is not a file stops an offline call", {
  of_no_web()
  file <- op_file(op_urlset("1"))
  opened <- new.env(parent = emptyenv())
  opened$n <- 0L
  read <- sitemapr_test_internal("read_local_source")
  local_mocked_bindings(read_local_source = function(...) {
    opened$n <- opened$n + 1L
    read(...)
  })
  # A path that does not exist reads as a host.
  others <- c("https://example.com/a.xml", "example.com", "no-such-file.xml")
  one <- list(read_sitemap, validate_sitemap, validate_sitemap_ruleset)
  several <- list(
    read_sitemaps,
    validate_sitemaps,
    validate_sitemaps_ruleset,
    audit_sitemap
  )
  calls <- c(
    one,
    lapply(several, function(call) {
      function(x, ...) call(c(file, x), ...)
    })
  )
  for (call in calls) {
    for (other in others) {
      cnd <- expect_error(
        call(other, offline = TRUE),
        class = "sitemapr_offline"
      )
      expect_s3_class(cnd, "sitemapr_bad_input")
      expect_match(conditionMessage(cnd), other, fixed = TRUE)
    }
  }
  expect_error(
    report_sitemap(others[[1L]], offline = TRUE),
    class = "sitemapr_offline"
  )
  # Before the first source is opened.
  expect_identical(opened$n, 0L)
  # No secret in the message.
  for (scheme in c("https://", "")) {
    source <- paste0(scheme, "me:pw@example.com/a.xml?key=1")
    cnd <- expect_error(
      read_sitemap(source, offline = TRUE),
      class = "sitemapr_offline"
    )
    shown <- paste0("'", scheme, "example.com/a.xml'")
    expect_match(conditionMessage(cnd), shown, fixed = TRUE)
    expect_no_match(conditionMessage(cnd), "pw|key")
  }
})

test_that("an offline call that asks for the web by name is refused", {
  of_no_web()
  file <- op_file(op_urlset("1"))
  refused <- function(expr, arg) {
    cnd <- expect_error(expr, class = "sitemapr_offline")
    expect_match(conditionMessage(cnd), arg, fixed = TRUE)
  }
  refused(
    validate_sitemap(file, offline = TRUE, check_robots = TRUE),
    "check_robots"
  )
  refused(
    validate_sitemap(file, offline = TRUE, inspect_pages = TRUE),
    "inspect_pages"
  )
  refused(
    validate_sitemap_ruleset(
      file,
      robots_context = robots_context(),
      offline = TRUE
    ),
    "robots"
  )
  refused(
    audit_sitemap("https://example.com", from = "root", offline = TRUE),
    'from = "root"'
  )
  audit <- audit_sitemap(file, offline = TRUE)
  expect_error(
    report_sitemap(file, audit = audit, offline = NA),
    "`offline` must be TRUE or FALSE",
    class = "sitemapr_bad_input"
  )
  for (bad in list(NA, "yes", NULL, c(TRUE, FALSE))) {
    expect_error(
      read_sitemap(file, offline = bad),
      "`offline` must be TRUE or FALSE",
      class = "sitemapr_bad_input"
    )
  }
})

test_that("offline, an index with too many entries is told so", {
  of_no_web()
  code <- "INDEX_CHILD_COUNT_EXCEEDED"
  # Listed twice, `a.xml` counts once.
  index <- op_file(op_index("a.xml", "b.xml", "c.xml", "a.xml"))
  check <- function(max) {
    limits <- index_limits(max_children = max)
    f <- validate_sitemap(index, offline = TRUE, index_limits = limits)
    audit <- audit_sitemap(index, offline = TRUE, index_limits = limits)
    expect_identical(audit_findings(audit), f)
    f
  }
  found <- check(2)
  found <- found[found$code == code, ]
  expect_identical(found$severity, "error")
  expect_match(found$message, "lists 3 children, more than the limit of 2.$")
  fits <- check(3)
  expect_false(code %in% fits$code)
  notice <- fits$message[fits$code == of_code]
  expect_match(notice, "the 3 sitemaps this index lists")
  # A nested index would have entries of its own.
  verdicts <- check_verdicts(fits)
  expect_identical(verdicts$verdict[verdicts$code == code], "partial")
})

test_that("offline, an index that names no sitemap leaves none unread", {
  of_no_web()
  index <- op_file(paste0(
    '<sitemapindex xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">',
    "<sitemap><loc> </loc></sitemap></sitemapindex>"
  ))
  expect_false(of_code %in% validate_sitemap(index, offline = TRUE)$code)
  problems <- sitemap_problems(read_sitemap(index, offline = TRUE))
  expect_no_match(problems$message, "Offline")
})
