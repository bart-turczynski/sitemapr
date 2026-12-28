# What the exported functions do with their arguments: the dots, one source or
# several, settings without an effect (#147, #148, #149).

skip_on_cran()

skip_if_not_installed("httr2")

expect_bad <- function(expr, text) {
  expect_error(expr, text, class = "sitemapr_bad_input", fixed = TRUE)
}

# ---- the dots ----------------------------------------------------------------

test_that("a misspelled argument and a value without a name are errors", {
  file <- op_file(op_urlset("a"))
  audit <- audit_sitemap(file)
  expect_bad(
    read_sitemap(file, limit = fetch_limits()),
    "`read_sitemap()` has no argument `limit`."
  )
  expect_bad(
    read_sitemaps(file, "my-bot"),
    "`read_sitemaps()` takes `x` by place."
  )
  expect_bad(validate_sitemap(file, "strict"), "takes `x` by place")
  expect_bad(validate_sitemaps(file, mod = "strict"), "no argument `mod`")
  expect_bad(
    validate_sitemap_ruleset(file, "google", ruleset_context(), "strict"),
    "takes `x`, `sitemap_ruleset`, `ruleset_context` by place"
  )
  expect_bad(
    validate_sitemaps_robots(file, robots_context(), "strict"),
    "takes `x`, `robots_context` by place"
  )
  expect_bad(audit_sitemap(file, "root"), "takes `x` by place")
  expect_bad(discover_sitemaps("a.test", "root", TRUE), "takes `x`, `from`")
  expect_bad(
    discover_sitemaps_from_bytes("a", "https://a.test/", 1),
    "takes `bytes`, `source_url` by place"
  )
  expect_bad(probe_url(file, "my-bot"), "takes `url` by place")
  expect_bad(compare_sitemap_audits(audit, audit, TRUE), "takes `old`, `new`")

  # The second place of a report is its file.
  output <- withr::local_tempfile(fileext = ".html")
  report_sitemap(file, output)
  expect_true(file.exists(output))
  expect_bad(
    report_sitemap(file, output, "non-strict"),
    "takes `x`, `output` by place"
  )
})

test_that("an error about the dots doesn't show or evaluate a value", {
  file <- op_file(op_urlset("a"))
  login <- "https://user:secret@a.test/"
  cnd <- expect_bad(read_sitemap(file, login), "by place")
  expect_no_match(shown_text(condition_fields(cnd)), "secret")
  expect_bad(read_sitemap(file, proxy = stop("never")), "no argument `proxy`")
  # A vector with names can bring an address as a name.
  args <- stats::setNames(list(file, 1), c("", login))
  cnd <- expect_bad(
    do.call(read_sitemap, args),
    "has no argument of that name."
  )
  expect_no_match(shown_text(condition_fields(cnd)), "secret")
  # Also without a value.
  call <- as.call(list(quote(read_sitemap), file, typo = quote(expr = )))
  expect_bad(eval(call), "no argument `typo`")
})

test_that("a comma after the last argument is no fault", {
  file <- op_file(op_urlset("a"))
  call <- as.call(list(quote(read_sitemap), file, quote(expr = )))
  expect_identical(nrow(eval(call)), 1L)
})

# ---- one source or several (#147) --------------------------------------------

test_that("the plural functions never stop for a source that fails", {
  net <- scripted_net(list(`https://a.test` = net_answer("", status = 404L)))
  bad <- c("https://a.test/404.xml", "https://a.test/404b.xml")
  for (n in 1:2) {
    read <- op_quiet(read_sitemaps(bad[seq_len(n)]))
    expect_identical(nrow(read), 0L)
    expect_identical(nrow(sitemap_problems(read)), n)
  }
  calls <- list(
    validate_sitemaps,
    function(x) validate_sitemaps_ruleset(x, "google"),
    function(x) validate_sitemaps_robots(x, robots_context())
  )
  for (validate in calls) {
    one <- op_quiet(validate(bad[[1L]]))
    two <- op_quiet(validate(bad))
    expect_identical(nrow(one), 1L)
    row <- two[two$subject_ref == one$subject_ref, ]
    expect_identical(lapply(row, identity), lapply(one, identity))
  }
})

test_that("the singular functions stop for one, and take no more", {
  net <- scripted_net(list(`https://a.test` = net_answer("", status = 404L)))
  bad <- c("https://a.test/404.xml", "https://a.test/404b.xml")
  calls <- list(
    read_sitemaps = read_sitemap,
    validate_sitemaps = validate_sitemap,
    validate_sitemaps_ruleset = function(x) {
      validate_sitemap_ruleset(x, "google")
    },
    validate_sitemaps_robots = function(x) {
      validate_sitemap_robots(x, robots_context())
    }
  )
  for (plural in names(calls)) {
    one <- calls[[plural]]
    expect_error(op_quiet(one(bad[[1L]])), class = "sitemapr_source_error")
    asked <- length(net$asked())
    expect_bad(one(bad), sprintf("`%s()`", plural))
    expect_error(one(character(0)), class = "sitemapr_bad_input")
    expect_length(net$asked(), asked)
  }
  for (many in list(read_sitemaps, validate_sitemaps, audit_sitemap)) {
    expect_error(many(character(0)), class = "sitemapr_bad_input")
  }
})

test_that("an option raises the number of sources", {
  dir <- withr::local_tempdir()
  files <- file.path(dir, sprintf("%d.xml", 1:26))
  for (i in seq_along(files)) {
    writeLines(op_urlset(i), files[[i]])
  }
  expect_bad(read_sitemaps(files), "sitemapr.max_sources")
  expect_bad(audit_sitemap(files), "sitemapr.max_sources")
  for (most in c(100, Inf)) {
    withr::local_options(sitemapr.max_sources = most)
    expect_identical(nrow(read_sitemaps(files)), 26L)
  }
  expect_identical(nrow(audit_sources(audit_sitemap(files))), 26L)
})

test_that("the names of a vector of sources change nothing", {
  files <- c(op_file(op_urlset("a")), op_file(op_urlset("b")))
  named <- stats::setNames(files, c("deparse.level", "stringsAsFactors"))
  expect_identical(read_sitemaps(named), read_sitemaps(files))
  rows <- audit_urls(audit_sitemap(named))
  expect_identical(rows, audit_urls(audit_sitemap(files)))
  expect_identical(nrow(rows), 2L)
})

test_that("an address that can't be one stops the call before it reads", {
  net <- scripted_net(list(`https://a.test` = net_sitemap("https://a.test/1")))
  x <- c("https://a.test/s.xml", "https://a.test:99999/s.xml")
  for (call in list(read_sitemaps, validate_sitemaps, audit_sitemap)) {
    expect_bad(call(x), "a.test:99999")
  }
  expect_length(net$asked(), 0L)
})

# ---- settings without an effect (#149) ---------------------------------------

test_that("a setting that would do nothing is refused", {
  file <- op_file(op_urlset("a"))
  expect_bad(
    validate_sitemap(file, robots_user_agent = "Googlebot"),
    "`robots_user_agent` has no effect without `check_robots = TRUE`."
  )
  settings <- list(
    page_sample = 10,
    page_mode = "full",
    page_limits = page_limits(),
    page_user_agent = "my-bot"
  )
  calls <- list(
    validate_sitemap = list(file),
    validate_sitemaps = list(file),
    validate_sitemap_ruleset = list(file, "google"),
    validate_sitemaps_ruleset = list(file, "google"),
    validate_sitemap_robots = list(file, robots_context()),
    validate_sitemaps_robots = list(file, robots_context())
  )
  for (name in names(calls)) {
    for (setting in names(settings)) {
      expect_bad(
        do.call(name, c(calls[[name]], settings[setting])),
        sprintf("`%s` has no effect without `inspect_pages = TRUE`.", setting)
      )
    }
  }
  expect_bad(
    validate_sitemap(
      file,
      inspect_pages = TRUE,
      page_mode = "full",
      page_sample = 10
    ),
    "`page_sample` has no effect without `page_mode = \"sample\"`."
  )
  # The default counts as not given.
  expect_no_error(
    validate_sitemap(file, page_sample = 50L, page_mode = "sample")
  )
})

test_that("a setting for another start or for no reading is refused", {
  file <- op_file(op_urlset("a"))
  start <- "has no effect without `from = \"root\"`."
  expect_bad(audit_sitemap(file, use_robots = FALSE), start)
  expect_bad(discover_sitemaps(file, "sitemap", use_known_paths = FALSE), start)

  audit <- audit_sitemap(file)
  # The names of a value don't show.
  login <- "https://user:secret@a.test/"
  cnd <- expect_bad(
    audit_sitemap(file, use_robots = stats::setNames(FALSE, login)),
    paste("`use_robots`", start)
  )
  expect_no_match(shown_text(condition_fields(cnd)), "secret")
  cnd <- expect_bad(
    report_sitemap(file, audit = audit, offline = stats::setNames(TRUE, login)),
    "`offline` has no effect"
  )
  expect_no_match(shown_text(condition_fields(cnd)), "secret")

  for (setting in list(
    list(mode = "non-strict"),
    list(user_agent = "my-bot"),
    list(limits = fetch_limits(timeout = 1)),
    list(index_limits = index_limits()),
    list(policy = request_policy(max_active = 2)),
    list(offline = TRUE)
  )) {
    expect_bad(
      do.call(report_sitemap, c(list(file, audit = audit), setting)),
      sprintf("`%s` has no effect without reading `x`", names(setting))
    )
  }
  expect_no_error(report_sitemap(file, audit = audit, limits = fetch_limits()))
})

test_that("a retry takes only waits and statuses that make sense", {
  for (bad in list(-1, Inf, NA, TRUE, "1", Sys.Date(), data.frame(a = 1))) {
    expect_error(request_retry(backoff_min = bad), "`backoff_min`")
    expect_error(request_retry(backoff_max = bad), "`backoff_max`")
  }
  expect_bad(
    request_retry(backoff_min = 5, backoff_max = 1),
    "`backoff_min` must not be above `backoff_max`."
  )
  for (bad in list(NA, -1, 0, 1.5, 600, c(500, NA), numeric(0), "503")) {
    expect_error(
      request_retry(statuses = bad),
      "`statuses`",
      class = "sitemapr_bad_input"
    )
  }
  retry <- request_retry(statuses = c(100, 599))
  expect_identical(retry$statuses, c(100L, 599L))
})

# ---- the callback of an audit (#149) -----------------------------------------

test_that("on_urls gets the rows that audit_urls() gives", {
  xml <- paste0(
    "<urlset xmlns=\"http://www.sitemaps.org/schemas/sitemap/0.9\">",
    "<url><loc>https://a.test/1</loc><lastmod>2024-01-02</lastmod>",
    "<priority>0.5</priority></url></urlset>"
  )
  empty <- "<urlset xmlns=\"http://www.sitemaps.org/schemas/sitemap/0.9\"/>"
  got <- new.env(parent = emptyenv())
  keep <- function(rows, source) got$rows <- c(got$rows, list(rows))
  file <- op_file(xml)
  audit_sitemap(file, on_urls = keep)
  expect_identical(got$rows, list(audit_urls(audit_sitemap(file))))
  expect_s3_class(got$rows[[1L]]$lastmod, "POSIXct")
  expect_identical(got$rows[[1L]]$priority, 0.5)

  # Once for each sitemap that was read, also with no rows, submitted or listed,
  # but not for the index or for one that failed.
  net <- scripted_net(list(
    `https://a.test/i.xml` = net_answer(
      index_xml(paste0("https://a.test/", c("1.xml", "2.xml", "gone.xml"))),
      "application/xml"
    ),
    `https://a.test/1.xml` = net_answer(xml, "application/xml"),
    `https://a.test/2.xml` = net_answer(empty, "application/xml")
  ))
  got$rows <- NULL
  op_quiet(audit_sitemap("https://a.test/i.xml", on_urls = keep))
  expect_identical(vapply(got$rows, nrow, 1L), c(1L, 0L))
  expect_identical(lapply(got$rows[[2L]], class), lapply(got$rows[[1L]], class))
  got$rows <- NULL
  op_quiet(audit_sitemap(op_file(empty), on_urls = keep))
  expect_identical(vapply(got$rows, nrow, 1L), 0L)

  # The files of an archive come together.
  tar <- op_tar(list(a.xml = op_urlset("a"), b.xml = op_urlset("b")))
  got$rows <- NULL
  audit_sitemap(op_file(op_gzip(tar), ".tar.gz"), on_urls = keep)
  expect_identical(vapply(got$rows, nrow, 1L), 2L)
})

# ---- the limits of a page inspection (#148) ----------------------------------

test_that("a page inspection reads as many pages as were asked for", {
  pages <- op_urlset(sprintf("p%d", 1:120))
  answers <- list("s.xml" = pages)
  html <- "<html><head><title>a</title></head></html>"
  answers[sprintf("p%d", 1:120)] <- html
  op_serve(answers)
  inspect <- function(...) {
    validate_sitemap(op_url("s.xml"), inspect_pages = TRUE, ...)
  }
  read <- function(f) attr(f, "page_coverage")[c("attempted", "selected")]
  caps <- c("INSPECTION_SAMPLE_CAP_HIT", "INSPECTION_FULL_CAP_HIT")

  all <- inspect(
    page_mode = "full",
    page_limits = page_limits(max_pages = 120, max_requests = 600)
  )
  expect_identical(read(all), list(attempted = 120L, selected = 120L))
  sample <- inspect(page_sample = 100)
  expect_identical(read(sample), list(attempted = 100L, selected = 100L))
  expect_identical(nrow(found(rbind(all, sample), caps)), 0L)

  # A limit that ends it is one finding about the call.
  full <- found(inspect(page_mode = "full"), caps)
  expect_identical(full$code, "INSPECTION_FULL_CAP_HIT")
  expect_identical(full$severity, "info")
  expect_identical(full$subject_type, "report")
  expect_identical(
    full$message,
    "Inspected 50 of 120 pages: `max_pages` was reached."
  )
  both <- found(
    inspect(page_sample = 100, page_limits = page_limits(max_pages = 20)),
    caps
  )
  expect_identical(both$code, "INSPECTION_SAMPLE_CAP_HIT")
  expect_identical(
    both$message,
    "Inspected 20 of 100 pages: `max_pages` was reached."
  )
})

test_that("page_user_agent wins for the pages, and only for them", {
  net <- scripted_net(list(
    `https://a.test/s.xml` = net_sitemap("https://a.test/p"),
    `https://a.test/p` = net_page()
  ))
  agents <- function(...) {
    before <- length(net$asked())
    validate_sitemap("https://a.test/s.xml", inspect_pages = TRUE, ...)
    log <- utils::tail(net$log(), length(net$asked()) - before)
    log$user_agent
  }
  own <- request_policy(headers = list(`User-Agent` = "policy-bot"))
  expect_identical(
    agents(user_agent = "a-bot", page_user_agent = "p-bot"),
    c("a-bot", "p-bot")
  )
  expect_identical(agents(user_agent = "a-bot"), c("a-bot", "a-bot"))
  # A header of the policy is no `useragent` option of the request.
  seen <- agents(policy = own, page_user_agent = "p-bot")
  expect_identical(seen[[2L]], "p-bot")
  expect_false(identical(seen[[1L]], "p-bot"))
})
