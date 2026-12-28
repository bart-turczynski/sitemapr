# audit_sitemap(checks =) (#83, ADR-009 §5): one audit runs the rules of several
# engines and the robots.txt check. Each engine's view is what
# validate_sitemap_ruleset() returns, and the audit's own table has one row per
# problem.

skip_on_cran()

skip_if_not_installed("httr2")

ac_engines <- c("google", "bing", "yandex")

ac_audit <- function(x, ..., pages = rs_pages()) {
  op_serve(pages)
  op_quiet(audit_sitemap(x, ...))
}

ac_valid <- function(x, ruleset, ..., pages = rs_pages()) {
  op_serve(pages)
  op_quiet(validate_sitemaps_ruleset(x, ruleset, ...))
}

# The rows of a joined table under one ruleset, for a comparison with its view.
ac_rows <- function(findings, ruleset = NULL) {
  if (!is.null(ruleset)) {
    findings <- findings[marks_ruleset(findings$rulesets, ruleset), ]
  }
  excerpt <- vapply(findings$evidence, function(e) paste(e$excerpt), "")
  sort(
    paste(findings$code, findings$severity, findings$subject_ref, excerpt),
    method = "radix"
  )
}

# ---- views -------------------------------------------------------------------

test_that("the view of an engine is what its validation returns", {
  withr::local_options(sitemapr.max_findings_per_code = Inf)
  for (url in rs_sources()) {
    audit <- ac_audit(url, checks = ac_engines)
    findings <- audit_findings(audit)
    for (name in sitemap_rulesets()) {
      want <- ac_valid(url, name)
      # With all attributes, the run manifest among them.
      expect_identical(audit_findings(audit, name), want)
      expect_identical(ac_rows(findings, name), ac_rows(want))
      expect_identical(
        as.data.frame(check_verdicts(findings, name)),
        as.data.frame(check_verdicts(want))
      )
    }
  }
})

test_that("the views of every fixture are those of the validations", {
  dirs <- test_path("fixtures", c("", "corpus"))
  files <- list.files(dirs, full.names = TRUE)
  files <- files[!dir.exists(files)]
  # A file that cannot be read is an error in a validation, and has no children
  # to fetch where it is an index.
  op_serve(list())
  compared <- 0L
  for (file in files) {
    want <- lapply(sitemap_rulesets(), function(name) {
      op_quiet(tryCatch(
        validate_sitemap_ruleset(file, name),
        error = function(cnd) NULL
      ))
    })
    audit <- op_quiet(audit_sitemap(file, checks = ac_engines))
    if (is.null(want[[1L]])) {
      expect_gt(nrow(audit_findings(audit)), 0L)
      next
    }
    got <- lapply(sitemap_rulesets(), audit_findings, x = audit)
    expect_identical(got, want, label = basename(file))
    compared <- compared + 1L
  }
  expect_gt(compared, 40L)
})

test_that("an archive and a gzip file have the views of their validations", {
  bad <- rs_urls(
    op_url("up"),
    op_url("deep/", strrep("a", 1600L)),
    extra = "<priority>2</priority>"
  )
  files <- c(
    op_file(op_gzip(bad), ".xml.gz"),
    op_file(op_gzip(op_tar(list(a.xml = bad, b.xml = rs_feed))), ".tar.gz")
  )
  for (file in files) {
    audit <- audit_sitemap(file, checks = ac_engines)
    long <- audit_findings(audit)$code == "PROTOCOL_URL_DECODED_TOO_LONG"
    expect_identical(audit_findings(audit)$rulesets[long], "yandex")
    for (name in sitemap_rulesets()) {
      want <- validate_sitemap_ruleset(file, name)
      expect_identical(audit_findings(audit, name), want)
    }
  }
})

test_that("a context and a mode reach the engine rules", {
  url <- op_url("deep/bad.xml")
  context <- ruleset_context(submission_channel = "search_console_api")
  audit <- ac_audit(url, checks = "google", ruleset_context = context)
  view <- audit_findings(audit, "google")
  expect_identical(view, ac_valid(url, "google", ruleset_context = context))
  expect_false(identical(view, ac_valid(url, "google")))
  expect_identical(view$context[[1L]]$submission_channel, "search_console_api")

  audit <- ac_audit(url, checks = ac_engines, mode = "non-strict")
  for (name in sitemap_rulesets()) {
    expect_identical(
      audit_findings(audit, name),
      ac_valid(url, name, mode = "non-strict")
    )
  }
})

test_that("several sources have the views of a batch validation", {
  urls <- c(rs_sources(), op_url("gone.xml"))
  audit <- ac_audit(urls, checks = ac_engines)
  for (name in sitemap_rulesets()) {
    want <- ac_valid(urls, name)
    # The one submitted, and one that the index lists.
    expect_identical(
      sort(want$subject_ref[want$code == "FETCH_FAILED"]),
      op_url(c("deep/gone.xml", "gone.xml"))
    )
    expect_identical(audit_findings(audit, name), want)
  }
  # One source that fails ends a validation, and is a finding of an audit.
  audit <- ac_audit(op_url("gone.xml"), checks = ac_engines)
  expect_identical(audit_findings(audit)$code, "FETCH_FAILED")
  expect_identical(
    audit_findings(audit)$rulesets,
    "sitemaps.org, google, bing, yandex"
  )
})

test_that("a robots check uses a robots.txt that was supplied", {
  skip_if_no_robots_check()
  pages <- list(
    "s.xml" = rs_urls(op_url(c("draft/a", "live/b", "c"))),
    "robots.txt" = "User-agent: *\nDisallow: /live/"
  )
  audit <- function(...) {
    seen <- op_serve(pages)
    audit <- op_quiet(audit_sitemap(
      op_site,
      from = "root",
      use_known_paths = FALSE,
      checks = "robots",
      ...
    ))
    findings <- audit_findings(audit)
    evidence <- findings$evidence[findings$code == "ROBOTS_DISALLOWED"]
    list(
      rules = vapply(evidence, `[[`, "", "excerpt"),
      asked = sub(op_site, "", seen$urls, fixed = TRUE)
    )
  }
  draft <- paste0(
    "User-agent: *\nDisallow: /draft/\nSitemap: ",
    op_url("s.xml")
  )
  supplied <- audit(robots_txt = draft)
  expect_identical(supplied$rules, "disallow: /draft/")
  expect_identical(supplied$asked, "s.xml")
  # Without it, discovery and the check each ask the site.
  pages$robots.txt <- paste0(pages$robots.txt, "\nSitemap: ", op_url("s.xml"))
  live <- audit()
  expect_identical(live$rules, "disallow: /live/")
  expect_identical(live$asked, c("robots.txt", "s.xml", "robots.txt"))
})

test_that("a robots check is that of a validation", {
  skip_if_no_robots_check()
  url <- op_url("deep/index.xml")
  bing <- robots_context_preset("bing")
  calls <- list(
    list(),
    list(robots_user_agent = "Googlebot"),
    list(robots_user_agent = "*"),
    list(robots_context = bing)
  )
  for (args in calls) {
    ask <- function(call, ...) do.call(call, c(list(url), list(...), args))
    robots <- ask(ac_audit, checks = "robots")
    all <- ask(ac_audit, checks = "all")
    expect_in("ROBOTS_DISALLOWED", audit_findings(robots)$code)
    expect_named(audit_findings(robots), names(empty_findings_contract()))
    for (name in sitemap_rulesets()) {
      want <- ask(ac_valid, name, check_robots = TRUE)
      expect_identical(audit_findings(all, name), want)
      if (name == "sitemaps.org") {
        expect_identical(audit_findings(robots, name), want)
      }
    }
  }
})

test_that("a feed that is also submitted keeps its own context", {
  # Yandex takes no feeds. The submitted one has the context of the call, the
  # listed one that of a child.
  urls <- op_url(c("deep/index.xml", "deep/feed.xml"))
  context <- ruleset_context(submission_channel = "search_console_api")
  audit <- ac_audit(urls, checks = "yandex", ruleset_context = context)
  want <- ac_valid(urls, "yandex", ruleset_context = context)
  at <- want$code == "ENGINE_UNSUPPORTED_SITEMAP_FORMAT"
  expect_identical(want$context[at], list(unclass(context)))
  expect_identical(audit_findings(audit, "yandex"), want)
})

# ---- one table ---------------------------------------------------------------

test_that("each problem has one row, and another where an engine differs", {
  file <- op_file(rs_urls(
    op_url("a"),
    extra = "<priority>2</priority>"
  ))
  found <- audit_findings(audit_sitemap(file, checks = ac_engines))
  range <- found[found$code == "PROTOCOL_PRIORITY_OUT_OF_RANGE", ]
  expect_identical(range$severity, c("warning", "info"))
  expect_identical(range$rulesets, c("yandex", "sitemaps.org, google, bing"))

  file <- op_file(rs_urls(op_url(strrep("a", 1100L))))
  found <- audit_findings(audit_sitemap(file, checks = ac_engines))
  long <- found[found$code == "PROTOCOL_URL_DECODED_TOO_LONG", ]
  expect_identical(long$severity, "error")
  expect_identical(long$rulesets, "yandex")

  expect_named(found, c(names(empty_findings_contract()), "rulesets"))
  # The rulesets stand in one order, whatever order they were asked for in.
  again <- audit_sitemap(file, checks = c("yandex", "google", "bing", "google"))
  expect_identical(audit_findings(again), found)
})

test_that("a message is true for every engine its row names", {
  found <- audit_findings(ac_audit(op_url("deep/index.xml"), checks = "all"))
  scope <- found[found$code == "INDEX_CHILD_OUT_OF_SCOPE", ]
  expect_identical(scope$rulesets, c("google", "google, bing, yandex"))
  expect_match(scope$message[[1L]], "up.xml", fixed = TRUE)
  expect_match(scope$message[[1L]], "same-or-lower directory", fixed = TRUE)
  # Another site is out of bounds for all, in any directory.
  expect_match(scope$message[[2L]], "far.xml", fixed = TRUE)
  expect_match(scope$message[[2L]], "(same site).", fixed = TRUE)
  # Google accepts the other site with a submission that covers it, and still
  # reports the folder: two problems, and two rows.
  for (context in list(
    ruleset_context_gsc(rs_other),
    ruleset_context_robots()
  )) {
    found <- audit_findings(ac_audit(
      op_url("deep/index.xml"),
      checks = ac_engines,
      ruleset_context = context
    ))
    far <- found$code == "INDEX_CHILD_OUT_OF_SCOPE" &
      grepl("far.xml", found$message, fixed = TRUE)
    expect_identical(found$rulesets[far], c("google", "bing, yandex"))
    allowed <- sub("^.*[(](.*)[)][.]$", "\\1", found$message[far])
    expect_identical(allowed, c("same-or-lower directory", "same site"))
  }
})

test_that("an audit without engines keeps its ten columns", {
  skip_if_no_robots_check()
  for (checks in list(NULL, character(0), "robots")) {
    audit <- ac_audit(op_url("deep/index.xml"), checks = checks)
    expect_named(audit_findings(audit), names(empty_findings_contract()))
    expect_identical(
      audit_findings(audit, "sitemaps.org"),
      audit_findings(audit)
    )
    expect_null(attr(audit, "ruleset_findings"))
  }
})

test_that("a problem counts once per row under the cap", {
  withr::local_options(sitemapr.max_findings_per_code = 3)
  file <- op_file(rs_urls(op_url(1:5), extra = "<priority>2</priority>"))
  audit <- audit_sitemap(file, checks = ac_engines)
  found <- audit_findings(audit)
  code <- "PROTOCOL_PRIORITY_OUT_OF_RANGE"
  range <- found[found$code == code, ]
  # Five problems, which Yandex rates differently: ten rows, not twenty.
  expect_identical(findings_precap_totals(found)[[code]], 10L)
  for (name in sitemap_rulesets()) {
    expect_identical(findings_precap_totals(found, name)[[code]], 5L)
    expect_identical(
      audit_findings(audit, name),
      validate_sitemap_ruleset(
        file,
        name
      )
    )
  }
  # Each set of rulesets keeps a row, or its verdict would read as passed.
  expect_identical(nrow(range), 3L)
  expect_setequal(range$rulesets, c("yandex", "sitemaps.org, google, bing"))
  rollup <- found[found$code == "REPORT_TRUNCATED", ]
  expect_identical(rollup$rulesets, "sitemaps.org, google, bing, yandex")
  expect_match(rollup$message, "7 row(s) omitted", fixed = TRUE)
})

test_that("a cap on one engine's findings names that engine alone", {
  withr::local_options(sitemapr.max_findings_per_code = 2)
  file <- op_file(rs_urls(op_url(letters[1:4], strrep("a", 1100L))))
  found <- audit_findings(audit_sitemap(file, checks = ac_engines))
  rollup <- found[found$code == "REPORT_TRUNCATED", ]
  expect_identical(rollup$rulesets, "yandex")
  totals <- findings_precap_totals(found, "google")
  expect_identical(totals[["PROTOCOL_URL_DECODED_TOO_LONG"]], 0L)
})

# ---- every kind of audit -----------------------------------------------------

test_that("collected, streamed and root audits agree", {
  skip_if_no_robots_check()
  pages <- rs_pages()
  pages[["robots.txt"]] <- paste0(
    "User-agent: *\nDisallow: /deep/private/\n",
    paste("Sitemap:", rs_sources(), collapse = "\n")
  )
  tables <- function(audit) {
    names <- stats::setNames(nm = sitemap_rulesets())
    c(
      list(all = audit_findings(audit)),
      lapply(names, audit_findings, x = audit)
    )
  }
  run <- function(...) tables(ac_audit(..., checks = "all", pages = pages))
  for (x in list(op_url("deep/index.xml"), rs_sources())) {
    collected <- run(x)
    expect_identical(run(x, collect = FALSE), collected)
    seen <- new.env()
    note <- function(rows, source) seen$urls <- c(seen$urls, source$final_url)
    expect_identical(run(x, on_urls = note), collected)
    # Once per leaf, whatever the number of rulesets. Two children lead to one.
    expect_identical(sum(seen$urls == op_url("deep/both.xml")), 1L)
    expect_identical(sum(seen$urls == op_url("up.xml")), 1L)
  }
  root <- run(op_site, from = "root", use_known_paths = FALSE)
  streamed <- run(
    op_site,
    from = "root",
    use_known_paths = FALSE,
    collect = FALSE
  )
  expect_identical(streamed, root)
  for (name in names(root)) {
    expect_identical(ac_rows(root[[name]]), ac_rows(collected[[name]]))
  }
})

test_that("a root audit that finds no sitemap has every view", {
  audit <- ac_audit(
    op_site,
    from = "root",
    checks = ac_engines,
    pages = list("robots.txt" = "")
  )
  expect_identical(nrow(audit_findings(audit)), 0L)
  expect_in("rulesets", names(audit_findings(audit)))
  for (name in sitemap_rulesets()) {
    view <- audit_findings(audit, name)
    expect_identical(nrow(view), 0L)
    expect_identical("ruleset" %in% names(view), name != "sitemaps.org")
    verdicts <- check_verdicts(view)
    expect_false("passed" %in% verdicts$verdict[verdicts$layer == "protocol"])
  }
})

test_that("a held-back header is one row for all rulesets", {
  policy <- request_policy(headers = list("X-Env" = "staging"))
  audit <- ac_audit(op_url("deep/index.xml"), checks = "bing", policy = policy)
  found <- audit_findings(audit)
  held <- found[found$code == "FETCH_HEADER_HELD_BACK", ]
  expect_identical(held$rulesets, "sitemaps.org, bing")
  expect_identical(
    audit_findings(audit, "bing"),
    ac_valid(op_url("deep/index.xml"), "bing", policy = policy)
  )
})

# ---- requests ----------------------------------------------------------------

test_that("engine rules cost no request, and robots.txt one per site", {
  skip_if_no_robots_check()
  requests <- function(checks, ...) {
    seen <- op_serve(rs_pages())
    op_quiet(audit_sitemap(rs_sources(), checks = checks, ...))
    seen$urls
  }
  plain <- requests(NULL)
  expect_identical(requests(ac_engines), plain)
  robots <- paste0(c(op_site, rs_other), "robots.txt")
  expect_length(intersect(robots, plain), 0L)
  expect_identical(sort(setdiff(requests("robots"), plain)), sort(robots))
  for (checks in list("robots", "all")) {
    got <- requests(checks)
    expect_identical(got[!got %in% robots], plain)
    expect_identical(sum(got %in% robots), 2L)
  }
})

test_that("engine rules work offline", {
  file <- op_file(rs_urls(op_url("a"), extra = "<priority>2</priority>"))
  seen <- op_serve(list())
  audit <- audit_sitemap(file, checks = "yandex", offline = TRUE)
  want <- validate_sitemap_ruleset(file, "yandex", offline = TRUE)
  expect_identical(audit_findings(audit, "yandex"), want)
  expect_length(seen$urls, 0L)
  for (checks in c("robots", "all")) {
    expect_error(
      audit_sitemap(file, checks = checks, offline = TRUE),
      sprintf("`checks = \"%s\"`", checks),
      fixed = TRUE,
      class = "sitemapr_offline"
    )
  }
})

test_that("without robotstxtr the other checks run", {
  file <- op_file(rs_urls(op_url("a"), extra = "<priority>2</priority>"))
  local_mocked_bindings(robotstxtr_available = function() FALSE)
  for (checks in list("robots", "all")) {
    expect_warning(
      audit <- audit_sitemap(file, checks = checks),
      class = "sitemapr_robots_unavailable"
    )
    verdicts <- check_verdicts(audit_findings(audit))
    robots <- verdicts[verdicts$layer == "robots", ]
    expect_identical(unique(robots$verdict), "not-run")
    expect_match(
      unlist(robots$request),
      "Needs robotstxtr (>= 0.4.0)",
      fixed = TRUE
    )
    out <- paste(capture.output(print(audit)), collapse = "\n")
    expect_match(out, "robots check not run. Needs robotstxtr", fixed = TRUE)
  }
  out <- paste(capture.output(print(audit_sitemap(file))), collapse = "\n")
  expect_no_match(out, "robots check not run", fixed = TRUE)
  expect_in("yandex", audit_findings(audit)$rulesets)
})

# ---- arguments ---------------------------------------------------------------

test_that("a value of `checks` that means nothing is refused before a fetch", {
  seen <- op_serve(rs_pages())
  refused <- function(message, ...) {
    expect_error(
      audit_sitemap(op_url("deep/bad.xml"), ...),
      message,
      fixed = TRUE,
      class = "sitemapr_bad_input"
    )
  }
  values <- 'any of "google", "bing", "yandex", "robots", "all".'
  for (bad in list("Google", "everything", "", c("google", "seo"))) {
    refused(values, checks = bad)
  }
  for (bad in list(NA_character_, c("google", NA), TRUE, list("google"), 1)) {
    refused("`checks` must name checks as text.", checks = bad)
  }
  refused("validate_sitemap(inspect_pages = TRUE)", checks = "pages")
  refused("The sitemaps.org rules always run", checks = "sitemaps.org")
  # A setting for a check that does not run.
  refused("`ruleset_context` needs", ruleset_context = ruleset_context())
  refused("`robots_user_agent` needs \"robots\"", robots_user_agent = "Bot")
  refused("`robots_user_agent` needs \"robots\"", robots_user_agent = "*")
  refused(
    "`robots_context` needs \"robots\"",
    checks = "google",
    robots_context = robots_context_preset("google")
  )
  expect_length(seen$urls, 0L)
})

test_that("a context of the wrong kind is refused", {
  file <- op_file(rs_urls(op_url("a")))
  expect_error(
    audit_sitemap(file, checks = "google", ruleset_context = list()),
    "`ruleset_context` must be a `ruleset_context()` object.",
    fixed = TRUE,
    class = "sitemapr_invalid_ruleset_context"
  )
  expect_error(
    audit_sitemap(file, checks = "robots", robots_context = list()),
    class = "sitemapr_invalid_robots_context"
  )
  expect_error(
    audit_sitemap(
      file,
      checks = "robots",
      robots_context = robots_context_preset("google"),
      robots_user_agent = "Bot"
    ),
    class = "sitemapr_invalid_robots_context"
  )
})

# ---- reading the views -------------------------------------------------------

test_that("rules that did not run have no findings to give", {
  file <- op_file(rs_urls(op_url("a"), extra = "<priority>2</priority>"))
  audit <- audit_sitemap(file, checks = "yandex")
  expect_error(
    audit_findings(audit, "google"),
    "audit_sitemap(checks = c(\"google\", \"yandex\"))",
    fixed = TRUE,
    class = "sitemapr_bad_input"
  )
  for (bad in list("robots", NA_character_, c("yandex", "bing"), 1)) {
    expect_error(
      audit_findings(audit, bad),
      "`ruleset` must be NULL or one of",
      class = "sitemapr_bad_input"
    )
  }
})

test_that("an audit put together by hand gives the rows it has", {
  file <- op_file(rs_urls(op_url("a"), extra = "<priority>2</priority>"))
  findings <- validate_sitemap_ruleset(file, "yandex")
  audit <- sitemap_audit(findings = findings)
  expect_identical(audit_findings(audit, "yandex"), findings)
  expect_error(audit_findings(audit, "sitemaps.org"), "did not check")
  attr(audit$findings, "run_manifest") <- NULL
  expect_identical(nrow(audit_findings(audit, "yandex")), nrow(findings))
  expect_identical(
    audit_findings(sitemap_audit(), "sitemaps.org")$code,
    character()
  )

  # Of a table that was filtered, only what is left.
  audit <- audit_sitemap(file, checks = "yandex")
  audit$findings <- audit$findings[audit$findings$layer == "protocol", ]
  view <- audit_findings(audit, "yandex")
  expect_identical(view$severity, "warning")
  expect_identical(view$code, "PROTOCOL_PRIORITY_OUT_OF_RANGE")
})

test_that("a printed audit names its rules and how to add the others", {
  file <- op_file(rs_urls(op_url("a")))
  shown <- function(...) capture.output(print(audit_sitemap(file, ...)))
  rules <- function(out) out[cumsum(startsWith(out, "  rules: ")) > 0L]
  call <- paste(
    "    for every engine:",
    'audit_sitemap(checks = c("google", "bing", "yandex"))'
  )
  expect_identical(rules(shown()), c("  rules: sitemaps.org", call))
  expect_identical(
    rules(shown(checks = "bing")),
    c("  rules: sitemaps.org, bing", call)
  )
  expect_identical(
    rules(shown(checks = ac_engines)),
    "  rules: sitemaps.org, google, bing, yandex"
  )
  expect_in("    robots: audit_sitemap(checks = \"robots\")", shown())
  # An audit without a run knows nothing about checks.
  expect_length(rules(capture.output(print(sitemap_audit()))), 0L)
})
