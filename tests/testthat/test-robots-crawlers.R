# The crawler a robots check asks for (#137, ADR-009 section 1): each engine's
# own in the findings of that engine, unless the caller names one.

skip_on_cran()

skip_if_no_robots_check()
skip_if_not_installed("httr2")

# A robotstxtr that does not tell the group (0.3.1) gives messages without one.
rc_tells <- "group_token" %in%
  names(
    robotstxtr::robots_evaluate_text_v1(
      "",
      "https://a.test/",
      robots_product_token = "a",
      robots_policy_ruleset = "google",
      matcher_backend = "google"
    )$results
  )

rc_rules <- paste(
  "User-agent: *",
  "Disallow: /all",
  "",
  "User-agent: Googlebot",
  "Disallow: /google",
  "",
  "User-agent: Yandex",
  "Disallow: /yandex",
  "Disallow: /s.xml",
  sep = "\n"
)
rc_paths <- c("all", "google", "yandex", "open")

rc_pages <- function(rules = rc_rules) {
  list("robots.txt" = rules, "s.xml" = do.call(op_urlset, as.list(rc_paths)))
}

rc_audit <- function(..., checks = "all", rules = rc_rules) {
  seen <- op_serve(rc_pages(rules))
  audit <- op_quiet(audit_sitemap(op_url("s.xml"), checks = checks, ...))
  list(
    audit = audit,
    findings = audit_findings(audit),
    asked = sum(seen$urls == op_url("robots.txt"))
  )
}

# The paths that `findings` call disallowed, each with the group in its message.
rc_blocked <- function(findings) {
  rows <- found(findings, "ROBOTS_DISALLOWED")
  path <- sub(".*%2F", "", rows$subject_ref)
  group <- sub(".* in the '(.*)' group\\).*", "\\1", rows$message)
  sort(paste(path, group))
}

test_that("each engine's findings are about its own crawler", {
  skip_if_not(rc_tells)
  got <- rc_audit()
  expect_identical(got$asked, 1L)
  view <- function(name) rc_blocked(audit_findings(got$audit, name))
  expect_identical(view("sitemaps.org"), "all *")
  expect_identical(view("google"), "google Googlebot")
  # The file has no group for Bingbot.
  expect_identical(view("bing"), "all *")
  expect_identical(view("yandex"), "yandex Yandex")

  # In the table of the audit, a rule that several of them read is one row.
  rows <- found(got$findings, "ROBOTS_DISALLOWED")
  at <- match(c("all", "google", "yandex"), sub(".*%2F", "", rows$subject_ref))
  expect_identical(nrow(rows), 3L)
  expect_identical(
    rows$rulesets[at],
    c("sitemaps.org, bing", "google", "yandex")
  )
  own <- found(got$findings, "ROBOTS_SITEMAP_DISALLOWED")
  expect_identical(own$rulesets, "yandex")
  expect_match(own$message, "'/s.xml' in the 'Yandex' group)", fixed = TRUE)
})

test_that("a URL blocked for several crawlers is counted once", {
  skip_if_not(rc_tells)
  agents <- c("*", "Googlebot", "Bingbot", "Yandex")
  rules <- paste0("User-agent: ", agents, "\nDisallow: /all\n", collapse = "\n")
  findings <- rc_audit(rules = rules)$findings
  blocked <- findings$code == "ROBOTS_DISALLOWED"
  # Each row names the rule of its own group.
  expect_identical(sum(blocked), 4L)
  expect_identical(sum(findings_counted(findings)[blocked]), 1L)
})

test_that("one engine alone is checked for its crawler too", {
  skip_if_not(rc_tells)
  got <- rc_audit(checks = c("google", "robots"))
  expect_identical(
    rc_blocked(audit_findings(got$audit, "google")),
    "google Googlebot"
  )
  op_serve(rc_pages())
  alone <- validate_sitemap_ruleset(
    op_url("s.xml"),
    "google",
    check_robots = TRUE
  )
  expect_identical(rc_blocked(alone), "google Googlebot")
  baseline <- validate_sitemap(op_url("s.xml"), check_robots = TRUE)
  expect_identical(rc_blocked(baseline), "all *")
})

test_that("without a group of its own, a crawler reads the one for all", {
  skip_if_not(rc_tells)
  got <- rc_audit(rules = "User-agent: *\nDisallow: /all")
  rows <- found(got$findings, "ROBOTS_DISALLOWED")
  expect_identical(rows$rulesets, "sitemaps.org, google, bing, yandex")
  expect_identical(rc_blocked(rows), "all *")
})

test_that("a crawler that the caller names holds for every engine", {
  skip_if_not(rc_tells)
  choices <- list(
    list(robots_user_agent = "Googlebot"),
    list(robots_context = robots_context("Googlebot"))
  )
  every <- "sitemaps.org, google, bing, yandex"
  for (choice in choices) {
    got <- do.call(rc_audit, choice)
    expect_identical(rc_blocked(got$findings), "google Googlebot")
    rows <- found(got$findings, "ROBOTS_DISALLOWED")
    expect_identical(rows$rulesets, every)
  }
  # "*" is such a choice.
  got <- rc_audit(robots_user_agent = "*")
  expect_identical(rc_blocked(got$findings), "all *")
  expect_identical(found(got$findings, "ROBOTS_DISALLOWED")$rulesets, every)
})

test_that("each engine's evidence says what its own policy could decide", {
  # Google reads the rules of any 2xx, and Yandex those of a 200 only.
  got <- rc_audit(rules = list(status = 203L, body = rc_rules))
  state <- function(name) {
    rows <- findings_evidence(audit_findings(got$audit, name))
    sort(unique(rows$state[rows$stage == "robots-rules"]))
  }
  expect_identical(state("yandex"), "missed")
  for (name in c("sitemaps.org", "google")) {
    expect_identical(state(name), "checked", label = name)
    expect_in("ROBOTS_DISALLOWED", audit_findings(got$audit, name)$code)
  }
  rows <- found(got$findings, "ROBOTS_INDETERMINATE")
  expect_match(rows$rulesets, "yandex")
  expect_no_match(rows$rulesets, "google")
})

test_that("the settings of a run name the crawler of each ruleset", {
  setting <- function(findings) {
    findings_manifest(findings)$settings[["check_robots"]]
  }
  got <- rc_audit()
  expect_match(
    setting(got$findings),
    "^sitemaps.org: product_token: \\*, .*google: product_token: Googlebot, "
  )
  expect_match(
    setting(audit_findings(got$audit, "bing")),
    "^product_token: Bingbot, "
  )
  got <- rc_audit(robots_user_agent = "Googlebot")
  expect_match(setting(got$findings), "^product_token: Googlebot, ")
})

test_that("a supplied robots.txt is read for each crawler", {
  skip_if_not(rc_tells)
  seen <- op_serve(rc_pages("User-agent: *"))
  audit <- op_quiet(audit_sitemap(
    op_site,
    from = "root",
    use_known_paths = FALSE,
    checks = c("google", "robots"),
    robots_txt = paste0("Sitemap: ", op_url("s.xml"), "\n", rc_rules)
  ))
  expect_identical(seen$urls, op_url("s.xml"))
  expect_identical(
    rc_blocked(audit_findings(audit, "google")),
    "google Googlebot"
  )
  expect_identical(rc_blocked(audit_findings(audit, "sitemaps.org")), "all *")
})

test_that("several contexts decide as each does alone", {
  answers <- list(
    rc_rules,
    as.raw(c(charToRaw(rc_rules), 0x0a, 0x00)),
    list(status = 403L),
    list(status = 404L),
    list(status = 503L),
    op_timeout
  )
  urls <- c(op_url(rc_paths), op_url("a\tb"), "https://other.example/x")
  for (i in seq_along(answers)) {
    op_serve(list("robots.txt" = answers[[i]]))
    together <- robots_evaluate_each(
      urls,
      robots_context_for(sitemap_rulesets())
    )
    expect_named(together, sitemap_rulesets())
    for (name in sitemap_rulesets()) {
      alone <- robots_evaluate_facts(urls, robots_context_for(name))
      got <- together[[name]]
      fields <- c("urls", "decision", "group", "view", "unasked")
      expect_identical(got[fields], alone[fields], label = paste(i, name))
      expect_identical(
        unclass(got$context)[robots_axes],
        unclass(alone$context)[robots_axes]
      )
    }
  }
})

test_that("a failure under one engine's rules leaves the others theirs", {
  skip_if_not(rc_tells)
  decide <- robots_engine_text
  local_mocked_bindings(robots_engine_text = function(text, urls, context, id) {
    if (identical(context$product_token, "Bingbot")) {
      stop("no such rule")
    }
    decide(text, urls, context, id)
  })
  op_serve(rc_pages())
  # As several sources are read, so that only the result tells.
  audit <- op_quiet(audit_sitemap(op_url("s.xml"), checks = "all"))
  view <- function(name) audit_findings(audit, name)
  expect_identical(rc_blocked(view("google")), "google Googlebot")
  expect_identical(rc_blocked(view("yandex")), "yandex Yandex")
  expect_identical(rc_blocked(view("bing")), character())
  verdict <- function(name) {
    verdicts <- check_verdicts(view(name))
    verdicts$verdict[verdicts$code == "ROBOTS_DISALLOWED"]
  }
  expect_identical(verdict("google"), "fired")
  expect_identical(verdict("bing"), "not-run")

  # Also where the caller supplied the file, and where the first request fails.
  audit <- op_quiet(audit_sitemap(
    op_site,
    from = "root",
    use_known_paths = FALSE,
    checks = "all",
    robots_txt = paste0("Sitemap: ", op_url("s.xml"), "\n", rc_rules)
  ))
  expect_identical(rc_blocked(view("google")), "google Googlebot")
  expect_identical(verdict("bing"), "not-run")
  ask <- robots_engine_decisions
  local_mocked_bindings(robots_engine_decisions = function(urls, contexts) {
    if ("Bingbot" %in% vapply(contexts, `[[`, "", "product_token")) {
      stop("no such rule")
    }
    ask(urls, contexts)
  })
  audit <- op_quiet(audit_sitemap(op_url("s.xml"), checks = "all"))
  expect_identical(rc_blocked(view("google")), "google Googlebot")
  expect_identical(rc_blocked(view("yandex")), "yandex Yandex")
  expect_identical(verdict("bing"), "not-run")

  # The warning about it is about the call, and not a failed fetch.
  withr::local_options(warn = 2)
  expect_error(
    validate_sitemap_ruleset(op_url("s.xml"), "bing", check_robots = TRUE),
    "no such rule",
    class = "sitemapr_robots_engine_failed"
  )
  expect_error(
    audit_sitemap(op_url("s.xml"), checks = "all"),
    "no such rule",
    class = "sitemapr_robots_engine_failed"
  )
})

test_that("a message leaves out a group that robotstxtr does not tell", {
  results <- robots_engine_text(
    "User-agent: *\nDisallow: /a",
    op_url("a"),
    robots_context(),
    op_url("robots.txt")
  )
  results$results$group_token <- NULL
  view <- robots_findings_view(results$results, results$evidence)
  expect_identical(robots_matched_rules(view), "matched disallow '/a'")
})

test_that("the noindex hint names the group that decided", {
  skip_if_not(rc_tells)
  hint <- function(rules) {
    op_serve(list(
      "robots.txt" = rules,
      "a" = list(
        body = "<html></html>",
        headers = list("Content-Type" = "text/html", "X-Robots-Tag" = "noindex")
      )
    ))
    findings <- op_quiet(validate_sitemap_ruleset(
      op_file(op_urlset("a")),
      "google",
      check_robots = TRUE,
      inspect_pages = TRUE
    ))
    found(findings, "PAGE_XROBOTSTAG_NOINDEX")$remediation_hint
  }
  expect_match(
    hint("User-agent: Googlebot\nDisallow: /a"),
    "for the 'Googlebot' group",
    fixed = TRUE
  )
  expect_match(
    hint("User-agent: *\nDisallow: /a"),
    "for the '*' group",
    fixed = TRUE
  )
})
