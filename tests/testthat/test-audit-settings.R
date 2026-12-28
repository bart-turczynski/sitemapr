# compare_sitemap_audits() tells a change of the site from a change of the
# settings (#82).

skip_on_cran()

# A sitemap with four problems, each reported at one level in both modes.
as_file <- function(env = parent.frame()) {
  entry <- function(loc, rest) sprintf("<url><loc>%s</loc>%s</url>", loc, rest)
  op_file(
    paste0(
      '<urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">',
      entry(op_url("1"), "<lastmod>yesterday</lastmod>"),
      entry(op_url("2"), "<priority>7</priority>"),
      entry("/three", ""),
      entry(op_url("4"), "<changefreq>often</changefreq>"),
      "</urlset>"
    ),
    env = env
  )
}

as_audit <- function(findings) sitemap_audit(findings = findings)

as_changes <- function(old, new) {
  counts <- summary(compare_sitemap_audits(old, new))
  counts <- counts[counts$component == "findings", ]
  c(counts$added, counts$removed, counts$changed)
}

as_settings <- function(old, new) {
  settings <- compare_sitemap_audits(old, new)$settings
  settings$setting[which(settings$differs)]
}

# `n` equal findings.
as_findings <- function(n, severity = "warning", message = "m") {
  tibble::tibble(
    code = "PROTOCOL_LASTMOD_INVALID",
    severity = rep(severity, length.out = n),
    layer = "protocol",
    subject_type = "url",
    subject_ref = "s.xml#url:0",
    message = message,
    evidence = finding_evidence(rep("x", n)),
    mode = "strict",
    is_strict_only = FALSE,
    remediation_hint = NA_character_
  )
}

test_that("the same settings give no change and no note", {
  file <- as_file()
  old <- audit_sitemap(file)
  diff <- compare_sitemap_audits(old, audit_sitemap(file, collect = FALSE))
  expect_gte(nrow(audit_findings(old)), 4L)
  expect_identical(as_changes(old, audit_sitemap(file)), c(0L, 0L, 0L))
  expect_false(any(diff$settings$differs))
  expect_identical(diff$components$findings$added, audit_findings(old)[0L, ])
  same <- compare_sitemap_audits(old, old)
  expect_identical(
    capture.output(print(same)),
    c("<sitemap_audit_diff>", "  no changes")
  )
})

test_that("what only strict mode says or raises follows the mode", {
  text <- sub(
    "</url>",
    "<lastmod>2024-01-02</lastmod></url>",
    op_urlset("1"),
    fixed = TRUE
  )
  declared <- paste0('<?xml version="1.0" encoding="ISO-8859-1"?>', text)
  file <- op_file(c(as.raw(c(0xEF, 0xBB, 0xBF)), charToRaw(declared)))
  audit <- function(mode) op_quiet(audit_sitemap(file, mode = mode))
  diff <- compare_sitemap_audits(audit("strict"), audit("non-strict"))
  found <- diff$components$findings
  expect_identical(found$removed$code, "PROTOCOL_LASTMOD_DATE_ONLY")
  expect_identical(found$changed$code, "ENCODING_BOM_DECLARATION_CONFLICT")
  expect_identical(nrow(found$added), 0L)
})

test_that("another mode is a setting, not a change", {
  file <- as_file()
  old <- audit_sitemap(file)
  new <- audit_sitemap(file, mode = "non-strict")
  diff <- compare_sitemap_audits(old, new)
  found <- diff$components$findings
  expect_identical(nrow(found$removed), 0L)
  expect_identical(nrow(found$added), 0L)
  expect_identical(nrow(found$changed), 0L)
  expect_identical(as_settings(old, new), "mode")
  row <- diff$settings[diff$settings$setting == "mode", ]
  expect_identical(c(row$old, row$new), c("strict", "non-strict"))
  expect_identical(
    capture.output(print(diff))[2:4],
    c("  no changes", "  settings differ:", "    mode: strict -> non-strict")
  )
  expect_true(audit_unchanged(diff))
})

test_that("an engine's rules are a setting, not a change", {
  file <- as_file()
  baseline <- validate_sitemap(file)
  google <- validate_sitemap_ruleset(file, "google")
  same <- google$code %in% baseline$code
  diff <- compare_sitemap_audits(
    as_audit(baseline),
    as_audit(google[same, ])
  )
  expect_true(audit_unchanged(diff))
  expect_identical(
    as_settings(as_audit(baseline), as_audit(google)),
    c("sitemap_ruleset", "ruleset_revision", "context")
  )

  # A new revision of the rules, as an update of the package brings it.
  revised <- google
  revised$ruleset_revision <- "2099-01-01"
  manifest <- findings_manifest(google)
  manifest$settings[["ruleset_revision"]] <- "2099-01-01"
  attr(revised, "run_manifest") <- manifest
  expect_identical(
    as_changes(as_audit(google), as_audit(revised)),
    c(0L, 0L, 0L)
  )
  expect_identical(
    as_settings(as_audit(google), as_audit(revised)),
    "ruleset_revision"
  )
})

test_that("the same problem at another severity is changed", {
  warning <- as_audit(as_findings(1L))
  error <- as_audit(as_findings(1L, "error"))
  expect_identical(as_changes(warning, error), c(0L, 0L, 1L))
  changed <- compare_sitemap_audits(warning, error)$components$findings$changed
  expect_identical(changed$severity, "error")
  # The words can depend on the settings.
  other <- as_findings(1L, message = "another")
  other$remediation_hint <- "Do this."
  other$robots_context <- "mine"
  other <- as_audit(other)
  expect_identical(as_changes(warning, other), integer(3))
  expect_identical(as_changes(other, warning), integer(3))
})

test_that("words that name an engine do not change a finding", {
  html <- '<html><head><meta name="robots" content="noindex"></head></html>'
  op_serve(list(
    "1" = list(body = html, headers = list("Content-Type" = "text/html"))
  ))
  file <- op_file(op_urlset("1"))
  run <- function(...) {
    as_audit(op_quiet(validate_sitemap_ruleset(
      file,
      ...,
      inspect_pages = TRUE
    )))
  }
  baseline <- as_audit(op_quiet(validate_sitemap(file, inspect_pages = TRUE)))
  google <- run("google")
  bing <- run("bing")
  expect_in("PAGE_META_ROBOTS_NOINDEX", audit_findings(google)$code)
  messages <- function(x) audit_findings(x)$message
  expect_false(identical(messages(google), messages(bing)))
  expect_identical(as_changes(baseline, google), integer(3))
  expect_identical(as_changes(google, bing), integer(3))
})

test_that("a robots context is a setting, and its preset's name is none", {
  skip_if_no_robots_check()
  op_serve(list("robots.txt" = "User-agent: *\nDisallow: /2"))
  file <- as_file()
  plain <- as_audit(op_quiet(validate_sitemap(file, check_robots = TRUE)))
  run <- function(context) {
    as_audit(op_quiet(validate_sitemap_robots(file, context)))
  }
  wide <- run(robots_context())
  expect_identical(as_changes(plain, wide), integer(3))
  expect_identical(as_changes(wide, plain), integer(3))
  bot <- run(robots_context("Googlebot"))
  expect_identical(as_changes(wide, bot), integer(3))
  expect_identical(as_settings(wide, bot), "check_robots")
  preset <- run(robots_context_preset("google"))
  expect_identical(as_changes(bot, preset), integer(3))
  expect_identical(as_settings(bot, preset), character(0))
})

test_that("equal findings are counted", {
  audit <- function(...) as_audit(as_findings(...))
  expect_identical(as_changes(audit(2L), audit(1L)), c(0L, 1L, 0L))
  expect_identical(as_changes(audit(1L), audit(3L)), c(2L, 0L, 0L))
  expect_identical(as_changes(audit(2L), audit(2L)), c(0L, 0L, 0L))
  # One of two got worse, whichever comes first.
  mixed <- c("warning", "error")
  expect_identical(as_changes(audit(2L), audit(2L, mixed)), c(0L, 0L, 1L))
  expect_identical(
    as_changes(audit(2L, rev(mixed)), audit(2L, mixed)),
    integer(3)
  )
  # One is gone, and the other got worse.
  gone <- compare_sitemap_audits(audit(2L), audit(1L, "error"))
  expect_identical(nrow(gone$components$findings$changed), 1L)
  expect_identical(nrow(gone$components$findings$removed), 1L)
})

test_that("an audit without a record of its settings can be compared", {
  new <- audit_sitemap(as_file())
  old <- new
  manifest <- findings_manifest(old$findings)
  manifest$settings <- NULL
  attr(old$findings, "run_manifest") <- manifest
  note <- function(old, new) {
    diff <- compare_sitemap_audits(old, new)
    expect_true(audit_unchanged(diff))
    capture.output(print(diff))[-(1:2)]
  }
  settings <- compare_sitemap_audits(old, new)$settings
  expect_identical(unique(settings$old), "unknown")
  expect_identical(settings$new[[1L]], "strict")
  expect_identical(unique(settings$differs), NA)
  expect_identical(note(old, new), "  settings unknown: old")
  expect_identical(note(new, old), "  settings unknown: new")
  expect_identical(note(old, old), "  settings unknown: old and new")
  # Saved before there was a manifest at all.
  attr(old$findings, "run_manifest") <- NULL
  expect_identical(note(old, new), "  settings unknown: old")
  # A setting that one version records and another does not.
  manifest <- findings_manifest(new$findings)
  manifest$settings <- manifest$settings[-1L]
  attr(old$findings, "run_manifest") <- manifest
  expect_identical(
    note(old, new),
    c("  settings differ:", "    mode: unknown -> strict")
  )
})

test_that("findings of several runs joined by hand have no settings", {
  strict <- validate_sitemap(as_file())
  other <- validate_sitemap(as_file(), mode = "non-strict")
  joined <- compare_sitemap_audits(
    as_audit(rbind(strict, strict)),
    as_audit(rbind(strict, other))
  )
  expect_identical(
    attr(joined$settings, "unrecorded"),
    c("old", "new")
  )
  # A part of one run is still of that run.
  expect_identical(as_settings(as_audit(strict[1L, ]), as_audit(other)), "mode")
})

test_that("a run records what decides its findings, and no secret", {
  file <- as_file()
  settings <- function(findings) findings_manifest(findings)$settings
  default <- settings(validate_sitemap(file))
  expect_identical(settings(audit_findings(audit_sitemap(file))), default)
  expect_identical(settings(validate_sitemaps(c(file, as_file()))), default)
  changed <- function(...) {
    new <- settings(validate_sitemap(file, ...))
    expect_named(new, names(default))
    names(new)[new != default]
  }
  expect_identical(changed(offline = TRUE), "offline")
  limits <- fetch_limits(max_redirects = 3)
  expect_identical(changed(limits = limits), "limits.max_redirects")
  limits <- index_limits(max_total_urls = 100000)
  expect_identical(
    changed(index_limits = limits),
    "index_limits.max_total_urls"
  )
  expect_identical(default[["index_limits.max_total_urls"]], "25000000")
  op_serve(list("1" = "x", "2" = "x", "4" = "x"))
  expect_identical(
    op_quiet(changed(inspect_pages = TRUE, page_sample = 1L)),
    "inspect_pages"
  )
  withr::with_options(
    list(sitemapr.max_findings_per_code = 5),
    expect_identical(changed(), "max_findings_per_code")
  )
  # The limits that only an option sets count too.
  for (name in c("url_count", "images_per_url")) {
    withr::with_options(
      stats::setNames(list(1), paste0("sitemapr.max_", name)),
      expect_identical(changed(), paste0("protocol_limits.max_", name))
    )
  }
  withr::with_options(
    list(sitemapr.max_decompressed = 1e6, sitemapr.archive.max_files = 2),
    expect_identical(
      changed(),
      c("archive_limits.max_file_count", "max_decompressed")
    )
  )
  policy <- request_policy(auth = request_auth_basic("me", "secret"))
  expect_identical(changed(policy = policy, user_agent = "x"), character(0))

  op_serve(list("sitemap.xml" = op_urlset("1")))
  from <- function(...) {
    root <- op_quiet(audit_sitemap(op_site, from = "root", ...))
    settings(audit_findings(root))[["from"]]
  }
  start <- paste0(
    "root (use_robots: %s, use_known_paths: %s, robots_txt: %s, ",
    "max_candidates: %d)"
  )
  expect_identical(
    from(use_robots = FALSE),
    sprintf(start, "FALSE", "TRUE", "off", 50L)
  )
  withr::local_options(sitemapr.max_candidates = 1)
  expect_identical(
    from(use_known_paths = FALSE),
    sprintf(start, "TRUE", "FALSE", "fetched", 1L)
  )
  # Two drafts are two settings, and neither text is kept.
  drafts <- vapply(c("a.xml", "b.xml"), FUN.VALUE = "", function(path) {
    from(robots_txt = paste("Sitemap:", op_url(path)))
  })
  expect_match(drafts, "robots_txt: supplied [0-9a-f]{12}, ")
  expect_false(drafts[[1L]] == drafts[[2L]])
})
