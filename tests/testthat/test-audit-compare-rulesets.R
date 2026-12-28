# compare_sitemap_audits() of audits made with `checks` (#83): with the same
# engines the tables are compared as they are, with others only the rules that
# both audits checked, on their full tables.

cr_priority <- "PROTOCOL_PRIORITY_OUT_OF_RANGE"

# Audits the sitemap in `file` with new entries, one per `priority`: over 1 is a
# problem that Yandex rates higher than the others. The addresses of `long`
# break a rule of Yandex alone.
cr_audit <- function(file, priority, checks = NULL, long = 0L, ...) {
  loc <- c(
    op_url(paste0("p", seq_along(priority))),
    op_url(rep("l", long), seq_len(long), strrep("a", 1600L))
  )
  rated <- c(priority, rep("0.5", long))
  extra <- sprintf("<priority>%s</priority>", rated)
  writeLines(rs_urls(loc, extra = extra), file)
  audit_sitemap(file, checks = checks, offline = TRUE, ...)
}

cr_diff <- function(old, new) {
  compare_sitemap_audits(old, new)$components$findings
}

cr_rows <- function(findings) {
  paste(findings$code, findings$severity, findings$rulesets, sep = " | ")
}

cr_print <- function(diff) {
  out <- capture.output(print(diff))
  out[startsWith(out, "  rules")]
}

test_that("an engine that only one audit checked is no change", {
  file <- withr::local_tempfile(fileext = ".xml")
  old <- cr_audit(file, c("2", "0.5"), long = 1L)
  new <- cr_audit(file, c("2", "0.5"), c("google", "yandex"), long = 1L)
  expect_gt(nrow(audit_findings(new)), nrow(audit_findings(old)))
  for (diff in list(
    compare_sitemap_audits(old, new),
    compare_sitemap_audits(new, old)
  )) {
    expect_true(audit_unchanged(diff))
    expect_named(diff$components$findings$added, names(audit_findings(old)))
  }
  diff <- compare_sitemap_audits(old, new)
  expect_identical(diff$rulesets$ruleset, c("sitemaps.org", "google", "yandex"))
  expect_identical(diff$rulesets$old, c(TRUE, FALSE, FALSE))
  expect_identical(diff$rulesets$new, c(TRUE, TRUE, TRUE))
  expect_identical(
    cr_print(diff),
    "  rules compared: sitemaps.org (only new: google, yandex)"
  )
  expect_in("sitemap_ruleset", diff$settings$setting[diff$settings$differs])
})

test_that("a change names the shared rules it falls under", {
  file <- withr::local_tempfile(fileext = ".xml")
  old <- cr_audit(file, c("0.5", "0.5"), c("google", "yandex"))
  new <- cr_audit(file, c("0.5", "2"), c("bing", "yandex"), long = 1L)
  diff <- cr_diff(old, new)
  priority <- diff$added[diff$added$code == cr_priority, ]
  expect_setequal(
    cr_rows(priority),
    paste(
      cr_priority,
      c("info | sitemaps.org", "warning | yandex"),
      sep = " | "
    )
  )
  expect_in(
    "PROTOCOL_URL_DECODED_TOO_LONG | error | yandex",
    cr_rows(diff$added)
  )
  expect_identical(nrow(diff$removed) + nrow(diff$changed), 0L)
  expect_identical(cr_diff(new, old)$removed, diff$added)
  expect_identical(
    cr_print(compare_sitemap_audits(old, new)),
    "  rules compared: sitemaps.org, yandex (only old: google; only new: bing)"
  )
})

test_that("audits with the same engines are compared as they are", {
  file <- withr::local_tempfile(fileext = ".xml")
  engines <- c("google", "bing", "yandex")
  old <- cr_audit(file, c("2", "0.5"), engines, long = 1L)
  same <- compare_sitemap_audits(old, old)
  expect_true(audit_unchanged(same))
  expect_true(all(same$rulesets$old & same$rulesets$new))
  expect_length(cr_print(same), 0L)
  # Another severity, and other rules.
  new <- old
  at <- which(
    new$findings$code == cr_priority & new$findings$severity == "info"
  )
  new$findings$severity[at] <- "error"
  expect_identical(
    cr_rows(cr_diff(old, new)$changed),
    paste(cr_priority, "error", "sitemaps.org, google, bing", sep = " | ")
  )
  new$findings$severity[at] <- "info"
  new$findings$rulesets[at] <- "sitemaps.org, bing"
  diff <- cr_diff(old, new)
  expect_identical(
    cr_rows(diff$changed),
    paste(cr_priority, "info", "sitemaps.org, bing", sep = " | ")
  )
  expect_identical(nrow(diff$added) + nrow(diff$removed), 0L)
})

test_that("a change that the audits show is found although a view caps it", {
  withr::local_options(sitemapr.max_findings_per_code = 1)
  audit <- function(page) {
    op_serve(list("deep/s.xml" = rs_urls("https://other.example/", page)))
    op_quiet(audit_sitemap(
      op_url("deep/s.xml"),
      checks = "google",
      ruleset_context = ruleset_context_gsc(op_site)
    ))
  }
  old <- audit(op_url("p1"))
  new <- audit(op_url("p2"))
  scope <- "PROTOCOL_URL_OUT_OF_SCOPE | warning | sitemaps.org"
  expect_in(scope, cr_rows(audit_findings(old)))
  diff <- cr_diff(old, new)
  expect_in(scope, cr_rows(diff$added))
  expect_in(scope, cr_rows(diff$removed))
})

test_that("the cap of a joined table is no change", {
  withr::local_options(sitemapr.max_findings_per_code = 3)
  file <- withr::local_tempfile(fileext = ".xml")
  bad <- rep("2", 3L)
  old <- cr_audit(file, bad)
  new <- cr_audit(file, bad, c("google", "yandex"))
  info <- function(findings) {
    sum(findings$code == cr_priority & findings$severity == "info")
  }
  # The joined table had to leave out one that the first audit has.
  expect_identical(info(audit_findings(old)), 3L)
  expect_lt(info(audit_findings(new)), 3L)
  expect_true(audit_unchanged(compare_sitemap_audits(old, new)))
})

test_that("findings that were changed by hand are compared as they are", {
  withr::local_options(sitemapr.max_findings_per_code = 3)
  file <- withr::local_tempfile(fileext = ".xml")
  old <- cr_audit(file, rep("2", 4L), c("google", "yandex"))
  new <- old
  gone <- new$findings$code == "SCHEMA_INVALID"
  new$findings <- new$findings[!gone, ]
  diff <- cr_diff(old, new)
  expect_identical(unique(diff$removed$code), "SCHEMA_INVALID")
  expect_identical(nrow(diff$added) + nrow(diff$changed), 0L)
  # The same rows, one with another severity: the kept tables don't have it.
  new <- old
  at <- which(
    new$findings$code == cr_priority & new$findings$severity == "warning"
  )
  new$findings$severity[at] <- "error"
  severity <- function(x, name) {
    findings <- audit_findings(x, name)
    unique(findings$severity[findings$code == cr_priority])
  }
  expect_identical(severity(old, "yandex"), "warning")
  expect_identical(severity(new, "yandex"), "error")
  expect_identical(severity(new, "google"), "info")
  expect_identical(
    cr_rows(cr_diff(old, new)$changed),
    cr_rows(new$findings[at, ])
  )
  # Compared with another engine's audit, both by the rows they show.
  withr::local_options(sitemapr.max_findings_per_code = 500)
  old <- cr_audit(file, "2", c("google", "yandex"))
  new <- cr_audit(file, "2", "yandex")
  new$findings <- new$findings[new$findings$code != "SCHEMA_INVALID", ]
  diff <- cr_diff(old, new)
  expect_setequal(
    cr_rows(diff$removed),
    paste0("SCHEMA_INVALID | ", c("info | sitemaps.org", "warning | yandex"))
  )
  expect_identical(nrow(diff$added) + nrow(diff$changed), 0L)
})

test_that("a saved audit keeps the tables of its engines", {
  file <- withr::local_tempfile(fileext = ".xml")
  audit <- cr_audit(file, "2", c("google", "yandex"), long = 1L)
  saved <- withr::local_tempfile(fileext = ".rds")
  saveRDS(audit, saved)
  loaded <- readRDS(saved)
  expect_true(audit_has_views(loaded))
  expect_identical(
    audit_findings(loaded, "yandex"),
    audit_findings(audit, "yandex")
  )
})

test_that("findings joined by hand have the rules that their rows name", {
  file <- withr::local_tempfile(fileext = ".xml")
  cr_audit(file, "2", long = 1L)
  google <- validate_sitemap_ruleset(file, "google")
  yandex <- validate_sitemap_ruleset(file, "yandex")
  expect_false(anyNA(google$ruleset))
  # rbind() keeps the manifest of the first.
  both <- sitemap_audit(findings = rbind(google, yandex))
  expect_identical(findings_rulesets(both$findings), c("google", "yandex"))
  expect_identical(
    as.data.frame(audit_findings(both, "yandex")),
    as.data.frame(yandex),
    ignore_attr = c("run_manifest", "source_checks", "ruleset_run")
  )
  diff <- compare_sitemap_audits(both, sitemap_audit(findings = google))
  expect_true(audit_unchanged(diff))
  expect_identical(
    cr_print(diff),
    "  rules compared: google (only old: yandex)"
  )
})

test_that("findings without a manifest name their rules in their rows", {
  file <- withr::local_tempfile(fileext = ".xml")
  bare <- function(findings) {
    attr(findings, "run_manifest") <- NULL
    sitemap_audit(findings = findings)
  }
  joined <- cr_audit(file, "2", c("google", "yandex"), long = 1L)
  old <- bare(audit_findings(joined))
  expect_true(audit_unchanged(compare_sitemap_audits(old, old)))
  diff <- compare_sitemap_audits(old, bare(audit_findings(joined, "yandex")))
  expect_identical(diff$rulesets$ruleset[diff$rulesets$new], "yandex")
  expect_true(audit_unchanged(diff))
  # The rules of an engine alone have none in common with a baseline run.
  diff <- compare_sitemap_audits(
    bare(audit_findings(joined, "sitemaps.org")),
    bare(audit_findings(joined, "yandex"))
  )
  expect_identical(
    cr_print(diff),
    "  rules: none in both audits, so all findings were compared"
  )
  expect_gt(nrow(diff$components$findings$changed), 0L)
  # One without findings, from before there was a manifest.
  clean <- cr_audit(file, "0.5")
  yandex <- bare(validate_sitemap_ruleset(file, "yandex"))
  expect_identical(nrow(audit_findings(yandex)), 0L)
  expect_identical(findings_rulesets(audit_findings(yandex)), "yandex")
  expect_identical(findings_rulesets(audit_findings(clean)), "sitemaps.org")
})

test_that("the evidence of a joined difference tells two problems apart", {
  url <- function(letter) op_url(strrep(letter, 2200L))
  file <- withr::local_tempfile(fileext = ".xml")
  long <- function(ruleset, letter) {
    writeLines(rs_urls(url(letter)), file)
    findings <- validate_sitemap_ruleset(file, ruleset)
    findings[findings$code == "PROTOCOL_URL_TOO_LONG", ]
  }
  writeLines(rs_urls(op_url("a")), file)
  old <- audit_sitemap(file, checks = c("google", "bing"), offline = TRUE)
  new <- rbind(long("google", "x"), long("bing", "y"))
  attr(new, "run_manifest") <- NULL
  added <- cr_diff(old, sitemap_audit(findings = new))$added
  expect_setequal(added$rulesets, c("google", "bing"))
  expect_identical(nrow(added), 2L)
})

test_that("engines do not change what a capture covers", {
  file <- withr::local_tempfile(fileext = ".xml")
  old <- cr_audit(file, "2", long = 1L, coverage = TRUE)
  engines <- c("google", "yandex")
  new <- cr_audit(file, "2", engines, long = 1L, coverage = TRUE)
  diff <- compare_sitemap_audits(old, new, coverage = TRUE)
  expect_identical(
    diff$coverage,
    compare_sitemap_audits(old, old, coverage = TRUE)$coverage
  )
})
