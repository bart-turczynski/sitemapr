# Tests for the run manifest (R/run-manifest.R, ADR-014): the sink the
# validate/audit pipelines record into, the one attribute that holds what a run
# checked, how the sources of a call are joined, and the readers.
#
# The invariant under test is asymmetric and worth stating: the manifest may
# only ADD evidence. A run that did not exercise a layer must never carry it,
# because the report would then advertise a check that never ran.

# ---- the sink primitives -----------------------------------------------------

# httr2 serves the mocked responses (Suggests).
skip_if_not_installed("httr2")

test_that("a fresh sink has recorded nothing", {
  expect_identical(layer_sink_new()$layers, character(0))
})

test_that("recording accumulates layers without duplicating them", {
  sink <- layer_sink_new()
  layer_sink_record(sink, "schema")
  layer_sink_record(sink, "robots")
  layer_sink_record(sink, "schema")

  expect_identical(sink$layers, c("schema", "robots"))
})

test_that("recording into a NULL sink is a no-op, not an error", {
  expect_null(layer_sink_record(NULL, "schema"))
})

# ---- one manifest ------------------------------------------------------------

rm_checks <- function(source, state = "passed") {
  source_check_rows(source, state, NA_character_, state != "blocked")
}

rm_stamp <- function(...) {
  run_manifest_stamp(empty_findings_contract(), run_manifest(...))
}

test_that("a baseline manifest that recorded nothing claims nothing", {
  f <- rm_stamp()
  views <- c("layers_run", "page_coverage", "ruleset_run", "source_checks")
  expect_false(any(views %in% names(attributes(f))))
  expect_named(findings_manifest(f)$rulesets, "sitemaps.org")
})

test_that("the documented attributes are written from the manifest", {
  coverage <- page_coverage_attr(list(eligible = 1L))
  spec <- findings_ruleset_spec("yandex", ruleset_context())
  checks <- rm_checks("https://e.com/s.xml")
  f <- rm_stamp(
    spec,
    checks = checks,
    layers = c("schema", "robots"),
    page_coverage = coverage,
    loc_check = NA,
    archive_encoding = TRUE
  )

  expect_identical(attr(f, "layers_run"), c("schema", "robots"))
  expect_identical(attr(f, "page_coverage"), coverage)
  expect_identical(attr(f, "ruleset_run"), "yandex")
  expect_identical(attr(f, "source_checks"), checks)

  expect_identical(findings_layers_run(f), c("schema", "robots"))
  expect_identical(findings_page_coverage(f), coverage)
  expect_identical(findings_ruleset_run(f), "yandex")
  expect_identical(findings_source_checks(f), checks)
  expect_identical(findings_loc_check(f), NA)
  expect_true(findings_archive_encoding(f))
})

test_that("the readers never read the documented attributes back", {
  f <- empty_findings_contract()
  attr(f, "layers_run") <- "robots"
  attr(f, "page_coverage") <- list(eligible = 1L)
  attr(f, "ruleset_run") <- "yandex"
  attr(f, "source_checks") <- rm_checks("https://e.com/s.xml")

  expect_identical(findings_layers_run(f), character(0))
  expect_null(findings_page_coverage(f))
  expect_identical(findings_ruleset_run(f), character(0))
  expect_null(findings_source_checks(f))
  expect_null(findings_loc_check(f))
  expect_null(findings_archive_encoding(f))
  expect_identical(
    findings_precap_totals(f),
    stats::setNames(integer(0), character(0))
  )
})

test_that("a new stamp replaces everything the table carried before", {
  f <- rm_stamp("yandex", layers = "robots", checks = rm_checks("a"))
  f <- run_manifest_stamp(f, run_manifest())
  expect_identical(attributes(f), attributes(rm_stamp()))
})

# ---- joining -----------------------------------------------------------------

test_that("joining keeps every source's evidence, clean ones included", {
  parts <- list(
    run_manifest(
      layers = "schema",
      checks = rm_checks("a"),
      loc_check = TRUE,
      archive_encoding = NA
    ),
    NULL,
    run_manifest(
      layers = c("schema", "robots"),
      checks = rm_checks("b", "blocked"),
      loc_check = FALSE,
      archive_encoding = TRUE
    )
  )
  forward <- run_manifest_combine(parts)
  backward <- run_manifest_combine(rev(parts))
  a <- rm_checks("a")
  b <- rm_checks("b", "blocked")

  expect_identical(forward$rulesets[["sitemaps.org"]]$checks, rbind(a, b))
  expect_identical(backward$rulesets[["sitemaps.org"]]$checks, rbind(b, a))
  for (out in list(forward, backward)) {
    expect_setequal(out$layers, c("schema", "robots"))
    # One unread document outweighs a read one, and NA has no say.
    expect_false(out$loc_check)
    expect_true(out$archive_encoding)
  }
})

test_that("joining nothing yields a manifest that claims nothing", {
  out <- run_manifest_combine(list(run_manifest(), run_manifest()))
  expect_identical(out, run_manifest())
  expect_identical(run_manifest_combine(list())$layers, character(0))
})

test_that("joining drops totals, which cannot be added up", {
  capped <- run_manifest_set_totals(
    run_manifest(),
    c(X = 500L),
    list(sitemaps.org = c(X = 500L))
  )
  out <- run_manifest_combine(list(capped, capped))
  expect_length(out$totals, 0L)
  expect_length(out$rulesets[["sitemaps.org"]]$totals, 0L)
})

test_that("one run can hold several rulesets, each with its own verdicts", {
  page <- list(eligible = 1L)
  google <- run_manifest(
    "google",
    checks = rbind(rm_checks("a", "fired"), rm_checks("b")),
    layers = "schema"
  )
  yandex <- run_manifest(
    "yandex",
    checks = rm_checks("a"),
    page_coverage = page
  )
  out <- run_manifest_combine(list(run_manifest(), google, yandex, google))
  # 205 rows of X, of which 150 fall under both engines.
  out <- run_manifest_set_totals(
    out,
    c(X = 205L),
    list(google = c(X = 205L), yandex = c(X = 150L))
  )
  f <- run_manifest_stamp(empty_findings_contract(), out)

  # A source checked under one ruleset proves nothing under another.
  expect_identical(
    findings_source_checks(f, "google"),
    rbind(
      google$rulesets$google$checks,
      google$rulesets$google$checks
    )
  )
  expect_identical(findings_source_checks(f, "yandex"), rm_checks("a"))
  expect_null(findings_source_checks(f, "sitemaps.org"))
  expect_null(findings_source_checks(f, "bing"))
  expect_identical(findings_precap_totals(f, "google"), c(X = 205L))
  expect_identical(findings_precap_totals(f, "yandex"), c(X = 150L))
  expect_length(findings_precap_totals(f, "sitemaps.org"), 0L)
  # Without a ruleset, the count is the whole table's, one per row.
  expect_identical(findings_precap_totals(f), c(X = 205L))
  # Checks have no such whole: a reader has to say whose it means.
  expect_error(findings_source_checks(f))

  # Facts about the documents are shared.
  expect_identical(findings_layers_run(f), "schema")
  expect_identical(findings_page_coverage(f), page)

  expect_identical(attr(f, "ruleset_run"), c("google", "yandex"))
  view <- attr(f, "source_checks")
  expect_named(view, c("ruleset", names(rm_checks("a"))))
  expect_identical(view$ruleset, rep(c("google", "yandex"), c(16L, 4L)))
})

test_that("joined contracts keep one manifest, not the first source's", {
  a <- rm_stamp(layers = "schema", checks = rm_checks("a"), loc_check = TRUE)
  b <- rm_stamp(layers = "robots", checks = rm_checks("b"), loc_check = NA)
  f <- combine_findings_contracts(list(a, b))
  expect_identical(findings_layers_run(f), c("schema", "robots"))
  expect_identical(findings_source_checks(f)$source, rep(c("a", "b"), each = 4))
  expect_true(findings_loc_check(f))
})

test_that("the call's ruleset survives a join without any source", {
  spec <- findings_ruleset_spec("yandex", ruleset_context())
  f <- combine_findings_contracts(list(), spec)
  expect_identical(findings_ruleset_run(f), "yandex")
})

# ---- wiring: what the pipelines actually record ------------------------------

lr_urlset <- function(loc) {
  path <- withr::local_tempfile(fileext = ".xml", .local_envir = parent.frame())
  writeLines(
    paste0(
      '<urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">',
      "<url><loc>",
      loc,
      "</loc></url></urlset>"
    ),
    path
  )
  path
}

# A robots.txt allowing everything, so the robots layer runs and emits NOTHING —
# the case the manifest exists for.
lr_allow_all <- function(req) {
  httr2::response(
    status_code = 200L,
    url = req$url,
    body = charToRaw("User-agent: *\nDisallow: /other\n")
  )
}

test_that("a clean check_robots run records the robots layer", {
  skip_if_not_installed("robotstxtr")
  path <- lr_urlset("https://allow.example/ok")
  f <- httr2::with_mocked_responses(
    lr_allow_all,
    validate_sitemap(path, mode = "non-strict", check_robots = TRUE)
  )

  # No robots finding fired, yet the layer is recorded as having run.
  expect_identical(sum(f$layer == "robots"), 0L)
  expect_true("robots" %in% findings_layers_run(f))
})

test_that("a default call records no robots layer", {
  # The load-bearing negative: claiming a check ran when it did not is the one
  # failure mode this whole section is built to avoid.
  path <- lr_urlset("https://allow.example/ok")
  f <- validate_sitemap(path, mode = "non-strict")

  expect_false("robots" %in% findings_layers_run(f))
})

test_that("a gzip source records the schema layer its format hides", {
  f <- suppressWarnings(validate_sitemap(
    test_path("fixtures", "corpus", "compressed", "valid.xml.gz")
  ))
  expect_true("schema" %in% findings_layers_run(f))
})

test_that("an archive records no schema layer, because none runs", {
  # validate_archive_parts() reaches no validate_schema() call, so recording
  # `schema` here would be a false claim rather than a fix.
  f <- suppressWarnings(validate_sitemap(
    test_path("fixtures", "corpus", "compressed", "valid.tar.gz")
  ))
  expect_false("schema" %in% findings_layers_run(f))
})

test_that("an unsupported root records no schema layer", {
  # The short-circuit returns before validate_schema() is reached.
  f <- suppressWarnings(validate_sitemap(
    test_path("fixtures", "unsupported-root.xml")
  ))
  expect_false("schema" %in% findings_layers_run(f))
})

test_that("a clean batch run keeps its stamp through the zero-row combine", {
  # combine_findings_contracts() drops zero-row parts, but joins the manifests
  # of all of them, or a clean run would lose exactly the evidence it produced.
  skip_if_not_installed("robotstxtr")
  paths <- c(
    lr_urlset("https://allow.example/a"),
    lr_urlset("https://allow.example/b")
  )
  f <- httr2::with_mocked_responses(
    lr_allow_all,
    validate_sitemaps(paths, mode = "non-strict", check_robots = TRUE)
  )

  expect_identical(nrow(f), 0L)
  expect_true(all(c("schema", "robots") %in% findings_layers_run(f)))
})

test_that("the audit projection stamps the same layers as validate", {
  gz <- test_path("fixtures", "corpus", "compressed", "valid.xml.gz")
  audited <- suppressWarnings(audit_findings(audit_sitemap(gz)))
  validated <- suppressWarnings(validate_sitemap(gz))

  expect_identical(
    findings_layers_run(audited),
    findings_layers_run(validated)
  )
  expect_true("schema" %in% findings_layers_run(audited))
})

test_that("a run names its ruleset whether it found anything or not", {
  clean <- lr_urlset("https://allow.example/ok")
  broken <- withr::local_tempfile(fileext = ".xml")
  writeLines("<urlset", broken)
  ruleset <- function(x) {
    findings_ruleset_run(validate_sitemaps_ruleset(x, "yandex"))
  }
  expect_identical(nrow(validate_sitemaps_ruleset(clean, "yandex")), 0L)
  expect_identical(ruleset(clean), "yandex")
  expect_identical(ruleset(broken), "yandex")
  expect_identical(ruleset(c(clean, broken)), "yandex")
  expect_identical(findings_ruleset_run(validate_sitemap(clean)), character(0))
})
