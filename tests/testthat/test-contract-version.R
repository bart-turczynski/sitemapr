# Unit tests for the published cross-port contract identity
# (R/contract-version.R), the ADR-009 §7 obligation sitemapr owes its two
# siblings.
#
# The revision/digest pair is guarded at build time by
# tools/check-findings-registry.R against docs/findings-registry.csv. That copy
# is .Rbuildignore'd, so these tests check the SHIPPED inst/ copy instead — the
# one an installed package actually reads. Both copies are asserted
# byte-identical by the same tools script, so agreeing with either is agreeing
# with both.

test_that("the published contract has the documented shape", {
  con <- sitemap_contract()

  expect_named(
    con,
    c(
      "contract_id",
      "contract_version",
      "legacy_contract_version",
      "registry_revision",
      "ruleset_revisions",
      "sibling_versions"
    )
  )
  expect_identical(con$contract_version, "2")
  expect_identical(con$legacy_contract_version, "1")
})

test_that("contract_id is derived from the version, not restated", {
  # A hand-written id could drift from the number it names.
  con <- sitemap_contract()

  expect_identical(
    con$contract_id,
    paste0("sitemapr.findings/v", con$contract_version)
  )
})

test_that("the nested ruleset revisions agree with ruleset_revision()", {
  con <- sitemap_contract()

  expect_identical(
    con$ruleset_revisions,
    vapply(sitemap_rulesets(), ruleset_revision, character(1))
  )
})

test_that("both siblings are published with a range apiece", {
  sib <- sitemap_contract()$sibling_versions

  expect_named(sib, c("sitemap-validator", "robotstxtr"))
  expect_true(all(grepl("^>= [0-9.]+, < [0-9.]+$", sib)))
})

test_that("the robotstxtr range covers the version DESCRIPTION pins", {
  # The declared range and the actual Remotes/Suggests pin are two statements
  # about one integration; a build that pins outside its own published range is
  # advertising compatibility it does not exercise.
  sib <- sitemap_contract()$sibling_versions

  expect_identical(sib[["robotstxtr"]], ">= 0.3.0, < 0.4.0")
})

test_that("the published registry digest matches the shipped registry", {
  # The build-time guard reads docs/; this reads inst/, so a partial copy that
  # updated one file and not the other cannot pass both.
  path <- system.file("findings-registry.csv", package = "sitemapr")
  skip_if(!nzchar(path), "registry not installed")

  expect_identical(
    unname(tools::md5sum(path)),
    sitemapr_test_call("findings_registry_digest")
  )
})

test_that("the published registry revision stays 2026-12-15", {
  # SITE-hqngpguh adds the `.N` same-day suffix without renumbering history:
  # the value already published stays as it is.
  expect_identical(sitemap_contract()$registry_revision, "2026-12-15")
})

test_that("the registry revision is an ISO date with an optional .N", {
  is_rev <- sitemapr_test_internal("is_registry_revision")

  expect_true(is_rev(sitemap_contract()$registry_revision))
  expect_identical(
    is_rev(c("2026-12-15", "2026-12-15.2", "2026-12-15.10")),
    c(TRUE, TRUE, TRUE)
  )
  expect_identical(
    is_rev(c(
      "2026-12-15.0",
      "2026-12-15.",
      "2026-12-15.02",
      "2026-12-15-2",
      "2026-13-40",
      "x2026-12-15"
    )),
    rep(FALSE, 6L)
  )
})

test_that("registry revisions order by date, then by numeric suffix", {
  cmp <- sitemapr_test_internal("compare_registry_revisions")

  # A bare date is change 1 of its day.
  expect_identical(cmp("2026-12-15", "2026-12-15.2"), -1L)
  expect_identical(cmp("2026-12-15.1", "2026-12-15"), 0L)
  # Numeric, not lexical: ".10" sorts before ".9" as text.
  expect_identical(cmp("2026-12-15.10", "2026-12-15.9"), 1L)
  expect_identical(cmp("2026-12-15.2", "2026-12-15.10"), -1L)
  # The date outranks any suffix.
  expect_identical(cmp("2026-12-16", "2026-12-15.10"), 1L)
})

test_that("a registry edit must advance the revision past main's", {
  problem <- sitemapr_test_internal("registry_revision_problem")

  # Registry unchanged: any revision passes, a moved one included.
  expect_null(problem(FALSE, "2026-12-15", "2026-12-15"))
  expect_null(problem(FALSE, "2026-12-16", "2026-12-15"))
  # Registry changed: the revision has to advance.
  expect_match(
    problem(TRUE, "2026-12-15", "2026-12-15"),
    "still main's 2026-12-15",
    fixed = TRUE
  )
  expect_null(problem(TRUE, "2026-12-15.2", "2026-12-15"))
  expect_null(problem(TRUE, "2026-12-16", "2026-12-15.3"))
  expect_null(problem(TRUE, "2026-12-15.10", "2026-12-15.9"))
  expect_match(
    problem(TRUE, "2026-12-15.9", "2026-12-15.10"),
    "does not advance",
    fixed = TRUE
  )
  expect_match(
    problem(TRUE, "2026-12-15.1", "2026-12-15"),
    "does not advance",
    fixed = TRUE
  )
  expect_match(
    problem(TRUE, "2026-12-15-2", "2026-12-15"),
    "is not YYYY-MM-DD",
    fixed = TRUE
  )
})
