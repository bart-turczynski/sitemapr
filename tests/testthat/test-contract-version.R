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

test_that("the published registry revision is well formed and not older", {
  # SITE-hqngpguh adds the `.N` same-day suffix without renumbering history,
  # so the value published then never goes back; later bumps need no edit.
  is_rev <- sitemapr_test_internal("is_registry_revision")
  cmp <- sitemapr_test_internal("compare_registry_revisions")
  published <- sitemap_contract()$registry_revision

  expect_true(is_rev(published))
  expect_gte(cmp(published, "2026-12-15"), 0L)
})

test_that("the registry revision is an ISO date with an optional .N", {
  is_rev <- sitemapr_test_internal("is_registry_revision")

  expect_identical(
    is_rev(c("2026-12-15", "2026-12-15.2", "2026-12-15.10")),
    c(TRUE, TRUE, TRUE)
  )
  # `.1` is refused: a bare date is change 1, and one revision gets one
  # spelling.
  expect_identical(
    is_rev(c(
      "2026-12-15.0",
      "2026-12-15.1",
      "2026-12-15.",
      "2026-12-15.02",
      "2026-12-15-2",
      "2026-13-40",
      "x2026-12-15"
    )),
    rep(FALSE, 7L)
  )
})

test_that("registry revisions order by date, then by numeric suffix", {
  cmp <- sitemapr_test_internal("compare_registry_revisions")

  # A bare date is change 1 of its day.
  expect_identical(cmp("2026-12-15", "2026-12-15.2"), -1L)
  expect_identical(cmp("2026-12-15", "2026-12-15"), 0L)
  # Numeric, not lexical: ".10" sorts before ".9" as text.
  expect_identical(cmp("2026-12-15.10", "2026-12-15.9"), 1L)
  expect_identical(cmp("2026-12-15.2", "2026-12-15.10"), -1L)
  # The date outranks any suffix.
  expect_identical(cmp("2026-12-16", "2026-12-15.10"), 1L)
})

test_that("a registry edit must advance the revision past main's", {
  rule <- sitemapr_test_internal("registry_revision_problem")
  today <- as.Date("2026-12-16")
  problem <- function(changed, head, base) rule(changed, head, base, today)

  # Registry unchanged: main's revision may stay, or move forward.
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
    "older than main's",
    fixed = TRUE
  )
  expect_match(
    problem(TRUE, "2026-12-15.1", "2026-12-15"),
    "is not YYYY-MM-DD",
    fixed = TRUE
  )
  expect_match(
    problem(TRUE, "2026-12-15-2", "2026-12-15"),
    "is not YYYY-MM-DD",
    fixed = TRUE
  )
})

test_that("a revision never goes back, registry changed or not", {
  rule <- sitemapr_test_internal("registry_revision_problem")
  today <- as.Date("2026-12-16")
  problem <- function(changed, head, base) rule(changed, head, base, today)

  # Lowering main's revision with the registry untouched is refused: else
  # push 1 lowers 2026-12-15.2 to 2026-12-15, and push 2 edits the registry
  # and republishes 2026-12-15.2 on different bytes, each passing alone.
  expect_match(
    problem(FALSE, "2026-12-15", "2026-12-15.2"),
    "older than main's 2026-12-15.2",
    fixed = TRUE
  )
  expect_match(
    problem(FALSE, "2026-12-14", "2026-12-15"),
    "older than main's",
    fixed = TRUE
  )
  expect_match(
    problem(TRUE, "2026-12-14", "2026-12-15"),
    "older than main's",
    fixed = TRUE
  )
  # Push 2 of that sequence is checked against the lowered value only if
  # push 1 lands, which the refusal above prevents.
  expect_null(problem(TRUE, "2026-12-15.2", "2026-12-15"))
})

test_that("a revision dated after tomorrow is refused", {
  rule <- sitemapr_test_internal("registry_revision_problem")
  today <- as.Date("2026-12-16")

  # Today and tomorrow (time-zone slack) pass.
  expect_null(rule(TRUE, "2026-12-16", "2026-12-15", today))
  expect_null(rule(TRUE, "2026-12-17.2", "2026-12-15", today))
  # A typo'd year would force every later revision above it.
  for (typo in c("2026-12-18", "2062-12-15", "2099-01-01")) {
    expect_match(
      rule(TRUE, typo, "2026-12-15", today),
      "is dated after 2026-12-17",
      fixed = TRUE
    )
    expect_match(
      rule(FALSE, typo, "2026-12-15", today),
      "is dated after 2026-12-17",
      fixed = TRUE
    )
  }
  # A base already dated ahead does not block a push that keeps it.
  expect_null(rule(FALSE, "2099-01-01", "2099-01-01", today))
})
