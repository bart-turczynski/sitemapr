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

  expect_identical(sib[["robotstxtr"]], ">= 0.3.1.9000, < 0.5.0")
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

test_that("a malformed main revision fails closed", {
  rule <- sitemapr_test_internal("registry_revision_problem")
  today <- as.Date("2026-12-16")

  # Without a well-formed base the order is unknown, so a changed registry
  # under a lower revision must not pass as "OK".
  for (base in c("2026-12-15.1", "2026-12-15-2", "15/12/2026")) {
    expect_match(
      rule(TRUE, "2026-12-14", base, today),
      sprintf("main's revision \"%s\" is not a well-formed", base),
      fixed = TRUE
    )
    expect_match(
      rule(FALSE, "2026-12-16", base, today),
      "the ordering can't be checked",
      fixed = TRUE
    )
  }
  # Keeping a malformed main value with the registry untouched still passes.
  expect_null(rule(FALSE, "2026-12-15.1", "2026-12-15.1", today))
})

# In-memory fixtures for registry_revision_check(), the host gate's whole
# decision: the base's contract file as text, the registries as raw bytes.
contract_text <- function(revision) {
  sprintf("findings_registry_revision <- function() {\n  \"%s\"\n}\n", revision)
}
registry_a <- charToRaw("code,severity\nX,error\n")
registry_b <- charToRaw("code,severity\nX,warning\n")

test_that("the host gate refuses a registry edit that keeps main's revision", {
  check <- sitemapr_test_internal("registry_revision_check")
  today <- as.Date("2026-12-16")
  base <- contract_text("2026-12-15")

  # Unchanged registry, same revision: OK.
  ok <- check(base, registry_a, registry_a, "2026-12-15", today)
  expect_identical(ok$status, "ok")
  expect_match(ok$message, "registry unchanged", fixed = TRUE)
  # Changed registry, same revision: refused, in either direction of change,
  # so the base's bytes, not the head's, are what the head is compared to.
  swaps <- list(list(registry_a, registry_b), list(registry_b, registry_a))
  for (pair in swaps) {
    out <- check(base, pair[[1L]], pair[[2L]], "2026-12-15", today)
    expect_identical(out$status, "refused")
    expect_match(
      out$message,
      "docs/findings-registry.csv: the registry changed but the revision is",
      fixed = TRUE
    )
  }
  # Changed registry, advanced revision: OK.
  expect_identical(
    check(base, registry_a, registry_b, "2026-12-15.2", today)$status,
    "ok"
  )
  # The base's revision comes from the base's text: had main already
  # published .2, the same head is refused.
  expect_identical(
    check(
      contract_text("2026-12-15.2"),
      registry_a,
      registry_b,
      "2026-12-15.2",
      today
    )$status,
    "refused"
  )
})

test_that("the host gate compares the registries byte for byte", {
  check <- sitemapr_test_internal("registry_revision_check")
  today <- as.Date("2026-12-16")
  base <- contract_text("2026-12-15")
  crlf <- charToRaw("code,severity\r\nX,error\r\n")

  # A CRLF-only change is a change.
  out <- check(base, registry_a, crlf, "2026-12-15", today)
  expect_identical(out$status, "refused")
  expect_identical(
    check(base, registry_a, crlf, "2026-12-15.2", today)$status,
    "ok"
  )
})

test_that("the host gate refuses a lowered revision, worded for that case", {
  check <- sitemapr_test_internal("registry_revision_check")
  today <- as.Date("2026-12-16")

  out <- check(
    contract_text("2026-12-15.2"),
    registry_a,
    registry_a,
    "2026-12-15",
    today
  )
  expect_identical(out$status, "refused")
  expect_match(
    out$message,
    paste0(
      "findings_registry_revision() in R/contract-version.R: revision ",
      "2026-12-15 is older than main's 2026-12-15.2"
    ),
    fixed = TRUE
  )
  expect_match(out$message, "the revision may not go back", fixed = TRUE)
  expect_no_match(out$message, "a registry change takes", fixed = TRUE)
})

test_that("the host gate reads the base revision from the parse tree", {
  check <- sitemapr_test_internal("registry_revision_check")
  literal <- sitemapr_test_internal("revision_literal")
  today <- as.Date("2026-12-16")

  # No definition: a base from before the revision existed; skip.
  out <- check("x <- 1\n", registry_a, registry_b, "2026-12-15", today)
  expect_identical(out$status, "skip")
  expect_null(literal("x <- 1\n"))
  # A non-literal definition fails closed rather than skipping.
  computed <- "findings_registry_revision <- function() format(Sys.Date())\n"
  expect_error(
    check(computed, registry_a, registry_b, "2026-12-15", today),
    "does not return a literal string",
    fixed = TRUE
  )
  # Defined twice: R keeps the last definition, so the check reads that one.
  twice <- paste0(contract_text("2026-12-14"), contract_text("2026-12-15.2"))
  expect_identical(literal(twice), "2026-12-15.2")
  expect_identical(
    check(twice, registry_a, registry_b, "2026-12-15.2", today)$status,
    "refused"
  )
  # The last definition decides literalness too.
  expect_error(
    literal(paste0(contract_text("2026-12-15"), computed)),
    "does not return a literal string",
    fixed = TRUE
  )
  expect_identical(
    literal(paste0(computed, contract_text("2026-12-15"))),
    "2026-12-15"
  )
})
