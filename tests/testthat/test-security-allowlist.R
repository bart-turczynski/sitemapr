# Offline tests for the OSS Index allow-list (helper-security.R) and its
# rules A, B and C, with `reported_from`.
#
# Nothing here needs the network or credentials, and no test skips, so the
# local gate runs this file: `.fleet-ci.yml`'s `exclude_tests` does not list
# it, and `allowed_skips` is empty. The credentialed audit of the hard
# dependencies stays in test-security.R, which the gate excludes.
#
# The security-audit job's filter ("security") also matches this file's name,
# so that job runs these tests too, with no skip.

test_that("the OSS Index allow-list is well formed", {
  # No `expect_gt(length(oss_index_allowlist), 0)` here, although this list
  # has rows. The validator's own non-vacuity is proved by the fixture test
  # below, not by the live rows, and rule B in the audit already fails a row
  # that is no longer reported. A length floor would fail the correct response
  # to rule B -- deleting the last row once curl ships a fix -- and would have
  # to be edited out on that day.
  expect_equal(oss_index_allowlist_violations(oss_index_allowlist), character())
})

test_that("the allow-list validator rejects rows that are not decisions", {
  sound <- list(
    id = "CVE-2026-18924",
    package = "curl",
    version_seen = "8.0.0",
    review = as.Date("2026-12-01"),
    reason = paste(
      "A rationale long enough to be an argument rather than a placeholder,",
      "naming the advisory, the exposure assessed and why it is accepted."
    )
  )
  expect_equal(oss_index_allowlist_violations(list(sound)), character())

  broken <- function(field, value) {
    row <- sound
    row[[field]] <- value
    oss_index_allowlist_violations(list(row))
  }

  expect_match(
    broken("id", "GHSA-xxxx"),
    "single CVE identifier",
    fixed = TRUE
  )
  expect_match(broken("package", ""), "single package name", fixed = TRUE)
  expect_match(
    broken("package", NA_character_),
    "single package name",
    fixed = TRUE
  )
  expect_match(
    broken("package", "lib curl"),
    "single package name",
    fixed = TRUE
  )
  expect_match(
    broken("version_seen", "not-a-version"),
    "parseable version",
    fixed = TRUE
  )
  expect_match(
    broken("version_seen", NA_character_),
    "parseable version",
    fixed = TRUE
  )
  expect_match(broken("review", "2026-12-01"), "single Date", fixed = TRUE)
  expect_match(broken("review", as.Date(NA)), "single Date", fixed = TRUE)
  expect_match(
    broken("reason", "unfixable"),
    "too short to be an argument",
    fixed = TRUE
  )

  from <- function(value) broken("reported_from", value)
  expect_equal(from("8.0.0"), character())
  expect_match(from("soon"), "`reported_from` is not a parseable", fixed = TRUE)
  expect_match(
    from(NA_character_),
    "`reported_from` is not a parseable",
    fixed = TRUE
  )
  expect_match(
    from("8.0.1"),
    "`reported_from` is later than `version_seen`",
    fixed = TRUE
  )

  expect_match(
    oss_index_allowlist_violations(list(sound[-5])),
    "missing field(s): reason",
    fixed = TRUE
  )
  expect_match(
    oss_index_allowlist_violations(list(c(sound, list(owner = "me")))),
    "unknown field(s): owner",
    fixed = TRUE
  )
  expect_match(
    oss_index_allowlist_violations(list(sound, sound)),
    "duplicate allow-list row",
    fixed = TRUE
  )
})

test_that("the fixture row is itself well formed", {
  expect_equal(
    oss_index_allowlist_violations(list(oss_index_fixture_row("CVE-2026-1"))),
    character()
  )
})

test_that("rules A and B pass every allow-listed advisory as reported", {
  field <- function(name) {
    vapply(oss_index_allowlist, function(row) row[[name]], character(1))
  }
  found <- data.frame(
    package = field("package"),
    version = field("version_seen"),
    id = field("id")
  )
  expect_equal(
    oss_index_rule_findings(found, oss_index_allowlist),
    list(unexpected = character(), stale = character())
  )
})

test_that("rules A and B report unexpected and stale advisories", {
  rows <- list(
    oss_index_fixture_row("CVE-2026-18924"),
    oss_index_fixture_row("CVE-2026-3783")
  )
  found <- data.frame(
    package = "curl",
    version = "8.1.0",
    id = c("CVE-2026-18924", "CVE-2026-99999")
  )
  findings <- oss_index_rule_findings(found, rows)
  expect_equal(findings$unexpected, "curl CVE-2026-99999")
  expect_equal(findings$stale, "curl CVE-2026-3783")

  # An audit that reported nothing leaves every row stale.
  none <- data.frame(
    package = character(),
    version = character(),
    id = character()
  )
  findings <- oss_index_rule_findings(none, rows)
  expect_equal(findings$unexpected, character())
  expect_equal(
    findings$stale,
    c("curl CVE-2026-18924", "curl CVE-2026-3783")
  )
})

test_that("a row with `reported_from` applies from that version on", {
  every <- oss_index_fixture_row("CVE-2026-18924")
  later <- c(
    oss_index_fixture_row("CVE-2026-87863"),
    list(reported_from = "8.2.0")
  )
  rows <- list(every, later)
  findings <- function(version, ids) {
    audit <- data.frame(package = c("curl", "rurl"), version = c(version, "9"))
    found <- data.frame(
      package = rep("curl", length(ids)),
      version = rep(version, length(ids)),
      id = ids
    )
    oss_index_rule_findings(found, oss_index_rows_at(rows, audit))
  }
  clean <- list(unexpected = character(), stale = character())
  both <- c("CVE-2026-18924", "CVE-2026-87863")

  # Below the boundary the advisory is not reported, and the row is not stale.
  expect_equal(findings("8.1.0", "CVE-2026-18924"), clean)
  # From the boundary on, compared as versions and not as text, it is covered.
  expect_equal(findings("8.2.0", both), clean)
  expect_equal(findings("8.10.0", both), clean)

  # Rule A still holds below the boundary: the row excuses nothing there.
  expect_equal(
    findings("8.1.0", both),
    list(unexpected = "curl CVE-2026-87863", stale = character())
  )
  # Rule B still holds from the boundary on, and for every other row always.
  expect_equal(
    findings("8.2.0", "CVE-2026-18924"),
    list(unexpected = character(), stale = "curl CVE-2026-87863")
  )
  expect_equal(
    findings("8.1.0", character()),
    list(unexpected = character(), stale = "curl CVE-2026-18924")
  )

  # An audit that does not say which curl it read leaves the row in.
  absent <- data.frame(package = "rurl", version = "9")
  unversioned <- data.frame(package = "curl", version = NA_character_)
  expect_equal(oss_index_rows_at(rows, absent), rows)
  expect_equal(oss_index_rows_at(rows, unversioned), rows)
})

test_that("the live rows' `reported_from` split the audit by curl version", {
  # The live rows, not fixtures: helper-security.R's WHICH curl table. A row
  # that loses its `reported_from` fails here, offline, and not only in the
  # credentialed audit at an older curl, as a stale row. Rule B removing a
  # row is a decision this test makes someone record.
  ids <- function(rows) vapply(rows, function(row) row$id, character(1))
  dropped_at <- function(version) {
    audit <- data.frame(package = "curl", version = version)
    kept <- oss_index_rows_at(oss_index_allowlist, audit)
    list(
      kept = length(kept),
      dropped = sort(setdiff(ids(oss_index_allowlist), ids(kept)))
    )
  }

  expect_equal(
    dropped_at("8.1.0"),
    list(kept = 7L, dropped = c("CVE-2026-125700", "CVE-2026-87863"))
  )
  expect_equal(
    dropped_at("8.2.0"),
    list(kept = 8L, dropped = "CVE-2026-125700")
  )
  expect_equal(dropped_at("8.3.0"), list(kept = 9L, dropped = character()))
})

test_that("a row covers its advisory in its own package only", {
  rows <- list(oss_index_fixture_row("CVE-2026-18924"))
  found <- data.frame(
    package = "otherbinding",
    version = "1.0.0",
    id = "CVE-2026-18924"
  )
  findings <- oss_index_rule_findings(found, rows)
  expect_equal(findings$unexpected, "otherbinding CVE-2026-18924")
  expect_equal(findings$stale, "curl CVE-2026-18924")

  # A reported advisory with no package names nothing a row could cover.
  found$package <- NA_character_
  findings <- oss_index_rule_findings(found, rows)
  expect_equal(findings$unexpected, "NA CVE-2026-18924")
  expect_equal(findings$stale, "curl CVE-2026-18924")

  # Not even a row whose package or id is the string "NA".
  literal <- list(
    oss_index_fixture_row("CVE-2026-18924", "NA"),
    oss_index_fixture_row("NA", "curl")
  )
  found <- data.frame(
    package = c(NA, "curl"),
    version = "8.1.0",
    id = c("CVE-2026-18924", NA)
  )
  findings <- oss_index_rule_findings(found, literal)
  expect_equal(findings$unexpected, c("NA CVE-2026-18924", "curl NA"))
  expect_equal(findings$stale, c("NA CVE-2026-18924", "curl NA"))

  # A malformed row covers nothing and is stale as NA.
  malformed <- list(oss_index_fixture_row("CVE-2026-18924", NA_character_))
  findings <- oss_index_rule_findings(found[1, ], malformed)
  expect_equal(findings$unexpected, "NA CVE-2026-18924")
  expect_equal(findings$stale, NA_character_)
})

test_that("one advisory allow-listed for two packages is two decisions", {
  rows <- list(
    oss_index_fixture_row("CVE-2026-18924", "curl"),
    oss_index_fixture_row("CVE-2026-18924", "otherbinding")
  )
  found <- data.frame(
    package = c("curl", "otherbinding"),
    version = "8.1.0",
    id = "CVE-2026-18924"
  )
  expect_equal(oss_index_allowlist_violations(rows), character())
  expect_equal(
    oss_index_rule_findings(found, rows),
    list(unexpected = character(), stale = character())
  )

  expect_match(
    oss_index_allowlist_violations(rows[c(1, 1)]),
    "duplicate allow-list row(s): curl CVE-2026-18924",
    fixed = TRUE
  )
})

test_that("rule C warns on drift and never fails", {
  row <- list(oss_index_fixture_row("CVE-2026-18924"))
  before_review <- as.Date("2026-11-30")
  at <- function(version) {
    data.frame(package = "curl", version = version, id = "CVE-2026-18924")
  }

  expect_silent(oss_index_warn_drift(at("8.1.0"), row, before_review))
  expect_silent(oss_index_warn_drift(at(NA_character_), row, before_review))
  expect_warning(
    oss_index_warn_drift(at("8.2.0"), row, before_review),
    "was written against curl 8.1.0; the audit now reports 8.2.0",
    fixed = TRUE
  )
  expect_warning(
    oss_index_warn_drift(at("8.1.0"), row, as.Date("2026-12-02")),
    "is past its 2026-12-01 review date",
    fixed = TRUE
  )

  # Another package reporting the same advisory at a later version is not
  # drift in this row.
  other <- data.frame(
    package = c("otherbinding", "curl"),
    version = c("9.0.0", "8.1.0"),
    id = "CVE-2026-18924"
  )
  expect_silent(oss_index_warn_drift(other, row, before_review))
})
