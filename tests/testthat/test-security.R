# OSS Index dependency vulnerability audit (Sonatype Guide).
#
# `guide_audit_description()` (helper-guide.R) resolves the installed
# DESCRIPTION and audits sitemapr's hard dependencies against Sonatype Guide's
# OSS Index compatibility endpoint. Until SEOR-xrxmvpnd this file called
# oysteR::audit_description(), whose CRAN release (0.1.4) is fixed to the OSS
# Index endpoint Sonatype shuts down on 2026-12-31; the helper builds the same
# set of components. It is a network test that requires the credentials
# OSSINDEX_USER / OSSINDEX_TOKEN (a Guide personal access token): the API
# rejects unauthenticated requests with HTTP 401. In CI they are GitLab CI/CD
# variables of the project (design/ci.md); on a developer's machine, whatever
# the environment or `~/.Renviron` sets.
#
# Scope: hard dependencies only -- `Depends` + `Imports`, never `Suggests`.
#
# The audit once ran through `oysteR::expect_secure()`, which audits
# `Suggests` as well, and that drags in the recursive dependency trees of the
# dev tooling -- including oysteR's own. A vulnerability in the auditor is not
# a vulnerability in what sitemapr makes users install, and a package's
# security posture is the latter. Measured 2026-09-10: `Depends` + `Imports`
# audits 34 packages, the Suggests-inclusive scope 86. So the audit passes
# the narrower `fields`, and names the CRAN mirror whose metadata expands the
# closure (`repos`).
#
# The allow-list and rules A/B/C live in helper-security.R, next to the data
# they govern. Read that file before adding a row.
#
# WHERE THIS RUNS, AND WHY THE PRECONDITIONS ARE NOT ALWAYS SKIPS.
#
# Everywhere ordinary a missing precondition is a skip: CRAN, offline, no
# curl or jsonlite, no credentials. A developer without OSS Index credentials
# is not a security regression.
#
# The live audit has one automated run: the `security-audit` job of fleet-ci's
# template (pinned in .gitlab-ci.yml), in the weekly `deep-check` schedule and
# in release pipelines. It is in a later stage than the check legs, so a
# pipeline where one of those fails skips it, and that week nothing is
# audited. The template's other jobs that run this suite drop the credentials
# first, so the audit skips there. The local gate leaves this file, which
# holds only the audit, out (`exclude_tests` in .fleet-ci.yml). It runs the
# offline allow-list tests, which live in test-security-allowlist.R. By hand,
# `testthat::test_local()` runs the audit when the credentials are set: it
# sets NOT_CRAN=true, which `skip_on_cran()` below needs.
#
# A job that exists to run this audit is different. There a skip is a lie: the
# job reports success and nothing has been audited, the failure `PUNY-rsxtbbln`
# records in punycoder. So `security-audit` sets OSSINDEX_AUDIT_REQUIRED=true,
# and under it every precondition below is a hard failure with a message naming
# what is missing (SEOR-fftbjnpl, ported from seor).

test_that("hard dependencies report only allow-listed OSS Index advisories", {
  # The dedicated, credentialed audit job. A precondition it cannot meet is a
  # failure there, never a skip -- see the header.
  required <- identical(Sys.getenv("OSSINDEX_AUDIT_REQUIRED"), "true")
  no_credentials <- Sys.getenv("OSSINDEX_USER") == "" ||
    Sys.getenv("OSSINDEX_TOKEN") == ""

  client <- c("curl", "jsonlite")

  if (required) {
    missing <- client[!vapply(client, requireNamespace, NA, quietly = TRUE)]
    if (length(missing) > 0) {
      stop(
        "OSSINDEX_AUDIT_REQUIRED is set but the audit client's packages ",
        "are not installed (",
        toString(missing),
        "), so this job cannot ",
        "audit anything. Install them or unset the flag; do not let the job ",
        "report success."
      )
    }
    if (no_credentials) {
      stop(
        "OSSINDEX_AUDIT_REQUIRED is set but OSSINDEX_USER / OSSINDEX_TOKEN ",
        "are absent, so Sonatype Guide would reject every request with HTTP ",
        "401 and this job would report success having audited nothing. Set ",
        "both in the environment that sets the flag (for a GitLab job, as ",
        "CI/CD variables under project Settings > CI/CD > Variables)."
      )
    }
    # Deliberately no skip_if_offline() on this path: a network the job cannot
    # reach is the same vacuous green as a credential it does not have, so let
    # the audit attempt the call and fail on the transport error.
  } else {
    skip_on_cran()
    for (package in client) {
      skip_if_not_installed(package)
    }
    skip_if_offline()
    skip_if(
      no_credentials,
      "OSS Index credentials (OSSINDEX_USER / OSSINDEX_TOKEN) not set"
    )
  }

  audit <- guide_audit_description(
    dirname(system.file("DESCRIPTION", package = "sitemapr")),
    fields = c("Depends", "Imports"),
    repos = c(CRAN = "https://cran.rstudio.com")
  )
  found <- oss_index_reported(audit)
  findings <- oss_index_rule_findings(
    found,
    oss_index_rows_at(oss_index_allowlist, audit)
  )

  # An audit that resolved nothing is not a clean audit. Without this an empty
  # result satisfies rule A vacuously -- the same green-on-nothing failure the
  # credential guard above exists to stop. Rule B catches it too, but only
  # while this allow-list has rows; this does not depend on that.
  expect_gt(nrow(audit), 0)

  # Rule A -- an advisory reported and not allow-listed.
  expect_equal(findings$unexpected, character())

  # Rule B -- an allow-listed advisory no longer reported. The list may not
  # over-permit, so a row that has outlived its justification fails here. A
  # row whose `reported_from` is later than the audited version is not in
  # force, so it is neither stale here nor an excuse under rule A.
  expect_equal(findings$stale, character())

  # Rule C -- drift warns, never fails. See helper-security.R.
  oss_index_warn_drift(found, oss_index_allowlist)
})
