# Published cross-port contract identity (ADR-009 §7).
#
# ADR-009 §7 obliges each repo to publish BOTH its schema/ruleset revisions
# and its supported sibling-version ranges. `ruleset_revision()`
# (R/ruleset-context.R) publishes the per-ruleset half. This file publishes the
# rest, which was the outstanding half of the obligation (SITE-xptyuczr).
#
# The SHAPE is not invented here. The two sibling repos already publish a
# `sibling_versions` map and sitemapr was the only one of the three that did
# not:
#
#   robotstxtr        robots_engine_contract_v1()$sibling_versions
#                     (R/engine-contract-v1.R)
#   sitemap-validator SIBLING_VERSIONS
#                     (src/lib/services/robots/engine-contract.ts)
#
# Both are a named character map of package -> comma-separated range
# expression. sitemapr mirrors that shape exactly so a consumer reads all three
# the same way, rather than adding a third dialect to a three-repo contract.
#
# WHAT IS VERSIONED (the shape decision this file settles): one combined
# contract revision, not one per artifact. The findings registry, the contract's
# column set, and the ruleset set do not move independently in practice -- every
# change so far has been a coordinated cross-port event -- so three separately
# advancing revisions would be three chances to disagree. `sitemap_contract()`
# therefore publishes one identity with the per-ruleset map nested inside it.

# The findings-contract schema generation. "1" is the ten pinned legacy columns
# (findings-contract.md "Output tibble columns"); "2" is those plus the ADR-009
# additive ruleset fields. These deliberately mirror the sibling's
# FINDINGS_CONTRACT_VERSION / LEGACY_FINDINGS_CONTRACT_VERSION pair
# (src/lib/models/findings.ts) so the two ports name the same generations rather
# than each numbering its own.
contract_versions <- function() {
  c(current = "2", legacy = "1")
}

# Date-stamped revision of the finding-code registry this build publishes. It
# advances whenever docs/findings-registry.csv changes in a way a consumer can
# observe (a code added, a severity or subject_type changed, a status flipped).
#
# Form: `YYYY-MM-DD`, or `YYYY-MM-DD.N` for the Nth change of one day. A bare
# date is change 1 of its day, so the second change publishes `.2`, the tenth
# `.10` (SITE-hqngpguh: on 2026-12-15 three registries shipped under one bare
# date, and a sibling pinning the string could not tell them apart). The same
# `.N` form as robotstxtr's engine schema revisions, minus its always-on `.1`.
#
# Kept honest twice. `tools/check-findings-registry.R` compares the registry's
# bytes against `findings_registry_digest()` below, so editing the CSV without
# a new digest fails the gate; and `tools/check-registry-revision.R`, a push
# host gate, refuses a CSV that differs from the merge base's while this
# revision does not advance past the base's, and a revision that goes back or
# is dated in the future. Without them the revision would be a string nobody
# is obliged to maintain, which is worse than publishing nothing. Keep it a
# literal string: the host gate reads the base's value from the parse tree.
findings_registry_revision <- function() {
  "2026-12-28.2"
}

# md5 of the registry bytes the revision above describes. Paired with it, never
# read on its own; see `findings_registry_revision()` for why it exists.
findings_registry_digest <- function() {
  "f766f074c907cd58c5331578ed7dbe9b"
}

# TRUE where `revision` has the published form: a real ISO date, optionally
# followed by `.N` with N >= 2 and no leading zero. A bare date is change 1, so
# `.1` would be a second spelling of it and is refused, as are `.0`, `.02`,
# `-2` and a bare trailing dot.
is_registry_revision <- function(revision) {
  ok <- grepl(
    "^[0-9]{4}-[0-9]{2}-[0-9]{2}([.]([2-9]|[1-9][0-9]+))?$",
    revision
  )
  ok[ok] <- !is.na(as.Date(substr(revision[ok], 1L, 10L), "%Y-%m-%d"))
  ok
}

# Orders two well-formed registry revisions: -1, 0 or 1 as `a` is older than,
# equal to or newer than `b`. The date part compares as text (ISO dates sort
# that way); the suffix compares as a NUMBER, a bare date being 1, so `.10`
# follows `.9`.
compare_registry_revisions <- function(a, b) {
  key <- function(r) {
    n <- if (nchar(r) > 10L) as.numeric(substring(r, 12L)) else 1
    list(date = substr(r, 1L, 10L), n = n)
  }
  ka <- key(a)
  kb <- key(b)
  if (ka$date != kb$date) {
    return(if (ka$date < kb$date) -1L else 1L)
  }
  as.integer(sign(ka$n - kb$n))
}

# The push host gate's rule (tools/check-registry-revision.R), kept here as a
# pure function so the package tests can exercise it. Returns NULL when the
# change is acceptable, else the reason it is refused. `registry_changed`:
# whether the registry bytes differ from the merge base's; `today`: the
# gate's date, injected so tests do not depend on the clock.
#
# The rule: keeping main's revision is fine while the registry is untouched.
# Any other revision must be well formed, dated no later than tomorrow (one
# day of slack for time zones), and never older than main's; a changed
# registry must take one strictly newer than main's. Refusing an older one
# even with the registry untouched matters: otherwise a push could lower the
# revision and a later registry edit would only need to beat the lowered
# value, republishing an already-published revision on different bytes.
registry_revision_problem <- function(
  registry_changed,
  head_revision,
  base_revision,
  today = Sys.Date()
) {
  if (!registry_changed && identical(head_revision, base_revision)) {
    return(NULL)
  }
  if (!is_registry_revision(head_revision)) {
    return(sprintf(
      "revision %s is not YYYY-MM-DD or YYYY-MM-DD.N (N >= 2)",
      head_revision
    ))
  }
  if (identical(head_revision, base_revision)) {
    # Reached only with the registry changed: the case SITE-hqngpguh is about.
    return(sprintf(
      "the registry changed but the revision is still main's %s",
      base_revision
    ))
  }
  latest <- as.Date(today) + 1L
  if (as.Date(substr(head_revision, 1L, 10L)) > latest) {
    return(sprintf(
      "revision %s is dated after %s (today, plus a day for time zones)",
      head_revision,
      format(latest)
    ))
  }
  if (!is_registry_revision(base_revision)) {
    return(sprintf(
      paste0(
        "main's revision \"%s\" is not a well-formed registry revision, so ",
        "the ordering can't be checked"
      ),
      base_revision
    ))
  }
  # Two well-formed revisions that compare equal are the same string, which
  # returned above; so here the head is either older or newer.
  if (compare_registry_revisions(head_revision, base_revision) < 0L) {
    return(sprintf(
      "revision %s is older than main's %s; a revision never goes back",
      head_revision,
      base_revision
    ))
  }
  NULL
}

# The literal `findings_registry_revision()` returns in the text of a copy of
# R/contract-version.R, read from the parse tree rather than by running that
# copy's code. Where the file defines it more than once, the LAST top-level
# definition is the one R keeps, so it is the one read. NULL when the copy
# does not define it at all (a base from before the revision existed); an
# error when the kept definition is anything but `function() "<literal>"`,
# since a caller that skipped then would pass a registry edit unchecked.
revision_literal <- function(text) {
  exprs <- as.list(parse(text = text, keep.source = FALSE))
  defs <- Filter(defines_registry_revision, exprs)
  if (length(defs) == 0L) {
    return(NULL)
  }
  literal <- function_literal(defs[[length(defs)]][[3L]])
  if (is.null(literal)) {
    stop(
      "the base's findings_registry_revision() does not return a literal ",
      "string; the registry revision check reads the base's revision from ",
      "the parse tree and needs function() \"YYYY-MM-DD[.N]\"",
      call. = FALSE
    )
  }
  literal
}

defines_registry_revision <- function(e) {
  is.call(e) &&
    length(e) == 3L &&
    (identical(e[[1L]], as.name("<-")) || identical(e[[1L]], as.name("="))) &&
    identical(e[[2L]], as.name("findings_registry_revision"))
}

# The string that the expression `function() "<literal>"` gives, with or without
# braces, or NULL when `rhs` is anything else.
function_literal <- function(rhs) {
  if (!is.call(rhs) || !identical(rhs[[1L]], as.name("function"))) {
    return(NULL)
  }
  body <- unbraced(rhs[[3L]])
  if (is.character(body) && length(body) == 1L && !is.na(body)) body
}

# `expr`, without braces when they hold one expression.
unbraced <- function(expr) {
  single <- is.call(expr) &&
    identical(expr[[1L]], as.name("{")) &&
    length(expr) == 2L
  if (single) expr[[2L]] else expr
}

# The whole decision of the push host gate (tools/check-registry-revision.R),
# on in-memory inputs, so the package tests run it without git or tools/.
# `base_contract`: the text of the merge base's R/contract-version.R;
# `base_registry`, `head_registry`: the base's and the pushed commit's
# docs/findings-registry.csv as raw bytes (compared byte for byte, so a
# CRLF-only change counts; no digest is involved); `head_revision`: the pushed
# commit's `findings_registry_revision()`; `today`: the gate's date.
#
# Returns a list: `status` is "ok", "skip" (the base predates the revision,
# so there is nothing to compare against) or "refused", and `message` is the
# line to print. A base whose revision is not a literal string is an error.
registry_revision_check <- function(
  base_contract,
  base_registry,
  head_registry,
  head_revision,
  today = Sys.Date()
) {
  base_revision <- revision_literal(base_contract)
  if (is.null(base_revision)) {
    return(list(
      status = "skip",
      message = "the base defines no findings_registry_revision()"
    ))
  }
  registry_changed <- !identical(head_registry, base_registry)
  problem <- registry_revision_problem(
    registry_changed,
    head_revision,
    base_revision,
    today
  )
  if (is.null(problem)) {
    return(list(
      status = "ok",
      message = sprintf(
        "registry revision OK (%s; main has %s; registry %s)",
        head_revision,
        base_revision,
        if (registry_changed) "changed" else "unchanged"
      )
    ))
  }
  rule <- if (registry_changed) {
    paste0(
      "docs/findings-registry.csv: %s. The rule, in ",
      "findings_registry_revision() in R/contract-version.R: a registry ",
      "change takes a revision newer than main's %s; no revision goes back ",
      "or is dated after tomorrow. Newer means a later date, or the same ",
      "date with a higher .N (a bare date is .1, so the next is .2)."
    )
  } else {
    paste0(
      "findings_registry_revision() in R/contract-version.R: %s. The ",
      "registry is unchanged, so main's %s may stay as it is; the revision ",
      "may not go back, be malformed or be dated after tomorrow."
    )
  }
  list(
    status = "refused",
    message = sprintf(rule, problem, base_revision)
  )
}

# Supported sibling-version ranges (ADR-009 §7). Ranges this build is KNOWN to
# work against, established by the integration actually exercised here -- not a
# guess at future compatibility:
#
#   sitemap-validator  the cross-port join is against its 1.x findings contract
#                      (FINDINGS_CONTRACT_VERSION "2"), so the range is its 1.x
#                      line. A 2.0.0 would be a contract generation sitemapr has
#                      not seen.
#   robotstxtr         sitemapr pins the engine contract
#                      "robotstxtr.engine-aware/v1", gates on
#                      `matcher_capability` (R/robots-validate.R) and calls
#                      robots_resolve_matcher_profile_v1(), first exported in
#                      0.3.0 (SITE-bthekpqx). It passes `safety_level` and
#                      `fetch_allow_ranges`, which 0.3.1 does not take (seor
#                      ADR 0016 §2). The code that becomes 0.4.0 is the one
#                      exercised here; a 0.5.0 would be unseen.
#
# Reciprocal by construction: both siblings declare sitemapr at
# ">= 0.0.0.9000, < 0.1.0", which this build's DESCRIPTION Version satisfies.
contract_sibling_versions <- function() {
  c(
    "sitemap-validator" = ">= 1.0.0, < 2.0.0",
    "robotstxtr" = ">= 0.3.1.9000, < 0.5.0"
  )
}

#' Published cross-port contract of this sitemapr build
#'
#' Returns what a program that reads sitemapr's findings can pin itself to:
#' which generation of the findings table this version writes, which revision of
#' the registry of finding codes it has, the revision of each ruleset, and the
#' versions of related packages that it is known to work with.
#'
#' The `sibling_versions` map has the same shape as robotstxtr's
#' `robots_engine_contract_v1()$sibling_versions` and `sitemap-validator`'s
#' `SIBLING_VERSIONS`, so all three repos in the contract publish their ranges
#' identically.
#'
#' @return A named list:
#'   \describe{
#'     \item{`contract_id`}{Length-1 character. Stable identifier for the
#'       findings-contract generation, e.g. `"sitemapr.findings/v2"`.}
#'     \item{`contract_version`}{Length-1 character. The generation number.}
#'     \item{`legacy_contract_version`}{Length-1 character. The older generation
#'       still accepted by consumers.}
#'     \item{`registry_revision`}{Length-1 character. Date-stamped revision of
#'       `findings-registry.csv`: `"YYYY-MM-DD"`, or `"YYYY-MM-DD.N"` for the
#'       Nth change of one day (a bare date is the first). Compare the suffix
#'       as a number: `.10` is newer than `.9`.}
#'     \item{`ruleset_revisions`}{Named character. Per-ruleset revisions; the
#'       same values [ruleset_revision()] returns one at a time.}
#'     \item{`sibling_versions`}{Named character. Supported version range per
#'       sibling package.}
#'   }
#' @seealso [ruleset_revision()] for a single ruleset's revision.
#' @export
#' @examples
#' sitemap_contract()$sibling_versions
sitemap_contract <- function() {
  vers <- contract_versions()
  list(
    contract_id = paste0("sitemapr.findings/v", vers[["current"]]),
    contract_version = vers[["current"]],
    legacy_contract_version = vers[["legacy"]],
    registry_revision = findings_registry_revision(),
    ruleset_revisions = ruleset_revisions(),
    sibling_versions = contract_sibling_versions()
  )
}
