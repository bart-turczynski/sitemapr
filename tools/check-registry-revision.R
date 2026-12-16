#!/usr/bin/env Rscript

# Registry-revision guard (a fleet-ci host gate, .fleet-ci.yml `host_gates`).
#
# `sitemap_contract()$registry_revision` is what a sibling port pins against
# (ADR-009 §7), so every registry change has to publish a revision of its own.
# tools/check-findings-registry.R pairs the registry with a digest, but it runs
# in the container on an export with no history, so it cannot see main: on
# 2026-12-15 three registries shipped under one revision, each with a fresh
# digest, and that guard passed all three (SITE-hqngpguh).
#
# This one runs on the host, in a worktree of the pushed commit, where the gate
# sets FLEET_GATE_BASE to the commit's merge base with main. It refuses a push
# whose docs/findings-registry.csv differs from the base's (byte for byte)
# while `findings_registry_revision()` does not advance past the base's, and a
# revision that goes back or is dated after tomorrow. The rule itself is
# `registry_revision_problem()` in R/contract-version.R, where the package
# tests exercise it. The base is only as fresh as the local origin/main: two
# branches cut from one main can each pass with the same `.2`, and only the
# second one's gate against a fetched origin/main refuses it.
#
# It skips, with a notice, when it is given no base (`gate full` without
# --base, or no origin/main to take a merge base with) or the base predates
# the published revision; the digest guard still holds then. A base whose
# revision is not a literal string fails: this check reads it from the parse
# tree. Run from the package root, e.g. by hand:
#   FLEET_GATE_BASE=origin/main Rscript tools/check-registry-revision.R

registry_path <- "docs/findings-registry.csv"
contract_path <- "R/contract-version.R"

skip <- function(why) {
  cat(sprintf("registry revision check skipped: %s\n", why))
  quit(save = "no", status = 0L)
}

base <- Sys.getenv("FLEET_GATE_BASE")
if (!nzchar(base)) {
  skip(paste0(
    "this run was given no base (FLEET_GATE_BASE is empty: `gate full` ",
    "without --base, or no origin/main to take a merge base with)"
  ))
}

# The base's copy of `path` as raw bytes, or NULL when the base lacks it.
# `git cat-file blob` writes the blob unconverted, so a CRLF change counts.
base_blob <- function(path) {
  spec <- paste0(base, ":", path)
  if (system2("git", c("cat-file", "-e", spec), stderr = FALSE) != 0L) {
    return(NULL)
  }
  tmp <- tempfile()
  on.exit(unlink(tmp))
  status <- system2("git", c("cat-file", "blob", spec), stdout = tmp)
  if (status != 0L) {
    stop(sprintf("git cat-file blob %s failed", spec), call. = FALSE)
  }
  readBin(tmp, "raw", file.size(tmp))
}

# The literal `findings_registry_revision()` returns in a copy of
# R/contract-version.R, read from the parse tree rather than by running the
# base's code. NULL when that copy does not define the function at all (a
# base from before the revision existed); an error when it defines it some
# other way than `function() "<literal>"`, since skipping then would pass a
# registry edit unchecked.
revision_literal <- function(lines) {
  assign_ops <- list(as.name("<-"), as.name("="))
  for (e in parse(text = lines, keep.source = FALSE)) {
    if (
      !is.call(e) ||
        length(e) != 3L ||
        !any(vapply(assign_ops, identical, logical(1L), e[[1L]])) ||
        !identical(e[[2L]], as.name("findings_registry_revision"))
    ) {
      next
    }
    rhs <- e[[3L]]
    body <- NULL
    if (is.call(rhs) && identical(rhs[[1L]], as.name("function"))) {
      body <- rhs[[3L]]
      if (
        is.call(body) &&
          identical(body[[1L]], as.name("{")) &&
          length(body) == 2L
      ) {
        body <- body[[2L]]
      }
    }
    if (is.character(body) && length(body) == 1L && !is.na(body)) {
      return(body)
    }
    stop(
      sprintf(
        paste0(
          "the base's findings_registry_revision() in %s does not return a ",
          "literal string; this check reads the base's revision from the ",
          "parse tree and needs function() \"YYYY-MM-DD[.N]\""
        ),
        contract_path
      ),
      call. = FALSE
    )
  }
  NULL
}

verify <- c("rev-parse", "--verify", "--quiet", paste0(base, "^{commit}"))
if (system2("git", verify, stdout = FALSE) != 0L) {
  stop(sprintf("FLEET_GATE_BASE %s is not a commit", base), call. = FALSE)
}

base_registry <- base_blob(registry_path)
base_contract <- base_blob(contract_path)
if (is.null(base_registry) || is.null(base_contract)) {
  skip(sprintf(
    "the base %s has no %s or %s",
    base,
    registry_path,
    contract_path
  ))
}
base_text <- rawToChar(base_contract)
Encoding(base_text) <- "UTF-8"
base_revision <- revision_literal(base_text)
if (is.null(base_revision)) {
  skip(sprintf(
    "the base %s defines no findings_registry_revision()",
    base
  ))
}

head_env <- new.env()
sys.source(contract_path, envir = head_env)
head_revision <- head_env$findings_registry_revision()
registry_changed <- !identical(
  readBin(registry_path, "raw", file.size(registry_path)),
  base_registry
)

problem <- head_env$registry_revision_problem(
  registry_changed,
  head_revision,
  base_revision,
  Sys.Date()
)
if (!is.null(problem)) {
  stop(
    sprintf(
      paste0(
        "%s: %s. The rule, in findings_registry_revision() in %s: a ",
        "registry change takes a revision newer than main's %s; no revision ",
        "goes back or is dated after tomorrow. Newer means a later date, or ",
        "the same date with a higher .N (a bare date is .1, so the next is ",
        ".2)."
      ),
      registry_path,
      problem,
      contract_path,
      base_revision
    ),
    call. = FALSE
  )
}

cat(sprintf(
  "registry revision OK (%s; main has %s; registry %s)\n",
  head_revision,
  base_revision,
  if (registry_changed) "changed" else "unchanged"
))
