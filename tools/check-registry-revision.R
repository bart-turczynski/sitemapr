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
# while `findings_registry_revision()` does not advance past the base's. The
# rule itself is `registry_revision_problem()` in R/contract-version.R, where
# the package tests exercise it.
#
# It skips, with a notice, when there is no base to compare with (an empty
# FLEET_GATE_BASE) or the base predates the published revision; the digest
# guard still holds then. Run from the package root, e.g. by hand:
#   FLEET_GATE_BASE=origin/main Rscript tools/check-registry-revision.R

registry_path <- "docs/findings-registry.csv"
contract_path <- "R/contract-version.R"

skip <- function(why) {
  cat(sprintf("registry revision check skipped: %s\n", why))
  quit(save = "no", status = 0L)
}

base <- Sys.getenv("FLEET_GATE_BASE")
if (!nzchar(base)) {
  skip("FLEET_GATE_BASE is empty (no merge base with main)")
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
# base's code. NULL when that copy defines no such literal.
revision_literal <- function(lines) {
  for (e in parse(text = lines, keep.source = FALSE)) {
    if (
      is.call(e) &&
        identical(e[[1L]], as.name("<-")) &&
        identical(e[[2L]], as.name("findings_registry_revision"))
    ) {
      body <- e[[3L]][[3L]]
      if (is.call(body) && identical(body[[1L]], as.name("{"))) {
        body <- body[[length(body)]]
      }
      if (is.character(body) && length(body) == 1L) {
        return(body)
      }
    }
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
  skip(sprintf("the base %s publishes no registry revision", base))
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
  base_revision
)
if (!is.null(problem)) {
  stop(
    sprintf(
      paste0(
        "%s: %s. Advance findings_registry_revision() in %s: today's date, ",
        "or today's date plus .N (the Nth change today) when main already ",
        "holds today's."
      ),
      registry_path,
      problem,
      contract_path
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
