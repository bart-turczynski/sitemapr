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
# revision that goes back or is dated after tomorrow. The decision itself is
# `registry_revision_check()` in R/contract-version.R, where the package tests
# exercise it on in-memory inputs; this script only reads the blobs from git
# and turns the verdict into an exit code. The base is only as fresh as the
# local origin/main: two branches cut from one main can each pass with the
# same `.2`, and only the second one's gate against a fetched origin/main
# refuses it.
#
# It skips, with a notice, when it is given no base (`gate full` without
# --base, or no origin/main to take a merge base with) or the base predates
# the published revision; the digest guard still holds then. A base whose
# revision is not a literal string fails: the check reads it from the parse
# tree. Run from the package root, e.g. by hand:
#   FLEET_GATE_BASE=origin/main Rscript tools/check-registry-revision.R

registry_path <- "docs/findings-registry.csv"
contract_path <- "R/contract-version.R"

skip <- function(why) {
  cat(sprintf("registry revision check skipped: %s\n", why))
  quit(save = "no", status = 0L)
}

if (!file.exists("DESCRIPTION") || !file.exists(contract_path)) {
  stop(
    sprintf(
      paste0(
        "run tools/check-registry-revision.R from the package root (no ",
        "DESCRIPTION or %s in %s)"
      ),
      contract_path,
      getwd()
    ),
    call. = FALSE
  )
}

base <- Sys.getenv("FLEET_GATE_BASE")
if (!nzchar(base)) {
  skip(paste0(
    "this run was given no base (FLEET_GATE_BASE is empty: `gate full` ",
    "without --base, or no origin/main to take a merge base with)"
  ))
}

verify <- c("rev-parse", "--verify", "--quiet", paste0(base, "^{commit}"))
if (system2("git", verify, stdout = FALSE) != 0L) {
  stop(sprintf("FLEET_GATE_BASE %s is not a commit", base), call. = FALSE)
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

head_env <- new.env()
sys.source(contract_path, envir = head_env)
verdict <- head_env$registry_revision_check(
  base_contract = base_text,
  base_registry = base_registry,
  head_registry = readBin(registry_path, "raw", file.size(registry_path)),
  head_revision = head_env$findings_registry_revision(),
  today = Sys.Date()
)

switch(
  verdict$status,
  ok = cat(verdict$message, "\n", sep = ""),
  skip = skip(sprintf("%s (base %s)", verdict$message, base)),
  stop(verdict$message, call. = FALSE)
)
