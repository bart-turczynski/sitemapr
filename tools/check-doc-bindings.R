#!/usr/bin/env Rscript

# Docs binding check of test-engine-conformance.R, run in the source tree by
# the gate's docs tier and full tier (.fleet-ci.yml, docs_gates).
#
# The test binds the per-engine rules to the headings of docs/sitemap-spec.md
# and the URLs of docs/references.md. R CMD check runs it without docs/, so
# there it checks nothing. This script runs the test file's own check,
# expect_doc_bindings(), against docs/.
#
# The docs tier installs no dependencies, so sitemapr can't be loaded here.
# Only the test file's top-level assignments are evaluated, never its
# test_that() blocks. The test asserts that format_evidence and
# scope_evidence hold every URL its rows cite.

path <- file.path("tests", "testthat", "test-engine-conformance.R")
if (!file.exists(path)) {
  stop(path, " not found (run from the package root).", call. = FALSE)
}

suppressPackageStartupMessages(library(testthat))
conf <- new.env(parent = globalenv())
for (expr in parse(path, encoding = "UTF-8")) {
  if (is.call(expr) && identical(expr[[1L]], as.name("<-"))) {
    eval(expr, conf)
  }
}

evidence <- unique(c(conf$format_evidence, conf$scope_evidence))
if (!length(evidence)) {
  stop("no evidence URL found in ", path, call. = FALSE)
}
# An error here is the failure: it names each missing heading and URL.
checked <- conf$expect_doc_bindings(data.frame(evidence = evidence), ".")
if (!isTRUE(checked)) {
  stop("docs/ is absent, so nothing was checked.", call. = FALSE)
}
cat("check-doc-bindings: PASS:", length(evidence), "URLs and the headings\n")
