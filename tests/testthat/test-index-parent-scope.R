test_that("engine overlays require an index URL to judge child scope", {
  index <- "https://example.com/deep/index.xml"
  children <- c(
    "https://example.com/deep/child.xml",
    "https://other.example.net/deep/child.xml",
    "https://example.com/child.xml"
  )

  for (engine in c("google", "bing", "yandex")) {
    spec <- findings_ruleset_spec(engine, ruleset_context())
    for (unknown in list("", NA_character_, NULL, character())) {
      out <- index_child_scope_findings(unknown, children, index, spec)
      expect_identical(out, empty_index_findings(), label = engine)
    }

    out <- index_child_scope_findings(index, children, index, spec)
    hits <- if (engine == "google") c(2L, 3L) else 2L
    expect_identical(out$code, rep("INDEX_CHILD_OUT_OF_SCOPE", length(hits)))
    expect_identical(
      out$subject_ref,
      index_child_subject_ref(index, hits, children[hits]),
      label = engine
    )
  }
})
