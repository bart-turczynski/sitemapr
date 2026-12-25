test_that("relative children fail URL validation without a scope warning", {
  index <- "https://example.com/maps/index.xml"
  locs <- c(
    "child.xml",
    "sub/child.xml",
    "../child.xml",
    "/child.xml",
    "//other.com/child.xml",
    "https://other.com/maps/child.xml",
    "https://example.com/maps/child.xml"
  )
  children <- tibble::tibble(loc = locs)

  for (engine in c("google", "bing", "yandex")) {
    specs <- ruleset_specs(engine)
    protocol <- validate_index_locs(children, index, specs)
    bad <- protocol$code == "PROTOCOL_URL_NOT_ABSOLUTE"
    expect_identical(
      protocol$subject_ref[bad],
      index_child_subject_ref(index, 1:5, locs[1:5])
    )

    scope <- index_child_scope_findings(index, locs, index, specs[[engine]])
    expect_identical(scope$code, "INDEX_CHILD_OUT_OF_SCOPE")
    expect_identical(
      scope$subject_ref,
      index_child_subject_ref(index, 6L, locs[6L])
    )
  }
})
