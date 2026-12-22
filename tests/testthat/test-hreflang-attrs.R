test_that("link attributes are read exactly and without normalization", {
  link <- structure(
    list(),
    rel = "Alternate",
    hreflang = " en-us ",
    href_extra = "https://example.com/a"
  )
  expect_identical(
    hreflang_link_attrs(link),
    list(rel = "Alternate", hreflang = " en-us ", href = NULL)
  )
})
