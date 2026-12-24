# The findings builder every producer uses (R/findings-build.R).

test_that("a builder call gives one row per element, scalars recycled", {
  out <- build_findings(
    layer = "protocol",
    code = "A",
    severity = c("info", "error"),
    subject_type = "entry",
    subject_ref = c("#entry:1", "#entry:2"),
    message = c("one", "two"),
    excerpt = c("x", NA)
  )
  expect_s3_class(out, "tbl_df")
  expect_named(out, names(empty_findings()))
  expect_identical(out$code, c("A", "A"))
  expect_identical(out$severity, c("info", "error"))
  expect_identical(out$is_strict_only, c(FALSE, FALSE))
  expect_identical(
    out$evidence,
    list(
      list(excerpt = "x", line = NA_integer_, column = NA_integer_),
      list(excerpt = NA_character_, line = NA_integer_, column = NA_integer_)
    )
  )
})

test_that("an empty argument gives no rows, a wrong length is an error", {
  build <- function(message, excerpt = NA_character_) {
    build_findings(
      layer = "protocol",
      code = "A",
      severity = "info",
      subject_type = "document",
      subject_ref = NULL,
      message = message,
      excerpt = excerpt
    )
  }
  expect_identical(build(character(0)), empty_findings())
  expect_identical(build("m", character(0)), empty_findings())
  expect_identical(build("m")$subject_ref, NA_character_)
  expect_error(build(c("a", "b", "c"), c("x", "y")), "one per finding")
})

test_that("the excerpt is cut to its cap", {
  cells <- finding_evidence(c(strrep("a", 501L), "b"), line = 1:2)
  expect_identical(nchar(cells[[1L]]$excerpt), 500L)
  expect_identical(cells[[2L]]$excerpt, "b")
  expect_identical(cells[[2L]]$line, 2L)
  expect_identical(
    nchar(finding_evidence(strrep("a", 501L), excerpt_max = 200L)[[1L]][[1L]]),
    200L
  )
})

test_that("binding keeps the order and pads the optional columns", {
  plain <- document_findings("A", "info", "https://e.com/", "m")
  page <- page_finding(
    "P",
    "warning",
    "https://e.com/",
    "https://e.com/p",
    "m",
    excerpt = "x",
    context = list(k = 1L)
  )
  out <- bind_findings(list(plain, NULL, empty_findings(), page))
  expect_s3_class(out, "tbl_df")
  expect_identical(out$code, c("A", "P"))
  expect_identical(out$context, list(NULL, list(k = 1L)))
  expect_identical(out$provenance, c(NA_character_, NA_character_))
  expect_identical(bind_findings(list()), empty_findings())
  expect_identical(bind_findings(list(NULL, plain)), plain)
})

test_that("rules scanned one by one are joined in document order", {
  rule <- function(code, i) {
    findings_at(i, entry_findings(code, "info", NA, i, NA_character_, "m"))
  }
  out <- bind_findings_at(list(
    rule("A", c(2L, 3L)),
    rule("B", c(1L, 2L)),
    rule("C", integer(0))
  ))
  expect_identical(bind_findings_at(list()), empty_findings())
  expect_identical(out$code, c("B", "A", "B", "A"))
  expect_identical(
    out$subject_ref,
    c("#entry:1", "#entry:2", "#entry:2", "#entry:3")
  )
})

test_that("rows without the extension columns give no findings", {
  rows <- sitemap_rows(loc = "https://e.com/a")
  rows[c("alternates", "video", "news", "images")] <- NULL
  expect_identical(validate_hreflang(rows, "b"), empty_findings())
  expect_identical(
    validate_extensions(rows, "b", protocol_limits()),
    empty_findings()
  )
})
