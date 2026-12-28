# The package's own lookups (R/matching.R). On R 4.1.0 those of base R take a
# missing value and the text "NA" for one where a text that is not ASCII is
# there too (#167). Later versions of R use their own.

skip_on_cran()

mt_text <- c("NA", NA, "\u00e9", "a", "NA", NA)

test_that("a missing value and the text \"NA\" are looked up apart", {
  expect_identical(text_match(mt_text, mt_text), c(1L, 2L, 3L, 4L, 1L, 2L))
  expect_identical(text_match(NA_character_, c("NA", "\u00e9")), NA_integer_)
  expect_identical(text_match("NA", c(NA, "\u00e9")), NA_integer_)
  expect_identical(text_match(c("NA", NA), mt_text[-1L], 0L), c(4L, 1L))
  # A column without any value is no text.
  expect_identical(text_match(c(NA, NA), c("NA", "\u00e9")), c(NA_integer_, NA))
  expect_identical(text_match(mt_text, NA), c(NA, 1L, NA, NA, NA, 1L))
  expect_identical(
    text_match(mt_text, mt_text, incomparables = NA),
    c(1L, NA, 3L, 4L, 1L, NA)
  )
  # factor() has the fault itself on R 4.1.0.
  groups <- structure(
    c(1:4, 1:2),
    levels = mt_text[1:4],
    class = "factor"
  )
  expect_identical(text_match(groups, groups), c(1:4, 1:2))
})

test_that("sets of text keep the two apart too", {
  expect_identical(
    text_in(mt_text, c("NA", "\u00e9")),
    text_in(mt_text, mt_text[c(1, 3)])
  )
  expect_identical(
    text_in(mt_text, c("NA", "\u00e9")),
    c(TRUE, FALSE, TRUE, FALSE, TRUE, FALSE)
  )
  expect_identical(text_setdiff(mt_text, c("NA", "\u00e9")), c(NA, "a"))
  expect_identical(
    text_intersect(mt_text, c(NA, "\u00e9", "b")),
    c(NA, "\u00e9")
  )
  expect_true(text_setequal(mt_text, unique(mt_text)))
  expect_false(text_setequal(c("NA", "\u00e9"), c("NA", NA, "\u00e9")))
})

test_that("other values are looked up as base R does", {
  numbers <- c(3, NA, NaN, 1)
  expect_identical(text_match(numbers, numbers), base::match(numbers, numbers))
  expect_identical(text_match(1:3, c(2, 9), 0L), c(0L, 1L, 0L))
  expect_identical(text_match(list(1, "a"), list("a")), c(NA, 1L))
  expect_identical(text_setdiff(1:4, 2:3), base::setdiff(1:4, 2:3))
  expect_identical(text_intersect(1:4, 3:9), base::intersect(1:4, 3:9))
  expect_identical(text_match(character(0), "a"), integer(0))
  expect_true(text_setequal(NULL, character(0)))
})

test_that("the package uses base R's lookups where they are exact", {
  package <- asNamespace("sitemapr")
  own <- c("match", "%in%", "setdiff", "intersect", "setequal")
  there <- vapply(own, exists, NA, envir = package, inherits = FALSE)
  expect_identical(unname(there), rep(!base_match_is_exact(), 5L))
  expect_identical(base_match_is_exact(), getRversion() != "4.1.0")
})

mt_write <- function(..., file, more = "") {
  open <- "<urlset xmlns=\"http://www.sitemaps.org/schemas/sitemap/0.9\""
  text <- enc2utf8(paste0(open, more, ">", ..., "</urlset>"))
  writeBin(charToRaw(text), file)
}

test_that("a comparison of audits names the address that was lost", {
  file <- withr::local_tempfile(fileext = ".xml")
  audit <- function(...) {
    mt_write(..., file = file)
    suppressWarnings(audit_sitemap(file, offline = TRUE, coverage = TRUE))
  }
  named <- "<url><loc>NA</loc></url>"
  other <- "<url><loc>\u00e9</loc></url>"
  old <- audit(named, "<url></url>", other)
  new <- audit(named, other)
  missing <- compare_sitemap_audits(old, new, coverage = TRUE)$missing_urls
  expect_identical(missing$loc, NA_character_)
  expect_equal(c(missing$old_count, missing$new_count), c(1, 0))
})

test_that("a link without hreflang is not taken for one with \"NA\"", {
  link <- function(href, lang = NULL) {
    sprintf(
      "<xhtml:link rel=\"alternate\"%s href=\"%s\"/>",
      if (is.null(lang)) "" else sprintf(" hreflang=\"%s\"", lang),
      href
    )
  }
  findings <- function(...) {
    file <- withr::local_tempfile(fileext = ".xml")
    mt_write(
      "<url><loc>https://a.test/</loc>",
      ...,
      "</url>",
      file = file,
      more = " xmlns:xhtml=\"http://www.w3.org/1999/xhtml\""
    )
    suppressWarnings(validate_sitemap(file, offline = TRUE))
  }
  one <- findings(
    link("https://a.test/1", "NA"),
    link("https://a.test/2"),
    link("https://a.test/3", "\u00e9")
  )
  invalid <- one[one$code == "HREFLANG_FORMAT_INVALID", ]
  # Nauruan is a language.
  expect_identical(nrow(invalid), 1L)
  expect_false("HREFLANG_DUPLICATE" %in% one$code)
  two <- findings(
    link("NA", "en"),
    link("NA", "de"),
    link("\u00e9", "fr"),
    link("\u00e9", "it")
  )
  conflict <- two[two$code == "HREFLANG_INCONSISTENT_LANGUAGE", ]
  expect_identical(nrow(conflict), 2L)
})
