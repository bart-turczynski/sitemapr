# The options that no argument stands for (?sitemapr-options, #158).

skip_on_cran()

option_names <- c(
  "sitemapr.max_url_count",
  "sitemapr.max_uncompressed_bytes",
  "sitemapr.lastmod_identical_ratio",
  "sitemapr.max_images_per_url",
  "sitemapr.max_news_per_file",
  "sitemapr.max_video_tags",
  "sitemapr.max_decompressed",
  "sitemapr.archive.max_bytes",
  "sitemapr.archive.max_files",
  "sitemapr.archive.max_decompressed"
)

test_that("a bad option is an error before anything is read", {
  seen <- op_serve(list("s.xml" = op_urlset("a")))
  url <- op_url("s.xml")
  calls <- list(
    read_sitemap,
    validate_sitemap,
    audit_sitemap,
    probe_url,
    function(x) discover_sitemaps(x, from = "sitemap")
  )
  for (name in option_names) {
    for (bad in list("many", -1, NA_real_, c(1, 2))) {
      withr::with_options(stats::setNames(list(bad), name), {
        for (call in calls) {
          cnd <- rlang::catch_cnd(call(url), "error")
          expect_s3_class(cnd, "sitemapr_invalid_limits")
          expect_match(conditionMessage(cnd), name, fixed = TRUE)
        }
      })
    }
  }
  expect_length(seen$urls, 0L)
})

test_that("Inf lifts each of these limits", {
  all <- stats::setNames(rep(list(Inf), length(option_names)), option_names)
  withr::local_options(all)
  path <- op_file(op_urlset("a", "b"))
  withr::local_options(sitemapr.max_url_count = 1)
  expect_in("PROTOCOL_URL_COUNT_EXCEEDED", validate_sitemap(path)$code)
  withr::local_options(sitemapr.max_url_count = Inf)
  found <- expect_no_warning(validate_sitemap(path))
  expect_no_match(found$code, "PROTOCOL_URL_COUNT_EXCEEDED")
  expect_true(all(unlist(option_limits()) == Inf))
})

test_that("the help lists every option that the code reads", {
  skip_if_not(dir.exists("../../R") && dir.exists("../../man"))
  code <- unlist(lapply(
    list.files("../../R", "[.]R$", full.names = TRUE),
    readLines,
    encoding = "UTF-8"
  ))
  code <- paste(code[!grepl("^\\s*#", code)], collapse = " ")
  found <- gregexpr("getOption\\(\\s*\"sitemapr[a-z_.]+\"", code)
  read <- sub(".*\"(.*)\"", "\\1", regmatches(code, found)[[1L]])
  help <- readLines("../../man/sitemapr-options.Rd", encoding = "UTF-8")
  help <- paste(help, collapse = " ")
  listed <- regmatches(help, gregexpr("sitemapr[.][a-z_.]+[a-z]", help))[[1L]]
  expect_setequal(listed, read)
})
