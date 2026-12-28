# What sitemapr leaves alone in other packages (#156).

skip_on_cran()

test_that("loading the package changes no setting of another one", {
  # covr adds calls of its own to .onLoad().
  skip_on_covr()
  hooks <- c(".onAttach", ".First.lib")
  expect_false(any(hooks %in% ls(sitemapr_test_ns, all.names = TRUE)))
  # .onLoad() sees to the package's own lookups (R/matching.R), and calls
  # nothing of another package.
  called <- all.names(body(sitemapr_test_ns$.onLoad))
  expect_false(any(c("::", ":::", "options", "Sys.setenv") %in% called))
})

test_that("no exported name is one of readr's", {
  readr <- c("problems", "stop_for_problems", "spec", "sources", "datasource")
  exported <- getNamespaceExports(sitemapr_test_ns)
  expect_false(any(readr %in% exported))
  expect_true(all(c("sitemap_problems", "sitemap_sources") %in% exported))
})

test_that("many different addresses do not fill the memory with parses", {
  # rurl has a limit of its own.
  info <- rurl::rurl_cache_info()
  expect_lt(info$max_entries[info$cache == "full_parse"], Inf)
})
