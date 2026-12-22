test_that("prefetched IRI children have distinct, reusable ASCII keys", {
  # In the C locale each U+0100 expands from two bytes to eight in an
  # environment binding name, taking these URLs past R's 10,000-byte cap.
  path <- intToUtf8(rep(0x0100L, 1500L))
  urls <- paste0("https://example.org/", path, c("a.xml", "b.xml"))
  expect_true(all(nchar(urls, type = "bytes") <= 4096L))
  keys <- vapply(urls, fetch_cache_name, character(1), USE.NAMES = FALSE)
  expect_length(unique(keys), 2L)
  expect_false(any(grepl("[\\x80-\\xff]", keys, perl = TRUE, useBytes = TRUE)))

  testthat::local_mocked_bindings(
    fetch_batch_follow = function(urls, ...) as.list(urls),
    fetch_child_source = function(...) stop("unexpected inline fetch")
  )
  acc <- new.env(parent = emptyenv())
  acc$fetch_cache <- new.env(parent = emptyenv())
  fetch_batch_into_cache(urls, 2L, "ua", NULL, NULL, acc)
  expect_setequal(ls(acc$fetch_cache, all.names = TRUE), keys)
  for (url in rev(urls)) {
    expect_identical(child_fetch_cached(url, "ua", NULL, NULL, acc), url)
  }
  expect_length(ls(acc$fetch_cache, all.names = TRUE), 0L)
})
