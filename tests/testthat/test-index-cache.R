test_that("prefetched IRI children have distinct, reusable ASCII keys", {
  # In the C locale each U+0100 expands from two bytes to eight in an
  # environment binding name, taking these URLs past R's 10,000-byte cap.
  path <- intToUtf8(rep(0x0100L, 1500L))
  urls <- paste0("https://example.org/", path, c("a.xml", "b.xml"))
  expect_true(all(nchar(urls, type = "bytes") <= 4096L))
  keys <- env_name(urls)
  expect_length(unique(keys), 2L)
  expect_false(any(grepl("[\\x80-\\xff]", keys, perl = TRUE, useBytes = TRUE)))

  testthat::local_mocked_bindings(
    fetch_rounds = function(urls, ...) as.list(urls),
    fetch_child_source = function(..., chain) {
      if (is.null(chain)) {
        stop("unexpected inline fetch")
      }
      chain
    }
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

# A server whose sitemaps answer differently each time: the only row of the
# n-th answer is `<name>/visit<n>`. The indexes in `indexes`, a named list of
# what each lists, always answer the same. Returns the log of requests.
ic_site <- "https://example.org/"
ic_serve <- function(indexes, env = parent.frame()) {
  names(indexes) <- paste0(ic_site, names(indexes))
  log <- new.env(parent = emptyenv())
  log$urls <- character()
  httr2::local_mocked_responses(
    function(req) {
      log$urls <- c(log$urls, req$url)
      listed <- indexes[[req$url]]
      body <- if (is.null(listed)) {
        urlset_xml(paste0(req$url, "/visit", sum(log$urls == req$url)))
      } else {
        index_xml(paste0(ic_site, listed))
      }
      httr2::response(200L, url = req$url, body = charToRaw(body))
    },
    env = env
  )
  log
}

test_that("a child that two indexes list is fetched once", {
  indexes <- list(
    "root.xml" = c("nest.xml", "b.xml", "c.xml"),
    "nest.xml" = c("deep.xml", "b.xml"),
    "deep.xml" = c("c.xml", "b.xml", "d.xml")
  )
  read <- function(source, max_active, policy) {
    log <- ic_serve(indexes)
    rows <- read_sitemap(source, max_active = max_active, policy = policy)
    list(
      rows = as.data.frame(rows)[c("loc", "source_sitemap")],
      asked = sort(log$urls)
    )
  }
  file <- op_file(index_xml(paste0(ic_site, indexes[["root.xml"]])))
  # With a header an answer is one site's, and here every sitemap is on it.
  policies <- list(
    request_policy(),
    request_policy(headers = list("X-Key" = "k"))
  )
  for (policy in policies) {
    for (source in c(paste0(ic_site, "root.xml"), file)) {
      one <- read(source, 1L, policy)
      expect_identical(
        one$rows$loc,
        paste0(ic_site, c("c.xml", "b.xml", "d.xml"), "/visit1")
      )
      for (max_active in c(2L, 8L)) {
        expect_identical(read(source, max_active, policy), one)
      }
    }
  }
})

test_that("a child that waits takes one of the slots that are left", {
  # Four sitemaps may be read below the root: `nest.xml` and the first three it
  # lists. `e.xml` is the fourth, whichever was fetched ahead.
  indexes <- list(
    "root.xml" = c("nest.xml", "b.xml"),
    "nest.xml" = c("b.xml", "c.xml", "d.xml", "e.xml")
  )
  log <- ic_serve(indexes)
  rows <- op_quiet(read_sitemap(
    paste0(ic_site, "root.xml"),
    max_active = 8L,
    index_limits = index_limits(max_total_sitemaps = 4)
  ))
  expect_identical(
    rows$loc,
    paste0(ic_site, c("b.xml", "c.xml", "d.xml"), "/visit1")
  )
  expect_false(paste0(ic_site, "e.xml") %in% log$urls)
})
