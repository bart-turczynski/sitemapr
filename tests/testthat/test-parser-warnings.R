# The XML parser warns of an undeclared prefix, say. Every public call gives
# such a warning once per document, however many of its steps use it (#109).

skip_on_cran()

# How many warnings of the undeclared prefix "nope" `expr` gives.
pw_count <- function(expr) {
  seen <- new.env(parent = emptyenv())
  seen$n <- 0L
  tryCatch(
    withCallingHandlers(expr, warning = function(w) {
      hit <- grepl("prefix nope", conditionMessage(w), fixed = TRUE)
      seen$n <- seen$n + hit
      tryInvokeRestart("muffleWarning")
    }),
    error = function(cnd) NULL
  )
  seen$n
}

pw_calls <- list(
  read = read_sitemaps,
  validate = validate_sitemaps,
  engine = function(x) validate_sitemaps_ruleset(x, "google"),
  audit = audit_sitemap,
  stream = function(x) audit_sitemap(x, collect = FALSE),
  probe = probe_url
)

pw_counts <- function(x, calls = names(pw_calls)) {
  vapply(pw_calls[calls], function(call) pw_count(call(x)), 0L)
}

pw_expect_once <- function(x, calls = names(pw_calls), info = NULL) {
  once <- rep(1L, length(calls))
  names(once) <- calls
  expect_identical(pw_counts(x, calls), once, info = info)
}

pw_mark <- function(x) sub(">", "><nope:x/>", x, fixed = TRUE)

pw_bodies <- list(
  urlset = pw_mark(op_urlset("a", "b")),
  broken = sub("</urlset>", "", pw_mark(op_urlset("a")), fixed = TRUE),
  other_root = pw_mark("<foo></foo>"),
  rss = paste0(
    '<rss version="2.0"><channel><nope:x/>',
    "<item><link>https://example.com/r</link></item></channel></rss>"
  ),
  other_feed = pw_mark('<feed xmlns="urn:x"></feed>'),
  index = pw_mark(op_index("a.xml"))
)

test_that("a file warns once, whatever it is", {
  # For the sitemap the index lists.
  op_serve(list(a.xml = op_urlset("a")))
  for (kind in names(pw_bodies)) {
    body <- pw_bodies[[kind]]
    pw_expect_once(op_file(body), info = kind)
    pw_expect_once(op_file(op_gzip(body), ".xml.gz"), info = kind)
  }
})

test_that("each member of an archive warns once", {
  tar <- op_tar(list(a.xml = pw_bodies$urlset, b.xml = pw_bodies$broken))
  path <- op_file(op_gzip(tar), ".tar.gz")
  calls <- setdiff(names(pw_calls), "probe")
  expect_identical(unname(pw_counts(path, calls)), rep(2L, length(calls)))
})

test_that("a fetched document and an index child warn once", {
  noloc <- sub(
    "</sitemapindex>",
    "<sitemap><loc/></sitemap></sitemapindex>",
    pw_mark(op_index("leaf.xml")),
    fixed = TRUE
  )
  op_serve(c(
    lapply(pw_bodies[c("urlset", "broken", "rss")], identity),
    list(
      leaf.xml = op_urlset("l"),
      of_leaf = op_index("urlset"),
      of_broken = op_index("broken"),
      nested = noloc,
      of_nested = op_index("nested")
    )
  ))
  one <- setdiff(names(pw_calls), "probe")
  for (path in c("urlset", "broken", "rss")) {
    pw_expect_once(op_url(path), info = path)
  }
  # A nested index with an entry that has no <loc> is parsed a second time.
  for (path in c("of_leaf", "of_broken", "nested", "of_nested")) {
    pw_expect_once(op_url(path), one, info = path)
  }
  expect_identical(
    pw_count(discover_sitemaps(op_url("of_nested"), from = "sitemap")),
    1L
  )
})

test_that("several sources warn as each of them does alone", {
  marked <- op_file(pw_bodies$urlset)
  clean <- op_file(op_urlset("c"))
  several <- setdiff(names(pw_calls), "probe")
  pw_expect_once(c(clean, marked), several)
  both <- pw_counts(c(marked, op_file(pw_bodies$rss)), several)
  expect_identical(unname(both), rep(2L, length(several)))
  # A source that cannot be fetched is in the result, and gives no warning.
  op_serve(list())
  for (call in pw_calls[several]) {
    expect_no_warning(call(c(clean, op_url("none"))))
  }
})

test_that("a sitemap that robots.txt names warns once, as do its children", {
  op_serve(list(
    robots.txt = paste("Sitemap:", op_url("index")),
    index = op_index("leaf"),
    leaf = pw_bodies$urlset
  ))
  root <- function(...) {
    audit_sitemap(op_url(""), from = "root", use_known_paths = FALSE, ...)
  }
  expect_identical(pw_count(root()), 1L)
  expect_identical(pw_count(root(collect = FALSE)), 1L)
  op_serve(list(
    robots.txt = paste("Sitemap:", op_url("index")),
    index = pw_bodies$index,
    a.xml = pw_bodies$urlset
  ))
  expect_identical(pw_count(root()), 2L)
})
