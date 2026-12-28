# The folder tree of a report (R/report-tree.R), and its table of URLs with the
# CSV button.

skip_on_cran()

tree_table <- function(locs, ...) {
  nodes <- report_tree_nodes(locs, ...)
  attr(nodes, "joined") <- NULL
  nodes
}

test_that("a tree has a node for each folder, with the URLs under it", {
  nodes <- tree_table(c(
    "https://ex.com/a/x.html?q=1#f",
    "https://ex.com//a/y.html",
    "https://ex.com/b",
    "https://ex.com/",
    "https://other.test/a/x.html"
  ))
  expect_identical(nodes$name, c("a", "b", "x.html", "y.html"))
  expect_identical(nodes$count, c(3L, 1L, 2L, 1L))
  expect_identical(nodes$parent, c(0L, 0L, 1L, 1L))
  expect_identical(nodes$level, c(1L, 1L, 2L, 2L))
})

test_that("folders come by their number of URLs, then by name", {
  html <- report_tree_html(report_tree_nodes(
    c(
      "https://ex.com/b",
      "https://ex.com/Z",
      "https://ex.com/a",
      "https://ex.com/z/1",
      "https://ex.com/z/2"
    )
  ))
  names <- regmatches(html, gregexpr("name\">/[^<]+", html))[[1L]]
  expect_identical(
    sub("^name\">", "", names),
    c("/z", "/1", "/2", "/Z", "/a", "/b")
  )
  expect_length(gregexpr("<details", html, fixed = TRUE)[[1L]], 1L)
  expect_length(gregexpr("smr-tree-leaf", html, fixed = TRUE)[[1L]], 5L)
})

test_that("a name in the tree is escaped", {
  html <- report_tree_html(report_tree_nodes("https://ex.com/<b>/\"&"))
  expect_match(html, "/&lt;b&gt;", fixed = TRUE)
  expect_no_match(html, "<b>", fixed = TRUE)
})

test_that("an address with any number of folders is reported", {
  for (n in c(900L, 20000L)) {
    deep <- paste0("https://ex.com/", strrep("d/", n), "page")
    urls <- report_urls_fixture(c(deep, "https://ex.com/d/other"))
    html <- render_string("x", urls = urls)
    expect_length(
      gregexpr("<details class=\"smr-tree-node", html, fixed = TRUE)[[1L]],
      report_tree_levels - 1L
    )
    expect_match(html, "more than 20 folders deep is one entry", fixed = TRUE)
    # Nothing is left out: the last entry has the rest of the path.
    rest <- paste0("/", strrep("d/", n - report_tree_levels + 1L), "page<")
    expect_true(grepl(rest, html, fixed = TRUE))
  }
  flat <- render_string("x", urls = report_urls_fixture("https://ex.com/a/b"))
  expect_no_match(flat, "folders deep is one entry", fixed = TRUE)
})

test_that("the time for the tree grows with the number of URLs", {
  html <- expect_linear_time(
    function(locs) report_tree_html(report_tree_nodes(locs)),
    function(n) {
      i <- seq_len(n)
      sprintf("https://ex.com/a%d/b%d/c%d/d%d", i %% 50, i %% 500, i, i)
    },
    50000
  )
  expect_match(html, "/a49<", fixed = TRUE)
})

test_that("the page says what the CSV button saves", {
  many <- report_urls_fixture(sprintf("https://ex.com/%d", 1:1001))
  html <- render_string("x", urls = many)
  expect_match(
    html,
    paste(
      "Showing the first 1,000 of 1,001 URLs. The CSV button saves these",
      "1,000, not all 1,001."
    ),
    fixed = TRUE
  )
  few <- render_string("x", urls = many[1:1000, ])
  expect_no_match(few, "Showing the first", fixed = TRUE)
  # What a search leaves is said there by the script.
  expect_match(few, "id=\"smr-url-shown\"", fixed = TRUE)
})

test_that("the CSV button marks a cell that a spreadsheet would run", {
  expect_match(
    report_js,
    "if(/^[=+\\-@\\t\\r]/.test(v)){v='\\''+v;}",
    fixed = TRUE
  )
  expect_match(report_js, "if(r.style.display==='none'){return;}", fixed = TRUE)
})
