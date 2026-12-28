# Exported limit constructors + sitemap_sources()/sitemap_problems() companion
# accessors (SITE-blevoisn).

# A minimal local urlset written to a tempfile, so read_sitemap() runs offline.
local_urlset_file <- function(env = parent.frame()) {
  xml <- paste0(
    '<urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">',
    "<url><loc>https://example.com/</loc></url>",
    "<url><loc>https://example.com/about</loc></url>",
    "</urlset>"
  )
  path <- withr::local_tempfile(fileext = ".xml", .local_envir = env)
  writeLines(xml, path)
  path
}

test_that("the limit constructors are exported (usable without :::)", {
  exports <- getNamespaceExports("sitemapr")
  expect_true(all(c("fetch_limits", "index_limits") %in% exports))
})

test_that("fetch_limits() preserves its list shape and coerced types", {
  withr::local_options(list(
    sitemapr.timeout = NULL,
    sitemapr.max_redirects = NULL,
    sitemapr.max_bytes = NULL
  ))

  lim <- fetch_limits()

  expect_named(lim, c("timeout", "max_redirects", "max_bytes"))
  expect_identical(lim$timeout, 30)
  expect_identical(lim$max_redirects, 20L)
  expect_identical(lim$max_bytes, 524288000)
})

test_that("index_limits() keeps its list shape, finite budgets, types", {
  withr::local_options(list(
    sitemapr.max_index_depth = NULL,
    sitemapr.max_index_children = NULL,
    sitemapr.max_total_sitemaps = NULL,
    sitemapr.max_total_urls = NULL
  ))

  lim <- index_limits()

  expect_named(
    lim,
    c("max_depth", "max_children", "max_total_sitemaps", "max_total_urls")
  )
  expect_identical(lim$max_depth, 3L)
  expect_identical(lim$max_children, 50000L)
  expect_identical(lim$max_total_sitemaps, 50000)
  expect_identical(lim$max_total_urls, 25e6)
  expect_type(lim$max_total_sitemaps, "double")
})

test_that("fetch_limits() rejects invalid limits with a classed condition", {
  expect_error(
    fetch_limits(timeout = -1),
    class = "sitemapr_invalid_limits"
  )
  expect_error(
    fetch_limits(max_redirects = c(1L, 2L)),
    class = "sitemapr_invalid_limits"
  )
  expect_error(
    fetch_limits(max_bytes = "big"),
    class = "sitemapr_invalid_limits"
  )
  expect_error(
    fetch_limits(timeout = NA_real_),
    class = "sitemapr_invalid_limits"
  )
  # A finite fetch limit must not be Inf (only the aggregate budgets allow it).
  expect_error(
    fetch_limits(timeout = Inf),
    class = "sitemapr_invalid_limits"
  )
})

test_that("a limit beyond the integers is kept or refused (#104)", {
  expect_identical(fetch_limits(max_bytes = 1e15)$max_bytes, 1e15)
  most <- .Machine$integer.max
  expect_identical(fetch_limits(max_redirects = most)$max_redirects, most)
  refused <- list(
    quote(fetch_limits(max_redirects = 2^31)),
    quote(index_limits(max_depth = 2^31)),
    quote(index_limits(max_children = 2^31))
  )
  for (call in refused) {
    expect_error(eval(call), "below 2^31", fixed = TRUE)
    expect_error(eval(call), class = "sitemapr_invalid_limits")
  }

  # Such a ceiling reaches ssrfr as it is, and the budget of redirects as many
  # as an integer holds.
  policy <- fetch_ssrf_policy(fetch_limits(30, most, 1e15), "agent")
  expect_identical(policy$max_response_size, 1e15)
  expect_equal(policy$max_redirects, most)
})

test_that("index_limits() rejects invalid bounds; budgets accept Inf", {
  expect_error(
    index_limits(max_depth = -1),
    class = "sitemapr_invalid_limits"
  )
  expect_error(
    index_limits(max_children = NA_integer_),
    class = "sitemapr_invalid_limits"
  )
  # A non-budget bound must be finite.
  expect_error(
    index_limits(max_depth = Inf),
    class = "sitemapr_invalid_limits"
  )
  # The aggregate budgets accept a positive-infinite ceiling.
  expect_no_error(index_limits(max_total_sitemaps = Inf, max_total_urls = Inf))
  expect_error(
    index_limits(max_total_urls = -5),
    class = "sitemapr_invalid_limits"
  )
})

test_that("sitemap_sources() and sitemap_problems() read the companions", {
  urls <- read_sitemap(local_urlset_file())

  expect_identical(sitemap_sources(urls), attr(urls, "sources"))
  expect_identical(sitemap_problems(urls), attr(urls, "problems"))

  # The companion shapes match the documented schemas.
  expect_named(sitemap_sources(urls), names(empty_source_metadata()))
  expect_named(sitemap_problems(urls), names(empty_problems()))
})

test_that("sitemap_sources() and sitemap_problems() take a sitemap_audit", {
  urls <- read_sitemap(local_urlset_file())
  audit <- sitemap_audit(urls = urls)

  expect_identical(sitemap_sources(audit), audit_sources(audit))
  expect_identical(sitemap_problems(audit), audit_problems(audit))

  # Audit-promoted companions equal the read_sitemap() attributes they came
  # from (round-trip compatibility).
  expect_identical(sitemap_sources(audit), attr(urls, "sources"))
  expect_identical(sitemap_problems(audit), attr(urls, "problems"))
})

test_that("each result with sources or problems gives them as a tibble", {
  body <- paste0(op_urlset("a"), strrep(" ", 500L))
  pages <- list(
    "robots.txt" = "Sitemap: https://example.com/i.xml",
    "i.xml" = op_index("a.xml", "gone.xml"),
    "a.xml" = body
  )
  op_serve(pages)
  url <- op_url("i.xml")
  file <- op_file(body)
  made <- op_quiet(list(
    read_sitemap(url),
    read_sitemaps(c(url, op_url("a.xml"))),
    read_sitemap(file),
    audit_sitemap(url),
    audit_sitemap(op_site, from = "root", use_known_paths = FALSE),
    sitemap_audit(urls = read_sitemap(url)),
    discover_sitemaps(op_site, use_known_paths = FALSE),
    discover_sitemaps(url, from = "sitemap"),
    discover_sitemaps_from_bytes(charToRaw(body), url),
    probe_url(url),
    probe_url(op_url("a.xml"))
  ))
  for (x in made) {
    problems <- sitemap_problems(x)
    expect_s3_class(problems, "tbl_df")
    expect_named(problems, names(empty_problems()))
    expect_true(all(vapply(problems, is.character, NA)))
  }
  expect_gt(nrow(sitemap_problems(made[[1L]])), 0L)
  expect_identical(nrow(sitemap_problems(made[[3L]])), 0L)
  for (x in made[1:6]) {
    sources <- sitemap_sources(x)
    expect_s3_class(sources, "tbl_df")
    expect_named(sources, names(empty_source_metadata()))
  }
  # Nowhere is the document itself, as it can be private.
  holds_bytes <- function(x) {
    is.raw(x) ||
      is.list(x) && any(vapply(x, holds_bytes, NA)) ||
      any(vapply(attributes(x), holds_bytes, NA))
  }
  expect_false(any(vapply(made, holds_bytes, NA)))
})

test_that("an object without sources or problems is refused by name", {
  pointer <- structure(data.frame(a = 1), problems = globalenv())
  findings <- op_quiet(validate_sitemap(op_file(op_urlset("a"))))
  urls <- audit_urls(audit_sitemap(op_file(op_urlset("a"))))
  other <- list(data.frame(a = 1), pointer, findings, urls, "x", NULL)
  for (x in other) {
    expect_error(
      sitemap_problems(x),
      "no problems",
      class = "sitemapr_bad_input"
    )
    expect_error(sitemap_sources(x), "no sources", class = "sitemapr_bad_input")
  }
  tree <- structure(empty_sitemap_tree(), problems = empty_problems())
  expect_error(sitemap_sources(tree), class = "sitemapr_bad_input")
  expect_error(sitemap_problems(tree, severty = "warning"), "unused argument")
})

test_that("the accessors give a tibble for an audit made of data frames", {
  audit <- audit_sitemap(local_urlset_file())
  own <- sitemap_audit(
    sources = as.data.frame(audit$sources),
    problems = as.data.frame(audit$problems)
  )
  expect_s3_class(sitemap_sources(own), "tbl_df")
  expect_s3_class(sitemap_problems(own), "tbl_df")
  twice <- cbind(audit$sources, audit$sources["status"])
  own <- sitemap_audit(sources = twice)
  expect_named(sitemap_sources(own), names(twice))
})
