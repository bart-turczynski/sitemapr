# What CRAN runs. All test files together take 20 minutes in one process, far
# more than CRAN accepts (#170). So CRAN runs the files listed here, about three
# minutes, and each other file starts with skip_on_cran(). The gate and every CI
# job that checks the package, but for t2-ascran, set NOT_CRAN and run them all
# (design/ci.md, "What CRAN runs").

# The files that run on CRAN: together they call each exported function and each
# main feature. Add a file only if it is quick and shows what these don't.
cran_core <- c(
  "archive-members",
  "archive-single-pass",
  "audit",
  "audit-compare",
  "audit-compare-rulesets",
  "audit-root",
  "audit-source-failures",
  "chain-credentials",
  "child-encoding",
  "classification-validate",
  "concurrency-contract",
  "contract-version",
  "cran-core",
  "cucumber",
  "decompress",
  "discovery",
  "discovery-catalog",
  "discovery-engine",
  "discovery-evidence",
  "document-encoding",
  "encoding-facts",
  "entry-namespaces",
  "feed-dates",
  "fetch",
  "fetch-config",
  "fetch-normalization",
  "finding-codes-mnbswkkr",
  "findings-assemble",
  "findings-build",
  "findings-registry",
  "findings-registry-ruleset",
  "guide",
  "hreflang-attrs",
  "hreflang-findings",
  "hreflang-graph",
  "index-cache",
  "index-expansion",
  "index-feed-format",
  "index-outcomes",
  "index-parent-scope",
  "index-relative-child",
  "input",
  "limits-exports",
  "loc-password",
  "long-addresses",
  "long-dates",
  "offline",
  "page-canonical",
  "page-credentials",
  "page-fetch",
  "page-findings",
  "page-hreflang",
  "page-link-header",
  "page-noindex",
  "page-robots-trap",
  "parse-feed",
  "parse-rows",
  "parse-xml",
  "probe",
  "protocol-extensions",
  "protocol-fields",
  "protocol-findings",
  "protocol-hreflang",
  "protocol-index",
  "protocol-loc",
  "protocol-scope",
  "protocol-text",
  "protocol-url-facts",
  "protocol-validate",
  "read-sitemap",
  "redirect-credentials",
  "report-checks",
  "report-colors",
  "report-link-scheme",
  "report-recommendations",
  "request-policy-print",
  "robots",
  "ruleset-context",
  "run-manifest",
  "schema-catalog",
  "schema-conformance",
  "schema-profile",
  "schema-validate",
  "search-console-property",
  "security-allowlist",
  "seed",
  "severity-levels",
  "shared-xml",
  "sitemap-tree",
  "sniff",
  "source-checks",
  "submitted-index",
  "switches",
  "url",
  "url-origin",
  "url-userinfo",
  "validate-ruleset-inspect",
  "validate-sitemap",
  "validate-sitemap-robots",
  "w3c-dates"
)

test_that("each test file is in CRAN's short set or skipped there", {
  # The names that testthat takes for test files.
  files <- list.files(test_path(), "^test.*[.][Rr]$")
  skipped <- vapply(
    test_path(files),
    function(file) {
      first <- parse(file, keep.source = FALSE)[1L]
      identical(first, expression(skip_on_cran()))
    },
    NA
  )
  runs <- sub("^test[-_]?(.*)[.][Rr]$", "\\1", files[!skipped])
  expect_identical(sort(runs), sort(cran_core))
})

test_that("a CI job runs every test file", {
  # Empty outside GitLab CI. The gate fails on any skip "On CRAN" by itself.
  few <- Sys.getenv("CI_JOB_NAME") %in% c("", "t2-ascran")
  expect_true(few || identical(Sys.getenv("NOT_CRAN"), "true"))
})

# --- One look at what only the skipped files test in full ---------------------

core_sitemap <- function(..., dtd = "") {
  paste0(
    dtd,
    '<urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">',
    paste0("<url>", c(...), "</url>", collapse = ""),
    "</urlset>"
  )
}

test_that("an index and its sitemap are read from a server", {
  skip_if_not_installed("webfakes")
  app <- webfakes::new_app()
  app$locals$body <- core_sitemap("<loc>https://example.com/a</loc>")
  app$get("/index.xml", function(req, res) {
    child <- sub("index", "a", req$url, fixed = TRUE)
    res$set_type("application/xml")
    res$send(paste0(
      '<sitemapindex xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">',
      "<sitemap><loc>",
      child,
      "</loc></sitemap></sitemapindex>"
    ))
  })
  app$get("/a.xml", function(req, res) {
    res$set_type("application/xml")
    res$send(app$locals$body)
  })
  server <- webfakes::local_app_process(app)
  local_loopback_policy(loopback_port(server$url("/")))
  rows <- read_sitemap(server$url("/index.xml"))
  expect_identical(rows$loc, "https://example.com/a")
  expect_identical(rows$source_sitemap, server$url("/a.xml"))
})

test_that("an entity that refers to another is read as if written out", {
  path <- withr::local_tempfile(fileext = ".xml")
  dtd <- "<!DOCTYPE urlset [<!ENTITY a 'x'><!ENTITY b '&a;y'>]>"
  writeLines(core_sitemap("<loc>https://e.com/&b;</loc>", dtd = dtd), path)
  expect_identical(read_sitemap(path)$loc, "https://e.com/xy")
})

test_that("a report shows where two engines disagree", {
  path <- withr::local_tempfile(fileext = ".xml")
  # Yandex rates a priority that is out of range higher.
  writeLines(
    core_sitemap("<loc>https://e.com/</loc><priority>7</priority>"),
    path
  )
  audit <- audit_sitemap(path, checks = c("google", "yandex"))
  page <- xml2::read_html(
    as.character(report_sitemap("a file", audit = audit))
  )
  differ <- "//section[h2[.='Where the rules differ']]//table"
  table <- xml2::xml_text(xml2::xml_find_all(page, differ))
  expect_match(table, "PROTOCOL_PRIORITY_OUT_OF_RANGE", fixed = TRUE)
  expect_match(table, "info 1.*warning 1")
})

test_that("each engine has a robots context by its name", {
  names <- robots_context_presets()
  expect_in(c("google", "bing", "yandex"), names)
  rules <- vapply(
    names,
    function(name) robots_context_preset(name)$policy_ruleset,
    ""
  )
  expect_identical(anyDuplicated(rules), 0L)
})
