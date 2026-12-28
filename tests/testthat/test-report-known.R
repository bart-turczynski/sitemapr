# The report, print() and summary() give no zero that nothing proves, and name
# the sitemaps that were not read (R/run-known.R, R/report-sitemaps.R, #155).

skip_on_cran()

# The heading of a report as plain text.
hero_text <- function(html) {
  hero <- sub("^.*?(<section class=\"smr-hero\">.*?</section>).*$", "\\1", html)
  trimws(gsub("[[:space:]]+", " ", gsub("<[^>]+>", " ", hero)))
}

# The table row of the source `name`.
source_row <- function(html, name) {
  rows <- regmatches(html, gregexpr("<tr>.*?</tr>", html, perl = TRUE))[[1L]]
  rows <- rows[grepl("smr-dot", rows, fixed = TRUE)]
  grep(paste0(name, "<"), rows, fixed = TRUE, value = TRUE)
}

faults_file <- function(n = 3L, env = parent.frame()) {
  op_file(
    sprintf(
      "<urlset %s>%s</urlset>",
      op_ns,
      paste(
        sprintf(
          "<url><loc>%sp%d</loc><priority>7.5</priority></url>",
          op_site,
          seq_len(n)
        ),
        collapse = ""
      )
    ),
    env = env
  )
}

no_zero <- c("No errors", "No issues found", "0 URLs", "> URLs")

expect_no_zero <- function(html) {
  for (text in no_zero) {
    expect_false(grepl(text, hero_text(html), fixed = TRUE), info = text)
  }
  expect_no_match(html, "No issues found", fixed = TRUE)
}

# ---- streamed audits ---------------------------------------------------------

test_that("a streamed audit is reported with its real number of URLs", {
  audit <- audit_sitemap(faults_file(1500L), collect = FALSE)
  html <- render_string("x", audit = audit)
  expect_match(hero_text(html), "1,500 URLs", fixed = TRUE)
  expect_match(source_row(html, ".xml"), ">1,500</td>", fixed = TRUE)
  expect_match(html, "handed on its 1,500 URLs and kept none", fixed = TRUE)
  expect_no_match(html, "Total URLs", fixed = TRUE)
  expect_no_match(html, "Nothing to recommend", fixed = TRUE)

  expect_output(
    print(audit),
    "urls:     1500 (streamed, not kept)",
    fixed = TRUE
  )
  expect_identical(summary(audit)$n_urls, 1500L)
})

test_that("a streamed audit without a record by sitemap has no number for it", {
  audit <- audit_sitemap(faults_file(), collect = FALSE)
  attr(audit$urls, "streamed_sitemaps") <- NULL
  html <- render_string("x", audit = audit)
  expect_match(hero_text(html), "3 URLs", fixed = TRUE)
  expect_no_match(source_row(html, ".xml"), ">0</td>", fixed = TRUE)
})

# ---- no check ran ------------------------------------------------------------

test_that("an audit that nobody checked is not one without errors", {
  audit <- sitemap_audit(urls = read_sitemap(faults_file()))
  html <- render_string("x", audit = audit)
  expect_no_zero(html)
  expect_match(
    hero_text(html),
    "Errors not known: no check is on record",
    fixed = TRUE
  )
  expect_match(hero_text(html), "3 URLs", fixed = TRUE)
  expect_match(html, "<div class=\"smr-sev-num\">?</div>", fixed = TRUE)
  expect_match(html, "Not known: no check is on record.", fixed = TRUE)
  expect_identical(unname(summary(audit)$findings), rep(NA_integer_, 4L))
})

test_that("a clean sitemap still has no errors", {
  audit <- audit_sitemap(op_file(op_urlset("a", "b")))
  html <- render_string("x", audit = audit)
  expect_match(hero_text(html), "No errors (", fixed = TRUE)
  empty <- audit_sitemap(op_file(sprintf("<urlset %s></urlset>", op_ns)))
  expect_identical(summary(empty)$n_urls, 0L)
  expect_match(hero_text(render_string("x", audit = empty)), "0 URLs")
})

test_that("findings that were filtered away are not known", {
  findings <- validate_sitemap(faults_file())
  html <- render_string("x", findings = findings[0L, ])
  expect_no_zero(html)
  expect_match(html, "changed after the run", fixed = TRUE)
  some <- findings[-1L, ]
  expect_match(
    hero_text(render_string("x", findings = some)),
    "No errors in these findings (0 warnings,",
    fixed = TRUE
  )
})

test_that("a site without a sitemap is not one without errors", {
  op_serve(list())
  audit <- op_quiet(audit_sitemap(op_site, from = "root"))
  html <- render_string(op_site, audit = audit)
  expect_no_zero(html)
  expect_match(hero_text(html), "no sitemap was checked", fixed = TRUE)
  expect_match(hero_text(html), "URLs not known", fixed = TRUE)
  expect_output(
    print(audit),
    "urls:     not known\n  findings: not known: no sitemap was checked",
    fixed = TRUE
  )
  expect_identical(summary(audit)$n_urls, NA_integer_)
})

test_that("an index whose sitemaps were not read has no number of URLs", {
  index <- op_file(op_index("a.xml", "b.xml"))
  audit <- op_quiet(audit_sitemap(index, offline = TRUE))
  expect_identical(summary(audit)$n_urls, NA_integer_)
  # The index itself was read.
  expect_identical(nrow(sitemaps_unread(audit$findings)), 0L)
  read <- op_quiet(read_sitemap(index, offline = TRUE))
  expect_identical(summary(sitemap_audit(urls = read))$n_urls, NA_integer_)
})

test_that("a compressed index read offline has no number of URLs", {
  index <- op_file(op_gzip(op_index("a.xml")), ".xml.gz")
  read <- op_quiet(read_sitemap(index, offline = TRUE))
  expect_identical(summary(sitemap_audit(urls = read))$n_urls, NA_integer_)
})

test_that("a table of URLs alone proves no zero", {
  # A limit left out the only sitemap, which only the checks tell.
  op_serve(list(
    "index.xml" = op_index("a.xml"),
    "a.xml" = op_urlset("1", "2")
  ))
  read <- op_quiet(read_sitemap(
    op_url("index.xml"),
    index_limits = index_limits(max_total_urls = 1L)
  ))
  expect_identical(nrow(read), 0L)
  audit <- sitemap_audit(urls = read)
  expect_identical(summary(audit)$n_urls, NA_integer_)
  html <- render_string("x", audit = audit)
  expect_match(hero_text(html), "URLs not known", fixed = TRUE)

  path <- op_file(sprintf("<urlset %s></urlset>", op_ns))
  read <- read_sitemap(path)
  expect_identical(summary(sitemap_audit(urls = read))$n_urls, NA_integer_)
  both <- sitemap_audit(urls = read, findings = validate_sitemap(path))
  expect_identical(summary(both)$n_urls, 0L)
})

test_that("findings alone prove no zero where URLs were counted", {
  only <- function(...) {
    summary(sitemap_audit(findings = validate_sitemap(op_file(...))))$n_urls
  }
  expect_identical(only(op_urlset("a")), NA_integer_)
  expect_identical(only(sprintf("<urlset %s></urlset>", op_ns)), 0L)
})

test_that("a sitemap left out by the limit on URLs was not read", {
  op_serve(list(
    "index.xml" = op_index("a.xml", "b.xml"),
    "a.xml" = op_urlset("1"),
    "b.xml" = op_urlset("2", "3")
  ))
  audit <- op_quiet(audit_sitemap(
    op_url("index.xml"),
    index_limits = index_limits(max_total_urls = 1L)
  ))
  unread <- sitemaps_unread(audit$findings)
  expect_identical(unread$source, op_url("b.xml"))
  expect_identical(unread$reason, "INDEX_TOTAL_URLS_EXCEEDED")
})

# ---- findings that the cap cut -----------------------------------------------

test_that("print and summary count what the cap left out", {
  audit <- audit_sitemap(faults_file(300L))
  rows <- nrow(audit$findings)
  expect_lt(rows, 300L)
  counts <- summary(audit)$findings
  code <- audit$findings$severity[
    audit$findings$code == "PROTOCOL_PRIORITY_OUT_OF_RANGE"
  ][[1L]]
  expect_gte(counts[[code]], 300L)
  expect_output(
    print(audit),
    sprintf(
      "findings: %d (%s), of which the table has %d",
      sum(counts),
      toString(paste(names(counts), counts)),
      rows
    ),
    fixed = TRUE
  )
})

# ---- one table, or a wrong one -----------------------------------------------

test_that("with one table given nothing is read", {
  op_serve(list("s.xml" = function() stop("The source was read.")))
  findings <- op_quiet(validate_sitemap(op_file("<urlset")))
  for (x in c("My shop", op_url("s.xml"))) {
    html <- render_string(x, findings = findings)
    expect_match(hero_text(html), "Issues found", fixed = TRUE)
    expect_match(hero_text(html), "URLs not known", fixed = TRUE)
    expect_match(html, "made from findings alone", fixed = TRUE)
    expect_no_match(html, "Total URLs", fixed = TRUE)

    html <- render_string(x, urls = read_sitemap(faults_file()))
    expect_match(hero_text(html), "3 URLs", fixed = TRUE)
    expect_no_zero(html)
  }
})

test_that("a table that is not one of ours is an error that names it", {
  path <- faults_file()
  expect_bad <- function(call, pattern) {
    expect_error(call, pattern, class = "sitemapr_bad_input", fixed = TRUE)
  }
  expect_bad(
    report_sitemap("x", findings = read_sitemap(path)),
    "`findings` must be a table from `validate_sitemap()`"
  )
  expect_bad(
    report_sitemap("x", urls = validate_sitemap(path)),
    "`urls` must be a table from `read_sitemap()`"
  )
  expect_bad(report_sitemap("x", urls = "a"), "`urls` must be a table")
  expect_bad(report_sitemap("x", audit = list()), "`audit` must be")
})

# ---- the mode ----------------------------------------------------------------

test_that("the report names the mode of its findings, not of its call", {
  path <- op_file(op_urlset("a"))
  audit <- audit_sitemap(path, mode = "non-strict")
  hero <- hero_text(render_string("x", audit = audit))
  expect_match(hero, "non-strict mode", fixed = TRUE)
  hero <- hero_text(render_string("x", audit = audit, mode = "strict"))
  expect_match(hero, "non-strict mode", fixed = TRUE)
  hero <- hero_text(render_string("x", urls = read_sitemap(path)))
  expect_no_match(hero, " mode", fixed = TRUE)
  # Rows without a record name it too.
  findings <- validate_sitemap(faults_file(), mode = "non-strict")
  attr(findings, "run_manifest") <- NULL
  expect_identical(report_mode(findings), "non-strict")
  hero <- hero_text(render_string(path, mode = "non-strict"))
  expect_match(hero, "non-strict mode", fixed = TRUE)
})

# ---- the sitemaps ------------------------------------------------------------

test_that("compressed sitemaps count, and a compressed index is an index", {
  op_serve(list(
    "index.xml" = op_index("a.xml.gz", "b.xml.gz", "c.xml.gz", "i.xml.gz"),
    "a.xml.gz" = op_gzip(op_urlset("1")),
    "b.xml.gz" = op_gzip(op_urlset("2", "3")),
    "c.xml.gz" = op_gzip(op_urlset("4")),
    "i.xml.gz" = op_gzip(op_index("d.xml")),
    "d.xml" = op_urlset("5")
  ))
  audit <- op_quiet(audit_sitemap(op_url("index.xml")))
  html <- render_string("x", audit = audit)
  expect_match(hero_text(html), "5 URLs 2 indexes, 4 sitemaps", fixed = TRUE)
  expect_match(source_row(html, "b.xml.gz"), ">2</td>", fixed = TRUE)
  expect_match(source_row(html, "i.xml.gz"), "gzip index", fixed = TRUE)
})

unread_pages <- function() {
  list(
    "index.xml" = op_index(
      "ok.xml",
      "gone.xml",
      "dead.xml",
      "slow.xml",
      "page.xml",
      "broken.xml",
      "bad.xml.gz"
    ),
    "ok.xml" = op_urlset("1"),
    "dead.xml" = op_unreachable,
    "slow.xml" = op_timeout,
    "page.xml" = list(
      body = "<!DOCTYPE html><html><body>x</body></html>",
      headers = list("Content-Type" = "text/html")
    ),
    "broken.xml" = "<urlset><url>",
    "bad.xml.gz" = as.raw(c(0x1f, 0x8b, 8, 0, 1, 2, 3, 4, 5, 6))
  )
}

test_that("sitemaps that were not read are listed, and not as read", {
  op_serve(unread_pages())
  audit <- op_quiet(audit_sitemap(op_url("index.xml"), max_active = 1))
  html <- render_string("x", audit = audit)
  expect_match(
    hero_text(html),
    "1 URLs 1 index, 1 sitemap, 6 sitemaps not read",
    fixed = TRUE
  )
  reasons <- c(
    gone.xml = "FETCH_FAILED",
    dead.xml = "FETCH_FAILED",
    slow.xml = "FETCH_TIMEOUT",
    page.xml = "UNSUPPORTED_HTML_MASQUERADE",
    broken.xml = "UNSUPPORTED_FORMAT",
    bad.xml.gz = "UNSUPPORTED_MALFORMED_GZIP"
  )
  for (name in names(reasons)) {
    row <- source_row(html, name)
    expect_length(row, 1L)
    expect_match(row, "smr-dot-bad", fixed = TRUE)
    expect_match(row, paste("not read:", reasons[[name]]), fixed = TRUE)
    # The number of URLs, after the status.
    expect_match(row, "smr-num\">[0-9-]+</td><td class=\"smr-num\">-</td>")
  }
  for (name in c("index.xml", "ok.xml")) {
    expect_match(source_row(html, name), "smr-dot-ok", fixed = TRUE)
  }
  expect_output(print(audit), "not read: 6 sitemaps", fixed = TRUE)
})

test_that("read_sitemap() alone tells which sitemaps were not read", {
  op_serve(unread_pages())
  urls <- op_quiet(read_sitemap(op_url("index.xml"), max_active = 1))
  html <- render_string("x", urls = urls)
  expect_match(
    hero_text(html),
    "1 index, 1 sitemap, 6 sitemaps not read",
    fixed = TRUE
  )
  expect_match(source_row(html, "gone.xml"), "not read: HTTP 404", fixed = TRUE)
})

test_that("a dead sitemap alone is an issue, with its URLs not known", {
  op_serve(list("dead.xml" = op_unreachable))
  audit <- op_quiet(audit_sitemap(op_url("dead.xml")))
  html <- render_string("x", audit = audit)
  expect_match(
    hero_text(html),
    "Issues found URLs not known 1 sitemap not read",
    fixed = TRUE
  )
  expect_length(source_row(html, "dead.xml"), 1L)
  expect_output(print(audit), "not read: 1 sitemap\n", fixed = TRUE)
})

test_that("the URLs of an archive are those of its members", {
  path <- op_file(
    op_gzip(op_tar(list("a.xml" = op_urlset("1", "2"), "b.xml" = "<urlset"))),
    ".tar.gz"
  )
  audit <- op_quiet(audit_sitemap(path))
  html <- render_string("x", audit = audit)
  expect_match(source_row(html, ".tar.gz"), ">2</td>", fixed = TRUE)
  expect_match(source_row(html, "b.xml"), "not read", fixed = TRUE)
  expect_match(hero_text(html), "1 sitemap, 1 sitemap not read", fixed = TRUE)
})

test_that("two records of one address have the same number of URLs", {
  urls <- report_urls_fixture(op_url(c("1", "2")), op_url("s.xml"))
  expect_identical(
    report_url_counts(urls, op_url(c("s.xml", "s.xml", "t.xml"))),
    c(2L, 2L, 0L)
  )
})

test_that("the time for the rows grows with the number of sitemaps", {
  findings <- sitemapr_test_call("empty_findings_contract")
  html <- expect_linear_time(
    function(x) report_source_rows(x$urls, x$sources, findings, x$unread),
    function(n) {
      keys <- op_url("s", seq_len(n), ".xml")
      list(
        sources = report_sources_fixture(keys, keys, rep("xml-urlset", n)),
        urls = report_urls_fixture(op_url(seq_len(n)), keys),
        unread = data.frame(source = keys[1:10], reason = "FETCH_FAILED")
      )
    },
    50000
  )
  expect_length(gregexpr("smr-dot-bad", html, fixed = TRUE)[[1L]], 10L)
})

# ---- logins and numbers ------------------------------------------------------

test_that("neither the title nor the heading shows a login", {
  audit <- audit_sitemap(op_file(op_urlset("a")))
  address <- "https://bob:SECRET@a.test/s.xml"
  titles <- list(
    NULL,
    address,
    paste("Report of", address, "of today"),
    "bob:SECRET@a.test/s.xml"
  )
  for (title in titles) {
    html <- render_string(address, audit = audit, title = title)
    expect_no_match(html, "SECRET", fixed = TRUE)
    expect_match(html, "a.test/s.xml", fixed = TRUE)
  }
  expect_identical(
    report_title_input("Shop: 50% off  @ noon, me@a.test", "x"),
    "Shop: 50% off  @ noon, me@a.test"
  )
})

test_that("options for printing numbers do not change a report", {
  path <- op_file(op_urlset("a", "b", lastmod = c("2024-01-02", "2024-02-02")))
  build <- function() {
    urls <- read_sitemap(path)
    urls$priority <- 0.8
    urls <- urls[rep(1:2, 1000L), ]
    render_string(
      "x",
      urls = urls,
      findings = validate_sitemap(faults_file(300L))
    )
  }
  mask <- function(html) gsub("file[0-9a-f]+[.]xml", "FILE", html)
  plain <- mask(build())
  expect_match(plain, ">0.8</td>", fixed = TRUE)
  withr::local_options(OutDec = ",", scipen = -9, digits = 3)
  expect_no_warning(changed <- build())
  expect_identical(mask(changed), plain)
})
