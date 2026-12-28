# Unit tests for report_sitemap() (R/report.R). Fully offline: every case
# renders from a bundled corpus/local fixture file, so no network is touched.
#
# The report is a self-contained HTML surface over read_sitemap() +
# validate_sitemap() output. The assertions are deliberately structural
# (grepl on section markers, class/id names, and CSS/JS hooks) rather than
# brittle full-HTML snapshots.

# The fixture paths (`core_fixture()`, `findings_fixture()`), the tibble
# builders (`report_urls_fixture()`, `report_sources_fixture()`) and
# `render_string()` live in helper-report.R, shared with test-report-checks.R
# and test-report-recommendations.R.

# ---- return / write contract -------------------------------------------------

skip_on_cran()

test_that(
  paste0(
    "report_sitemap() returns a self-contained HTML string with every ",
    "section"
  ),
  {
    html <- render_string(core_fixture())
    expect_type(html, "character")
    expect_length(html, 1L)

    # Full self-contained document scaffold.
    expect_match(html, "<!DOCTYPE html>", fixed = TRUE)
    expect_match(html, "<head>", fixed = TRUE)
    expect_match(html, "<style>", fixed = TRUE)
    expect_match(html, "<script>", fixed = TRUE)

    # Each reference section is present.
    expect_match(html, "smr-hero", fixed = TRUE) # 1. hero
    expect_match(html, ">Sitemaps<", fixed = TRUE) # 2. sitemap table
    expect_match(html, ">lastmod<", fixed = TRUE) # 3. lastmod cards + histogram
    expect_match(html, "smr-bar-fill", fixed = TRUE) #    histogram bars
    expect_match(html, "URL structure", fixed = TRUE) # 4. folder tree
    expect_match(html, ">Severity<", fixed = TRUE) # 5. severity dashboard
    expect_match(html, "Findings", fixed = TRUE) # 6. findings by layer
    expect_match(html, "URL analysis", fixed = TRUE) # 7. URL table
  }
)

test_that(
  paste0(
    "report_sitemap(output=) writes the file and returns the path ",
    "invisibly"
  ),
  {
    out <- withr::local_tempfile(fileext = ".html")
    res <- report_sitemap(core_fixture(), output = out)
    expect_identical(res, out)
    expect_true(file.exists(out))
    expect_gt(file.info(out)$size, 3000L) # non-trivial

    html <- paste(readLines(out, warn = FALSE), collapse = "\n")
    expect_match(html, "smr-hero", fixed = TRUE)
    expect_match(html, "URL analysis", fixed = TRUE)
  }
)

# ---- self-containment (no external hosts / CDN) ------------------------------

test_that("the rendered HTML references no external resources", {
  html <- render_string(core_fixture())

  # No external stylesheets, scripts, images, fonts, or CSS imports.
  expect_no_match(html, "<script[^>]+src=")
  expect_no_match(html, "<link[^>]+href=\"https?://")
  expect_no_match(html, "<img[^>]+src=\"https?://")
  expect_no_match(html, "@import")
  expect_no_match(html, "url\\(\\s*['\"]?https?://") # no url(http...) in CSS

  # Styles and scripts are inlined, not linked out.
  expect_match(html, "<style>", fixed = TRUE)
  expect_match(html, "<script>", fixed = TRUE)
  expect_no_match(html, "rel=\"stylesheet\"", fixed = TRUE)
})

test_that("content anchor links to the sitemap's own URLs are still present", {
  # Self-containment forbids external *assets*, not content links: the URL table
  # legitimately links to the URLs the sitemap lists.
  html <- render_string(core_fixture())
  expect_match(html, "<a href=\"https://example.com/about\"", fixed = TRUE)
})

# ---- dark-mode support -------------------------------------------------------

test_that(
  paste0(
    "the report ships a dark variant with a prefers-color-scheme ",
    "default and a toggle"
  ),
  {
    html <- render_string(core_fixture())
    # Default follows the OS via the media query...
    expect_match(html, "prefers-color-scheme: dark", fixed = TRUE)
    # ...and both toggle directions win via explicit data-theme rules.
    expect_match(html, "root[data-theme=\"dark\"]", fixed = TRUE)
    expect_match(html, "data-theme=\"light\"", fixed = TRUE)
    # A toggle button and the JS that stamps data-theme on the root.
    expect_match(html, "smr-theme-toggle", fixed = TRUE)
    expect_match(html, "setAttribute('data-theme'", fixed = TRUE)
  }
)

# ---- interactive URL-table hooks ---------------------------------------------

test_that("the URL table wires search, sort, and CSV export", {
  html <- render_string(core_fixture())
  expect_match(html, "smr-url-search", fixed = TRUE) # search box
  expect_match(html, "smr-sortable", fixed = TRUE) # sortable headers
  expect_match(html, "smr-csv-btn", fixed = TRUE) # CSV button
  expect_match(html, "text/csv", fixed = TRUE) # CSV export blob
})

# ---- findings rendering ------------------------------------------------------

test_that(
  paste0(
    "a fixture with findings renders a severity dashboard and ",
    "layer-grouped findings"
  ),
  {
    findings <- validate_sitemap(findings_fixture())
    expect_gt(nrow(findings), 0L) # precondition: this fixture has findings

    html <- render_string(findings_fixture())
    expect_match(html, "smr-sevgrid", fixed = TRUE) # severity dashboard grid
    expect_match(html, "smr-layer", fixed = TRUE) # a layer block
    # The actual finding code(s) appear in the findings table.
    expect_match(html, findings$code[[1]], fixed = TRUE)
    # The layer heading names the layer.
    expect_match(html, findings$layer[[1]], fixed = TRUE)
  }
)

test_that("a clean sitemap reports no findings", {
  html <- render_string(core_fixture())
  expect_match(html, "No issues found", fixed = TRUE)
})

test_that("the report layer order stays in lockstep with the findings order", {
  # Regression guard for SITE-lwvktkte: report_findings_section() filters
  # findings to report_layer_order, so any layer it omits (previously `page`
  # and `robots`) is silently dropped from the report. It must cover every
  # layer the assembler can emit, in the same order.
  expect_identical(
    sitemapr_test_ns$report_layer_order,
    sitemapr_test_ns$findings_layer_order
  )
})

test_that("robots- and page-layer findings render in the report", {
  # A findings tibble carrying a robots-layer and a page-layer finding (the two
  # layers report_layer_order used to omit). Both must reach the findings
  # section (SITE-lwvktkte).
  findings <- tibble::tibble(
    code = c("ROBOTS_DISALLOWED", "PAGE_NOINDEX"),
    severity = c("warning", "warning"),
    layer = c("robots", "page"),
    subject_type = c("url", "url"),
    subject_ref = c("https://ex.com/blocked", "https://ex.com/hidden"),
    message = c(
      "URL is disallowed by robots.txt.",
      "Page carries a noindex directive."
    ),
    evidence = rep(sitemapr_test_ns$finding_evidence(), 2L),
    mode = c("strict", "strict"),
    is_strict_only = c(FALSE, FALSE),
    remediation_hint = c(NA_character_, NA_character_)
  )
  urls <- report_urls_fixture(loc = "https://ex.com/blocked")

  html <- render_string("robots-page-label", urls = urls, findings = findings)

  expect_match(html, "ROBOTS_DISALLOWED", fixed = TRUE)
  expect_match(html, "PAGE_NOINDEX", fixed = TRUE)
  # The layer headings name each layer.
  expect_match(html, ">robots (", fixed = TRUE)
  expect_match(html, ">page (", fixed = TRUE)
})

# ---- precomputed inputs ------------------------------------------------------

test_that("precomputed urls/findings are consumed without recomputation", {
  urls <- read_sitemap(core_fixture())
  findings <- validate_sitemap(core_fixture())
  # x is only a label here; a bogus path must NOT be read because urls+findings
  # are supplied.
  html <- render_string(
    "my-sitemap-label",
    urls = urls,
    findings = findings
  )
  expect_match(html, "my-sitemap-label", fixed = TRUE) # used as source label
  expect_match(html, "smr-hero", fixed = TRUE)
  expect_match(html, "URL analysis", fixed = TRUE)
})

test_that("precomputed source metadata drives sitemap summary rows", {
  sources <- report_sources_fixture(
    requested_url = c(
      "https://ex.com/index.xml",
      "https://origin.example/redirected.xml",
      "https://ex.com/sitemap.txt",
      "https://ex.com/sitemap.xml.gz",
      "https://ex.com/custom"
    ),
    final_url = c(
      NA_character_,
      "https://ex.com/sitemap.xml",
      "https://ex.com/sitemap.txt",
      "https://ex.com/sitemap.xml.gz",
      "https://ex.com/custom"
    ),
    format = c("xml-sitemapindex", "xml", "text", "gzip", "custom-format")
  )
  urls <- report_urls_fixture(
    loc = c(
      "https://ex.com/docs/a",
      "https://ex.com/feed/item",
      "https://ex.com/archive/item",
      "https://ex.com/custom/item"
    ),
    source_sitemap = sources$final_url[-1L],
    lastmod = c("2024-01-01", NA, NA, NA)
  )
  attr(urls, "sources") <- sources

  html <- render_string(
    "precomputed",
    urls = urls,
    findings = validate_sitemap(core_fixture())
  )

  # The compressed one is a sitemap too. What the last one is, is not known.
  expect_match(html, "1 index, 3 sitemaps", fixed = TRUE)
  expect_match(html, "https://ex.com/index.xml", fixed = TRUE)
  expect_match(html, "Index", fixed = TRUE)
  expect_match(html, "Text", fixed = TRUE)
  expect_match(html, "gzip", fixed = TRUE)
  expect_match(html, "custom-format", fixed = TRUE)
  expect_match(html, "colspan=\"3\"", fixed = TRUE)
  expect_match(html, ">200<", fixed = TRUE)
  expect_match(html, ">100<", fixed = TRUE)
})

test_that("source rows render local fallbacks for missing fetch metrics", {
  sources <- report_sources_fixture(
    requested_url = "https://ex.com/local.xml",
    final_url = NA_character_,
    format = "xml"
  )
  sources$status <- NA_integer_
  sources$bytes <- NA_integer_
  sources$timing <- NA_real_
  urls <- report_urls_fixture(
    loc = "https://ex.com/page",
    source_sitemap = sources$requested_url
  )

  findings <- sitemapr_test_call("empty_findings_contract")
  row <- report_source_rows(urls, sources, findings, sitemaps_unread(findings))

  expect_match(row, "https://ex.com/local.xml", fixed = TRUE)
  expect_match(row, ">local<", fixed = TRUE)
  expect_match(row, "<td class=\"smr-num\">-</td>", fixed = TRUE)
})

test_that("precomputed urls without sources still render fallback summaries", {
  urls <- report_urls_fixture(
    loc = c("https://ex.com/a", "https://ex.com/b"),
    source_sitemap = c("https://ex.com/one.xml", "https://ex.com/two.xml"),
    lastmod = c("2024-01-01", NA)
  )

  html <- render_string(
    "source-less",
    urls = urls,
    findings = validate_sitemap(core_fixture())
  )

  expect_match(html, "2 sitemaps", fixed = TRUE)
  expect_match(html, "smr-card-num smr-warn", fixed = TRUE)
  expect_match(html, ">50%<", fixed = TRUE)
  expect_no_match(html, ">Sitemaps<", fixed = TRUE)
})

test_that("report sections skip empty trees and URL tables cleanly", {
  empty_urls <- report_urls_fixture(character(0), character(0), numeric(0))
  html_empty <- render_string(
    "empty",
    urls = empty_urls,
    findings = validate_sitemap(core_fixture())
  )
  expect_no_match(html_empty, "URL structure", fixed = TRUE)
  expect_no_match(html_empty, "URL analysis", fixed = TRUE)

  root_only <- report_urls_fixture("https://ex.com", "https://ex.com/root.xml")
  html_root <- render_string(
    "root-only",
    urls = root_only,
    findings = validate_sitemap(core_fixture())
  )
  expect_no_match(html_root, "URL structure", fixed = TRUE)
  expect_match(html_root, "URL analysis", fixed = TRUE)
})

test_that("empty tree nodes and evidence render as absent content", {
  expect_null(report_tree_nodes(character(0)))
  expect_null(report_tree_nodes(c("https://ex.com", "https://ex.com/")))
  expect_null(sitemapr_test_ns$report_evidence_block(NULL))
  expect_null(sitemapr_test_ns$report_evidence_block(list(
    excerpt = NA_character_
  )))
})

test_that("large reports cap tree and URL table rendering", {
  n <- 10001L
  urls <- report_urls_fixture(
    loc = sprintf("https://ex.com/docs/pages/%05d.html", seq_len(n)),
    source_sitemap = "https://ex.com/sitemap.xml"
  )

  html <- render_string(
    "large",
    urls = urls,
    findings = validate_sitemap(core_fixture())
  )

  expect_match(
    html,
    "Tree built from the first 10,000 of 10,001 URLs.",
    fixed = TRUE
  )
  expect_match(
    html,
    "Showing the first 1,000 of 10,001 URLs.",
    fixed = TRUE
  )
  expect_match(html, "smr-tree-node", fixed = TRUE)
})

test_that("custom titles and evidence locations are rendered", {
  findings <- validate_sitemap(findings_fixture())
  findings$evidence[[1L]] <- list(
    excerpt = "bad priority",
    line = 3L,
    column = 9L
  )

  html <- render_string(
    "with-finding",
    urls = read_sitemap(findings_fixture()),
    findings = findings,
    title = "Custom sitemap report"
  )

  expect_match(html, "<title>Custom sitemap report</title>", fixed = TRUE)
  expect_match(html, "bad priority", fixed = TRUE)
  expect_match(html, "line 3, col 9", fixed = TRUE)
})

test_that("evidence locations omit the column when it is absent", {
  block <- as.character(sitemapr_test_ns$report_evidence_block(list(
    excerpt = "bad priority",
    line = 3L,
    column = NA_integer_
  )))

  expect_match(block, "line 3", fixed = TRUE)
  expect_no_match(block, "col", fixed = TRUE)
})

test_that("the source label appears in the hero and the document title", {
  html <- render_string(core_fixture())
  expect_match(html, "<title>Sitemap report", fixed = TRUE)
  expect_match(html, "smr-hero-source", fixed = TRUE)
})

# ---- input validation --------------------------------------------------------

test_that("a non-scalar or empty input raises sitemapr_bad_input", {
  expect_error(report_sitemap(c("a", "b")), class = "sitemapr_bad_input")
  expect_error(report_sitemap(character(0)), class = "sitemapr_bad_input")
  expect_error(report_sitemap(NA_character_), class = "sitemapr_bad_input")
  expect_error(report_sitemap(""), class = "sitemapr_bad_input")
})

# ---- accepts a sitemap_audit object ------------------------------------------

test_that("report_sitemap() accepts a sitemap_audit matching two-call path", {
  f <- core_fixture()
  audit <- audit_sitemap(f)

  from_audit <- render_string(f, audit = audit)
  two_call <- render_string(
    f,
    urls = read_sitemap(f),
    findings = validate_sitemap(f)
  )

  expect_identical(from_audit, two_call)
})

test_that("a report reads its source once, at the pace of the throttle", {
  net <- scripted_net(list(
    "https://a.test/i.xml" = net_answer(
      index_xml(c("https://a.test/s.xml", "https://a.test/gone.xml")),
      "application/xml"
    ),
    "https://a.test/s.xml" = net_sitemap("https://a.test/1"),
    "https://a.test/gone.xml" = net_answer("", status = 404L)
  ))
  url <- "https://a.test/i.xml"
  suppressWarnings(render_string(url))
  asked <- c(url, "https://a.test/s.xml", "https://a.test/gone.xml")
  expect_identical(net$asked(), asked)
  # One that cannot be read is an error, as for read_sitemap().
  cnd <- expect_error(
    render_string("https://a.test/gone.xml"),
    class = "sitemapr_http_error"
  )
  expect_identical(cnd$source, "https://a.test/gone.xml")
})

test_that("the row of an archive counts its URLs and its sitemaps (#155)", {
  members <- list(a.xml = urlset_xml("https://a.test/1"))
  html <- render_string(op_file(op_gzip(op_tar(members)), ".tar.gz"))
  text <- gsub("\\s+", " ", gsub("<[^>]*>", " ", html))
  expect_match(text, " 1 URLs 1 sitemap ", fixed = TRUE)
  expect_match(text, ".tar.gz tar local 1 ", fixed = TRUE)
})

test_that("an explicit urls/findings still wins over a supplied audit", {
  f <- findings_fixture()
  audit <- audit_sitemap(f)
  # A distinct urls override must be honored over the audit's own rows.
  override <- read_sitemap(core_fixture())

  html <- render_string(f, audit = audit, urls = override)
  # The override's URLs (from the core fixture) appear; the audit rows do not
  # replace them.
  expect_match(html, "smr-url-table", fixed = TRUE)
  expect_identical(
    html,
    render_string(f, urls = override, findings = audit_findings(audit))
  )
})

test_that("a feed source gets its own format label", {
  expect_identical(report_format_label("feed"), "RSS/Atom")
})

# ---- remediation_hint / context / ruleset / provenance (SITE-vivdhofe) -------

# One assembled finding, optionally carrying the producer columns the renderer
# had been dropping. `ruleset = NULL` yields the schema-v1 baseline shape.
viv_row <- function(spec = NULL, ...) {
  f <- build_findings(
    layer = "protocol",
    code = "PROTOCOL_URL_OUT_OF_SCOPE",
    severity = "warning",
    subject_type = "entry",
    subject_ref = "https://e.com/s.xml#entry:1",
    message = "a finding",
    excerpt = "<loc>x</loc>",
    is_strict_only = FALSE
  )
  extra <- list(...)
  for (nm in names(extra)) {
    f[[nm]] <- extra[[nm]]
  }
  out <- assemble_findings(list(f), "strict", ruleset = spec)
  as.character(report_finding_row(list(row = out[1, ], count = 1L)))
}

viv_spec <- function(engine = "google") {
  findings_ruleset_spec(engine, ruleset_context())
}

test_that("a baseline (schema v1) run renders without the additive blocks", {
  html <- viv_row()

  # The four additive columns are absent entirely on baseline; the renderer
  # must tolerate that rather than erroring or emitting empty furniture.
  expect_false(grepl("smr-badge", html, fixed = TRUE))
  expect_false(grepl("smr-context", html, fixed = TRUE))
  expect_false(grepl("smr-hint", html, fixed = TRUE))
  # The pre-existing cells are untouched.
  expect_match(html, "PROTOCOL_URL_OUT_OF_SCOPE", fixed = TRUE)
  expect_match(html, "smr-evidence", fixed = TRUE)
})

test_that("a remediation hint renders on a baseline run too", {
  # remediation_hint is pinned column 10 of schema v1, not one of the additive
  # four, so it must render with no engine overlay in play.
  html <- viv_row(remediation_hint = "unblock the URL in robots.txt")

  expect_match(html, "smr-hint", fixed = TRUE)
  expect_match(html, "unblock the URL in robots.txt", fixed = TRUE)
})

test_that("an all-NA remediation hint emits nothing", {
  expect_false(grepl(
    "smr-hint",
    viv_row(remediation_hint = NA_character_),
    fixed = TRUE
  ))
  expect_false(grepl("smr-hint", viv_row(remediation_hint = ""), fixed = TRUE))
})

test_that("the ruleset badge shows the engine and its revision", {
  html <- viv_row(viv_spec("google"))

  expect_match(html, "smr-ruleset", fixed = TRUE)
  expect_match(html, "google @ ", fixed = TRUE)
  expect_match(html, ruleset_revision("google"), fixed = TRUE)
})

test_that("executable and diagnostic provenance are visually distinct", {
  exec <- viv_row(viv_spec(), provenance = "documented")
  diag <- viv_row(viv_spec(), provenance = "documentation_gap")

  expect_match(exec, "smr-prov-exec", fixed = TRUE)
  expect_false(grepl("smr-prov-diag", exec, fixed = TRUE))

  expect_match(diag, "smr-prov-diag", fixed = TRUE)
  expect_false(grepl("smr-prov-exec", diag, fixed = TRUE))
  # ADR-009 0: a diagnostic finding must not read as a hard verdict, so the
  # distinction survives for a reader who never sees the color.
  expect_match(diag, "(diagnostic)", fixed = TRUE)
  expect_match(diag, "never fails under this ruleset", fixed = TRUE)
})

test_that("every documented provenance value classifies", {
  executable <- c("documented", "inherited_protocol", "application_choice")
  diagnostic <- c(
    "inferred",
    "documentation_gap",
    "documentation_conflict",
    "advisory"
  )
  for (p in executable) {
    expect_match(viv_row(viv_spec(), provenance = p), "smr-prov-exec", info = p)
  }
  for (p in diagnostic) {
    expect_match(viv_row(viv_spec(), provenance = p), "smr-prov-diag", info = p)
  }
})

test_that("the context block lists every field and collapses by default", {
  html <- viv_row(
    viv_spec(),
    context = list(list(status_code = 404L, page_outcome = "usable_body"))
  )

  expect_match(html, "<details", fixed = TRUE)
  expect_match(html, "smr-context", fixed = TRUE)
  expect_match(html, "status_code", fixed = TRUE)
  expect_match(html, "404", fixed = TRUE)
  expect_match(html, "page_outcome", fixed = TRUE)
  expect_match(html, "usable_body", fixed = TRUE)
  # The ruleset context is merged in by the stamp, so the count covers both.
  expect_match(html, "context (6 fields)", fixed = TRUE)
})

test_that("context values render for vectors and empty entries alike", {
  expect_identical(report_context_value(c("a", "b")), "a, b")
  expect_identical(report_context_value(NULL), "--")
  expect_identical(report_context_value(character(0)), "--")
})

test_that("an unnamed or empty context emits no block", {
  expect_null(report_context_block(NULL))
  expect_null(report_context_block(list()))
  expect_null(report_context_block(list("unnamed")))
})

test_that("a ruleset with no published revision still badges", {
  # ruleset_revision() can be NA for an overlay with no published revision;
  # the badge then names the engine alone rather than "engine @ NA".
  html <- as.character(report_ruleset_badge("google", NA_character_))

  expect_match(html, "smr-ruleset", fixed = TRUE)
  expect_match(html, ">google<", fixed = TRUE)
  expect_false(grepl("@", html, fixed = TRUE))
  expect_null(report_ruleset_badge(NA_character_, "2026-07-16"))
  expect_null(report_ruleset_badge(NULL, "2026-07-16"))
})

test_that("a context whose names are all blank emits no block", {
  expect_null(report_context_block(stats::setNames(list(1L), "")))
})

test_that("a missing provenance emits no badge", {
  expect_null(report_provenance_badge(NULL))
  expect_null(report_provenance_badge(NA_character_))
})

# ---- real vs post-cap counts (SITE-tudzmegl) ---------------------------------

# `n` synthetic findings under one code, assembled so the per-code cap runs.
cnt_findings <- function(..., cap = NULL) {
  parts <- lapply(list(...), function(p) {
    # A code given twice needs other URLs, or the two parts are one finding.
    loc <- sprintf("https://e.com/p/%04d", seq_len(p$n) + max(0L, p$from))
    build_findings(
      layer = "robots",
      subject_type = "page-url",
      code = rep(p$code, p$n),
      severity = rep(p$severity, p$n),
      subject_ref = paste0("https://e.com/s.xml#page-url:", loc),
      message = paste("disallowed:", loc),
      excerpt = loc,
      is_strict_only = rep(FALSE, p$n)
    )
  })
  if (!is.null(cap)) {
    withr::local_options(list(sitemapr.max_findings_per_code = cap))
  }
  findings_cap_per_code(assemble_findings(parts, "strict"))
}

cnt_part <- function(n, code = "ROBOTS_DISALLOWED", severity = "warning") {
  list(n = n, code = code, severity = severity)
}

cnt_samples <- function(findings, layer = "robots") {
  sev_rank <- stats::setNames(
    seq_along(report_severity_levels),
    report_severity_levels
  )
  sub <- findings[findings$layer == layer, , drop = FALSE]
  report_finding_samples(sub, sev_rank, findings_precap_levels(findings))
}

test_that("a capped code reports its REAL count, not the surviving rows", {
  # The count is the one number a reader uses to size a problem; showing 100 for
  # a code that fired 5,000 times understates it by two orders of magnitude.
  s <- cnt_samples(cnt_findings(cnt_part(5000L)))

  expect_length(s, 1L)
  expect_identical(s[[1L]]$count, 5000L)
  expect_identical(s[[1L]]$shown, 100L)
})

test_that("an uncapped code still reports its row count", {
  s <- cnt_samples(cnt_findings(cnt_part(7L)))
  expect_identical(s[[1L]]$count, 7L)
  expect_identical(s[[1L]]$shown, 7L)
})

test_that("two capped codes are ranked by their real counts, not by the cap", {
  # Both cap to the same number of rows, so post-cap they TIE and their relative
  # order is lost. The cap cannot INVERT the ranking -- a capped code shows
  # exactly the cap and nothing can show more -- but it does flatten it.
  findings <- cnt_findings(
    cnt_part(101L, "ROBOTS_DISALLOWED"),
    cnt_part(5000L, "ROBOTS_INDETERMINATE", "warning")
  )
  s <- cnt_samples(findings)

  expect_identical(
    vapply(s, function(x) x$row$code, character(1)),
    c("ROBOTS_INDETERMINATE", "ROBOTS_DISALLOWED")
  )
  expect_identical(vapply(s, function(x) x$count, integer(1)), c(5000L, 101L))
  # Same rows behind each, which is exactly why row counts cannot order them.
  expect_identical(vapply(s, function(x) x$shown, integer(1)), c(100L, 100L))
})

test_that("severity still outranks the count", {
  findings <- cnt_findings(
    cnt_part(5000L, "ROBOTS_DISALLOWED", "warning"),
    cnt_part(3L, "ROBOTS_INDETERMINATE", "error")
  )
  s <- cnt_samples(findings)
  expect_identical(s[[1L]]$row$severity, "error")
})

test_that("a code with two levels gets a row and a count for each", {
  code <- "PROTOCOL_VIDEO_FIELD_INVALID"
  findings <- cnt_findings(
    cnt_part(3L, code, "error"),
    list(n = 200L, code = code, severity = "warning", from = 1000L)
  )
  s <- cnt_samples(findings)
  expect_identical(
    vapply(s, function(x) x$row$severity, character(1)),
    c("error", "warning")
  )
  expect_identical(vapply(s, function(x) x$count, integer(1)), c(3L, 200L))
  expect_identical(vapply(s, function(x) x$shown, integer(1)), c(3L, 97L))
})

test_that("the cap leaves a row of every level a code fired at", {
  code <- "PROTOCOL_VIDEO_FIELD_INVALID"
  for (cap in c(1L, 2L, 100L)) {
    findings <- cnt_findings(
      cnt_part(480L, code, "error"),
      list(n = 5L, code = code, severity = "warning", from = 1000L),
      cap = cap
    )
    expect_identical(sum(findings$code == code), max(cap, 2L))
    s <- cnt_samples(findings)
    expect_identical(vapply(s, function(x) x$count, integer(1)), c(480L, 5L))
    counts <- report_severity_counts(findings)
    expect_identical(unname(counts), c(0L, 480L, 5L, 1L))
  }
})

test_that("a cap that cuts nothing leaves no trace", {
  code <- "PROTOCOL_VIDEO_FIELD_INVALID"
  findings <- cnt_findings(
    cnt_part(1L, code, "error"),
    list(n = 1L, code = code, severity = "warning", from = 1000L),
    cap = 1L
  )
  expect_identical(findings$severity, c("error", "warning"))
  expect_null(findings_precap_levels(findings))
})

test_that("the counts of a filtered table cover only what is left in it", {
  findings <- cnt_findings(
    cnt_part(480L),
    cnt_part(5L, "ROBOTS_INDETERMINATE", "error")
  )
  left <- findings[findings$severity == "error", ]
  tally <- findings_precap_levels(left)
  expect_identical(tally$level, "ROBOTS_DISALLOWED warning")
  expect_identical(unname(report_severity_counts(left)), c(0L, 5L, 0L, 0L))
  expect_identical(
    report_real_total(left, findings_precap_levels(left)),
    5L
  )
  # Three rows of the capped code are three findings, not 480.
  some <- findings[findings$code == "ROBOTS_DISALLOWED", ][1:3, ]
  expect_identical(cnt_samples(some)[[1L]]$count, 3L)
  # The code left whole still has its real count.
  whole <- findings[findings$code == "ROBOTS_DISALLOWED", ]
  expect_identical(cnt_samples(whole)[[1L]]$count, 480L)
})

test_that("the severity counts include the rows the cap left out", {
  findings <- cnt_findings(
    cnt_part(5000L),
    cnt_part(7L, "ROBOTS_INDETERMINATE", "info")
  )
  counts <- report_severity_counts(findings)
  # One info is the REPORT_TRUNCATED row, as in the section's total.
  expect_identical(
    counts,
    c(fatal = 0L, error = 0L, warning = 5000L, info = 8L)
  )
  expect_identical(
    sum(counts),
    report_real_total(findings, findings_precap_levels(findings))
  )
  expect_identical(
    report_status(findings)$label,
    "No errors in these findings (5,000 warnings, 8 infos)"
  )
  plain <- report_severity_counts(cnt_findings(cnt_part(4L)))
  expect_identical(plain[["warning"]], 4L)
})

test_that("a sampled count label discloses the gap; an exact one does not", {
  expect_identical(
    report_count_label(list(count = 5000L, shown = 100L)),
    "5,000 total (showing 100)"
  )
  expect_identical(report_count_label(list(count = 7L, shown = 7L)), "7 total")
  # A hand-built sample carries no `shown`, so there is nothing to disclose.
  expect_identical(report_count_label(list(count = 7L)), "7 total")
})

test_that("the layer and section totals count omitted rows too", {
  findings <- cnt_findings(cnt_part(5000L))
  levels <- findings_precap_levels(findings)
  sub <- findings[findings$layer == "robots", , drop = FALSE]

  expect_identical(report_real_total(sub, levels), 5000L)
  # The whole report adds the rollup row itself: 5,000 + 1.
  expect_identical(report_real_total(findings, levels), 5001L)
  # With nothing capped the real total is just the row count.
  plain <- cnt_findings(cnt_part(4L))
  expect_identical(
    report_real_total(plain, findings_precap_levels(plain)),
    4L
  )
})

test_that("the rendered report shows the real total for a capped code", {
  # End to end through validate_sitemap(): the tally has to survive the
  # assembler's 10-column re-impose to reach the renderer at all.
  path <- withr::local_tempfile(fileext = ".xml")
  writeLines(
    paste0(
      '<urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">',
      paste(
        sprintf(
          "<url><loc>https://example.com/p%d</loc>%s</url>",
          seq_len(6L),
          "<priority>7.5</priority>"
        ),
        collapse = ""
      ),
      "</urlset>"
    ),
    path
  )
  withr::local_options(list(sitemapr.max_findings_per_code = 2L))

  findings <- validate_sitemap(path)
  expect_identical(
    findings_precap_totals(findings)[["PROTOCOL_PRIORITY_OUT_OF_RANGE"]],
    6L
  )

  html <- render_string(path)
  expect_match(html, "6 total (showing 2)", fixed = TRUE)
  expect_false(grepl(">2 total<", html, fixed = TRUE))
})
