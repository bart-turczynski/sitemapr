# Unit tests for validate_sitemap() (Layer F entry point; SITE-ynxpeikq).
#
# Offline only: local fixtures for every branch, plus an in-memory text fixture
# for the over-long-line case. No real network is touched.

# The 10-column findings contract, in order.
# httr2 serves the mocked responses (Suggests).
skip_if_not_installed("httr2")

contract_cols <- c(
  "code",
  "severity",
  "layer",
  "subject_type",
  "subject_ref",
  "message",
  "evidence",
  "mode",
  "is_strict_only",
  "remediation_hint"
)

fixture <- function(name) test_path("fixtures", name)

test_that("a valid urlset yields zero findings", {
  out <- validate_sitemap(fixture("valid-minimal.xml"))
  expect_s3_class(out, "tbl_df")
  expect_named(out, contract_cols)
  expect_identical(nrow(out), 0L)
})

test_that("every branch returns the full 10-column contract", {
  out <- validate_sitemap(fixture("urlset-duplicate-loc.xml"))
  expect_named(out, contract_cols)
})

test_that("a duplicate loc yields a PROTOCOL_DUPLICATE_LOC finding", {
  out <- validate_sitemap(fixture("urlset-duplicate-loc.xml"))
  expect_true("PROTOCOL_DUPLICATE_LOC" %in% out$code)
  row <- out[out$code == "PROTOCOL_DUPLICATE_LOC", ]
  expect_identical(row$layer, "protocol")
  expect_identical(row$severity, "warning")
})

test_that("a schema-invalid urlset is an error in strict mode", {
  out <- validate_sitemap(fixture("schema-invalid-urlset.xml"), mode = "strict")
  schema <- out[out$code == "SCHEMA_INVALID", ]
  expect_gt(nrow(schema), 0L)
  expect_true(all(schema$severity == "error"))
})

test_that("a schema-invalid urlset is downgraded to warning in non-strict", {
  out <- validate_sitemap(
    fixture("schema-invalid-urlset.xml"),
    mode = "non-strict"
  )
  schema <- out[out$code == "SCHEMA_INVALID", ]
  expect_gt(nrow(schema), 0L)
  expect_true(all(schema$severity == "warning"))
})

test_that("an unsupported root yields UNSUPPORTED_ROOT", {
  out <- validate_sitemap(fixture("unsupported-root.xml"))
  expect_true("UNSUPPORTED_ROOT" %in% out$code)
  row <- out[out$code == "UNSUPPORTED_ROOT", ]
  expect_identical(row$layer, "classification")
})

test_that("a long text-sitemap line yields PROTOCOL_TEXT_URL_TOO_LONG", {
  long_url <- paste0(
    "https://example.com/",
    strrep("a", 2100L)
  )
  path <- withr::local_tempfile(fileext = ".txt")
  writeLines(c("https://example.com/", long_url), path)

  out <- validate_sitemap(path)
  expect_true("PROTOCOL_TEXT_URL_TOO_LONG" %in% out$code)
})

test_that("a UTF-8 BOM on a text sitemap yields no spurious findings", {
  path <- withr::local_tempfile(fileext = ".txt")
  writeBin(
    c(
      as.raw(c(0xEF, 0xBB, 0xBF)),
      charToRaw("https://example.com/a\nhttps://example.com/b\n")
    ),
    path
  )

  out <- validate_sitemap(path)
  # Before the BOM strip the first line read as U+FEFF + "https://…", which
  # tripped PROTOCOL_URL_NOT_ABSOLUTE on an otherwise conformant document.
  expect_false("PROTOCOL_URL_NOT_ABSOLUTE" %in% out$code)
  # The mark's own presence is reported (`info`, and only that) — a fact about
  # the document, not a fault. It is the SPURIOUS findings that must be absent.
  expect_identical(out$code, "ENCODING_BOM_DETECTED")
  expect_identical(out$severity, "info")
})

# Serve an index whose single child <loc> is fetched offline and its body
# supplied by the test; returns the mock function.
vs_feed_index_mock <- function(
  child_body,
  child = "https://example.com/feed.xml"
) {
  root <- "https://example.com/sitemap.xml"
  index_body <- paste0(
    "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n",
    "<sitemapindex xmlns=\"http://www.sitemaps.org/schemas/sitemap/0.9\">\n",
    "  <sitemap><loc>",
    child,
    "</loc></sitemap>\n",
    "</sitemapindex>\n"
  )
  map <- list()
  map[[root]] <- index_body
  map[[child]] <- child_body
  function(req) {
    body <- map[[req$url]]
    if (is.null(body)) {
      return(httr2::response(status_code = 404, url = req$url))
    }
    httr2::response(
      status_code = 200,
      url = req$url,
      headers = list("Content-Type" = "application/xml; charset=UTF-8"),
      body = charToRaw(body)
    )
  }
}

test_that("a sitemapindex RSS 2.0 child parses into rows (offline)", {
  # A supported feed dialect is no longer UNSUPPORTED_FEED: it parses into rows
  # that reach the protocol layer. The item's non-absolute link surfaces a
  # PROTOCOL_URL_NOT_ABSOLUTE finding attributed to the feed child, proving the
  # rows flowed through.
  rss_body <- paste0(
    "<?xml version=\"1.0\"?>\n",
    "<rss version=\"2.0\"><channel><title>Feed</title>",
    "<item><link>not-an-absolute-url</link></item>",
    "</channel></rss>\n"
  )
  httr2::local_mocked_responses(vs_feed_index_mock(rss_body))

  out <- validate_sitemap("https://example.com/sitemap.xml")
  expect_named(out, contract_cols)
  expect_false("UNSUPPORTED_FEED" %in% out$code)
  expect_true("PROTOCOL_URL_NOT_ABSOLUTE" %in% out$code)
})

test_that("a sitemapindex unsupported feed child yields UNSUPPORTED_FEED", {
  # A <feed> in a non-Atom namespace sniffs as "feed" but parse_feed() rejects
  # it: this is the only path that still emits UNSUPPORTED_FEED.
  bad_feed <- paste0(
    "<feed xmlns=\"http://example.com/not-atom\">",
    "<entry><link href=\"https://example.com/x\"/></entry></feed>"
  )
  httr2::local_mocked_responses(vs_feed_index_mock(bad_feed))

  out <- validate_sitemap("https://example.com/sitemap.xml")
  expect_named(out, contract_cols)
  expect_true("UNSUPPORTED_FEED" %in% out$code)
  row <- out[out$code == "UNSUPPORTED_FEED", ]
  expect_identical(nrow(row), 1L)
  expect_identical(row$layer, "classification")
  expect_identical(row$subject_type, "index-child")
  # An unsupported child never fails the whole run.
  expect_false(row$severity == "fatal")
})

test_that("validation is deterministic for a fixture and mode", {
  a <- validate_sitemap(fixture("urlset-duplicate-loc.xml"), mode = "strict")
  b <- validate_sitemap(fixture("urlset-duplicate-loc.xml"), mode = "strict")
  expect_identical(a, b)
})

test_that("a submitted-list validation combines deduplicated source findings", {
  out <- validate_sitemaps(c(
    fixture("urlset-duplicate-loc.xml"),
    fixture("priority-out-of-range.xml"),
    fixture("urlset-duplicate-loc.xml")
  ))

  expect_named(out, contract_cols)
  expect_true("PROTOCOL_DUPLICATE_LOC" %in% out$code)
  expect_true("PROTOCOL_PRIORITY_OUT_OF_RANGE" %in% out$code)
  duplicate_rows <- out[out$code == "PROTOCOL_DUPLICATE_LOC", ]
  expect_identical(nrow(duplicate_rows), 1L)
})

test_that("a submitted-list validation records source failures as findings", {
  missing <- file.path(tempdir(), "sitemapr-missing-submitted-list.xml")
  if (file.exists(missing)) {
    unlink(missing)
  }

  out <- validate_sitemap(c(fixture("valid-minimal.xml"), missing))

  expect_named(out, contract_cols)
  expect_identical(out$code, "FETCH_FAILED")
  expect_identical(out$layer, "fetch")
  expect_match(out$subject_ref, "sitemapr-missing-submitted-list.xml")
})

test_that("a missing Windows absolute path is a source failure, not an abort", {
  # SITE-oexcvvbn: a drive-letter or UNC path that does not exist must reach
  # the read layer as a local file (and fail there) on every platform, rather
  # than be parsed as a bare host and abort with sitemapr_input_parse_error.
  for (missing in c(
    "C:\\sitemapr-no-such-dir\\missing-sitemap.xml",
    "\\\\fileserver\\share\\missing-sitemap.xml"
  )) {
    out <- suppressWarnings(
      validate_sitemap(c(fixture("valid-minimal.xml"), missing))
    )

    expect_named(out, contract_cols)
    expect_identical(out$code, "FETCH_FAILED")
    expect_identical(out$layer, "fetch")
    expect_match(out$subject_ref, "missing-sitemap.xml", fixed = TRUE)
  }
})

# An httr2 mock dispatching on request URL via a named body map; unknown URLs
# 404. Mirrors the feed-child test's local helper, served as application/xml.
mock_by_url <- function(map) {
  function(req) {
    body <- map[[req$url]]
    if (is.null(body)) {
      return(httr2::response(status_code = 404L, url = req$url))
    }
    httr2::response(
      status_code = 200L,
      url = req$url,
      headers = list("Content-Type" = "application/xml; charset=UTF-8"),
      body = charToRaw(body)
    )
  }
}

urlset_body <- function(...) {
  locs <- vapply(
    c(...),
    function(u) sprintf("<url><loc>%s</loc></url>", u),
    character(1)
  )
  paste0(
    "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n",
    "<urlset xmlns=\"http://www.sitemaps.org/schemas/sitemap/0.9\">",
    paste(locs, collapse = ""),
    "</urlset>"
  )
}

index_body <- function(...) {
  locs <- vapply(
    c(...),
    function(u) sprintf("<sitemap><loc>%s</loc></sitemap>", u),
    character(1)
  )
  paste0(
    "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n",
    "<sitemapindex xmlns=\"http://www.sitemaps.org/schemas/sitemap/0.9\">",
    paste(locs, collapse = ""),
    "</sitemapindex>"
  )
}

test_that("an invalid `x` raises sitemapr_bad_input", {
  expect_error(validate_sitemap(character(0)), class = "sitemapr_bad_input")
  expect_error(validate_sitemap(NA_character_), class = "sitemapr_bad_input")
  expect_error(validate_sitemap(""), class = "sitemapr_bad_input")
  expect_error(validate_sitemap(42), class = "sitemapr_bad_input")
})

test_that("a 404 source raises sitemapr_entrypoint_error, never a finding", {
  httr2::local_mocked_responses(function(req) {
    httr2::response(status_code = 404L, url = req$url)
  })
  suppressWarnings(
    expect_error(
      validate_sitemap("https://example.com/missing.xml"),
      class = "sitemapr_entrypoint_error"
    )
  )
})

test_that("an unreachable single URL source aborts with a transport error", {
  httr2::local_mocked_responses(function(req) {
    rlang::abort("Could not connect", class = c("httr2_failure", "httr2_error"))
  })
  expect_error(
    validate_sitemap("https://example.com/sitemap.xml"),
    "https://example.com/sitemap.xml failed at the connection level",
    fixed = TRUE,
    class = "sitemapr_transport_error"
  )
})

test_that("a missing single local file aborts with sitemapr_local_read_error", {
  # SITE-acedgjgj: a classed condition naming the path, not base R's bare
  # "cannot open the connection" plus a leaked file() warning. The drive-letter
  # path reaches the read layer on every platform (SITE-oexcvvbn).
  for (missing in c(
    "/sitemapr-no-such-dir/missing-sitemap.xml",
    "C:/sitemapr-no-such-dir/missing-sitemap.xml"
  )) {
    expect_no_warning(
      cnd <- expect_error(
        validate_sitemap(missing),
        class = "sitemapr_local_read_error"
      )
    )
    expect_identical(cnd$path, missing)
    expect_identical(
      conditionMessage(cnd),
      sprintf(
        "Local sitemap file %s does not exist or is not readable.",
        missing
      )
    )
  }
})

test_that("an HTML masquerade source yields UNSUPPORTED_HTML_MASQUERADE", {
  out <- validate_sitemap(fixture("html-masquerade.html"))
  expect_named(out, contract_cols)
  expect_true("UNSUPPORTED_HTML_MASQUERADE" %in% out$code)
  row <- out[out$code == "UNSUPPORTED_HTML_MASQUERADE", ]
  expect_identical(row$layer, "classification")
})

test_that("a gzip-compressed urlset is transparently decompressed", {
  # Real gzip-container bytes (1f 8b magic). memCompress(., "gzip") emits a raw
  # zlib stream the sniffer does not recognize, so gzfile() is used instead.
  tf <- withr::local_tempfile()
  con <- gzfile(tf, "wb")
  writeBin(charToRaw(urlset_body("https://example.com/page/1")), con)
  close(con)
  gz <- readBin(tf, what = "raw", n = file.info(tf)$size)
  httr2::local_mocked_responses(function(req) {
    httr2::response(
      status_code = 200L,
      url = req$url,
      headers = list("Content-Type" = "application/gzip"),
      body = gz
    )
  })
  out <- validate_sitemap("https://example.com/sitemap.xml.gz")
  expect_named(out, contract_cols)
  expect_identical(nrow(out), 0L)
})

test_that("a local sitemapindex is schema-checked without expansion", {
  # A local file has no origin URL, so children are never fetched: the index
  # branch returns the schema part only (no INDEX_* or protocol findings).
  out <- validate_sitemap(fixture("valid-index.xml"))
  expect_named(out, contract_cols)
  expect_false(any(startsWith(out$code, "INDEX_")))
})

test_that("an index cycle yields an INDEX_CYCLE_DETECTED error finding", {
  root <- "https://example.com/index-a.xml"
  b <- "https://example.com/index-b.xml"
  map <- list()
  map[[root]] <- index_body(b)
  map[[b]] <- index_body(root)

  httr2::local_mocked_responses(mock_by_url(map))
  out <- validate_sitemap(root)
  expect_named(out, contract_cols)
  expect_true("INDEX_CYCLE_DETECTED" %in% out$code)
  row <- out[out$code == "INDEX_CYCLE_DETECTED", ]
  expect_identical(row$layer, "index-expansion")
  expect_identical(row$severity, "error")
  expect_identical(row$subject_type, "index-child")
})

# The finding code never comes from text that holds a URL (#62).
both_index_findings <- function(root) {
  list(
    validate = validate_sitemap(root),
    audit = audit_findings(audit_sitemap(root))
  )
}

index_event_codes <- function(findings) {
  sort(findings$code[startsWith(findings$layer, "index-")])
}

test_that("a nested index with \"cycle\" in its URL is not a cycle", {
  root <- "https://example.com/index.xml"
  leaf <- "https://example.com/leaf.xml"
  for (path in c("shop/index.xml", "bicycles/index.xml")) {
    nested <- paste0("https://example.com/", path)
    map <- list()
    map[[root]] <- index_body(nested)
    map[[nested]] <- index_body(leaf)
    map[[leaf]] <- urlset_body("https://example.com/p1")
    httr2::local_mocked_responses(mock_by_url(map))

    for (out in both_index_findings(root)) {
      expect_identical(index_event_codes(out), "SITEMAP_INDEX_NESTED")
      checks <- findings_source_checks(out)
      checks <- checks[checks$source == nested, ]
      expect_identical(
        checks$reason[checks$code == "PROTOCOL_URL_OUT_OF_SCOPE"],
        "Index lists sitemaps, not pages"
      )
    }
  }
})

test_that("a capped index with \"cycle\" in its URL is not a cycle", {
  withr::local_options(sitemapr.max_index_children = 1L)
  children <- c("https://example.com/a.xml", "https://example.com/b.xml")
  for (path in c("plain.xml", "bicycle.xml")) {
    root <- paste0("https://example.com/", path)
    map <- list()
    map[[root]] <- index_body(children)
    map[[children[[1L]]]] <- urlset_body("https://example.com/p1")
    httr2::local_mocked_responses(mock_by_url(map))

    for (out in both_index_findings(root)) {
      expect_identical(index_event_codes(out), "INDEX_CHILD_COUNT_EXCEEDED")
    }
  }
})

test_that("a failed child is not refused because its URL says so", {
  root <- "https://example.com/index.xml"
  child <- "https://example.com/refused by the fetch policy.xml"
  map <- list()
  map[[root]] <- index_body(child)
  httr2::local_mocked_responses(mock_by_url(map))

  for (out in suppressWarnings(both_index_findings(root))) {
    expect_identical(out$code[out$layer == "fetch"], "FETCH_FAILED")
  }
})

test_that("a cycle between indexes with other event words is a cycle", {
  root <- "https://example.com/children.xml"
  b <- "https://example.com/b.xml"
  map <- list()
  map[[root]] <- index_body(b)
  map[[b]] <- index_body(root)
  httr2::local_mocked_responses(mock_by_url(map))

  for (out in both_index_findings(root)) {
    expect_identical(
      index_event_codes(out),
      c("INDEX_CYCLE_DETECTED", "SITEMAP_INDEX_NESTED")
    )
  }
})

test_that("a nested index warns SITEMAP_INDEX_NESTED and expands leaf rows", {
  root <- "https://example.com/index.xml"
  nested <- "https://example.com/nested-index.xml"
  leaf <- "https://example.com/leaf.xml"
  map <- list()
  map[[root]] <- index_body(nested)
  map[[nested]] <- index_body(leaf)
  # A leaf urlset with a duplicate loc so the protocol layer over the expanded
  # rows fires a recognizable finding (exercises the index protocol branch).
  map[[leaf]] <- urlset_body(
    "https://example.com/p1",
    "https://example.com/p1"
  )

  httr2::local_mocked_responses(mock_by_url(map))
  out <- validate_sitemap(root)
  expect_named(out, contract_cols)

  nested_row <- out[out$code == "SITEMAP_INDEX_NESTED", ]
  expect_gt(nrow(nested_row), 0L)
  expect_true(all(nested_row$severity == "warning"))
  # The expanded leaf rows reached the protocol producer.
  expect_true("PROTOCOL_DUPLICATE_LOC" %in% out$code)
})

test_that("expanded index leaf rows are scoped to their source sitemap", {
  root <- "https://example.com/sitemap/sitemap.xml"
  leaf <- "https://example.com/sitemap.xml"
  map <- list()
  map[[root]] <- index_body(leaf)
  map[[leaf]] <- urlset_body("https://example.com/page")

  httr2::local_mocked_responses(mock_by_url(map))
  out <- validate_sitemap(root)

  expect_named(out, contract_cols)
  expect_false("PROTOCOL_URL_OUT_OF_SCOPE" %in% out$code)
})

test_that("an over-deep index chain yields INDEX_DEPTH_EXCEEDED", {
  root <- "https://example.com/d0.xml"
  d1 <- "https://example.com/d1.xml"
  d2 <- "https://example.com/d2.xml"
  map <- list()
  map[[root]] <- index_body(d1)
  map[[d1]] <- index_body(d2)
  map[[d2]] <- urlset_body("https://example.com/p1")

  httr2::local_mocked_responses(mock_by_url(map))
  out <- validate_sitemap(
    root,
    index_limits = sitemapr_test_call(
      "index_limits",
      max_depth = 1L
    )
  )
  expect_named(out, contract_cols)
  expect_true("INDEX_DEPTH_EXCEEDED" %in% out$code)
  expect_true(all(out$severity[out$code == "INDEX_DEPTH_EXCEEDED"] == "error"))
})

test_that("an over-wide index yields INDEX_CHILD_COUNT_EXCEEDED", {
  root <- "https://example.com/wide.xml"
  a <- "https://example.com/a.xml"
  b <- "https://example.com/b.xml"
  map <- list()
  map[[root]] <- index_body(a, b)
  map[[a]] <- urlset_body("https://example.com/p1")
  map[[b]] <- urlset_body("https://example.com/p2")

  httr2::local_mocked_responses(mock_by_url(map))
  out <- validate_sitemap(
    root,
    index_limits = sitemapr_test_call(
      "index_limits",
      max_children = 1L
    )
  )
  expect_named(out, contract_cols)
  expect_true("INDEX_CHILD_COUNT_EXCEEDED" %in% out$code)
})

test_that("an over-budget sitemap total yields INDEX_TOTAL_SITEMAPS_EXCEEDED", {
  root <- "https://example.com/root.xml"
  a <- "https://example.com/a.xml"
  b <- "https://example.com/b.xml"
  map <- list()
  map[[root]] <- index_body(a, b)
  map[[a]] <- urlset_body("https://example.com/p1")
  map[[b]] <- urlset_body("https://example.com/p2")

  httr2::local_mocked_responses(mock_by_url(map))
  out <- validate_sitemap(
    root,
    index_limits = sitemapr_test_call(
      "index_limits",
      max_total_sitemaps = 1
    )
  )
  expect_named(out, contract_cols)
  expect_true("INDEX_TOTAL_SITEMAPS_EXCEEDED" %in% out$code)
  row <- out[out$code == "INDEX_TOTAL_SITEMAPS_EXCEEDED", ]
  expect_identical(row$layer, "index-expansion")
  # Caller-configured truncation, not a document defect: info, report-scoped,
  # and anchored to the traversal root rather than to whichever child was in
  # hand when the budget ran out (SITE-ppojfsed).
  expect_true(all(row$severity == "info"))
  expect_true(all(row$subject_type == "report"))
  expect_identical(
    row$subject_ref,
    "https://example.com/root.xml#report:traversal-budget"
  )
  expect_false(any(grepl("#index-child:", row$subject_ref, fixed = TRUE)))
  # The child is not lost — it survives as evidence.
  expect_true(nzchar(row$evidence[[1]]$excerpt))
})

test_that("an over-budget URL total yields INDEX_TOTAL_URLS_EXCEEDED", {
  root <- "https://example.com/root.xml"
  a <- "https://example.com/a.xml"
  b <- "https://example.com/b.xml"
  map <- list()
  map[[root]] <- index_body(a, b)
  map[[a]] <- urlset_body("https://example.com/p1")
  map[[b]] <- urlset_body("https://example.com/p2")

  httr2::local_mocked_responses(mock_by_url(map))
  out <- validate_sitemap(
    root,
    index_limits = sitemapr_test_call(
      "index_limits",
      max_total_urls = 1
    )
  )
  expect_named(out, contract_cols)
  expect_true("INDEX_TOTAL_URLS_EXCEEDED" %in% out$code)
  row <- out[out$code == "INDEX_TOTAL_URLS_EXCEEDED", ]
  expect_identical(row$layer, "index-expansion")
  expect_true(all(row$severity == "info"))
  expect_true(all(row$subject_type == "report"))
  expect_identical(
    row$subject_ref,
    "https://example.com/root.xml#report:traversal-budget"
  )
  expect_false(any(grepl("#index-child:", row$subject_ref, fixed = TRUE)))
})

test_that("a budget event and a per-child event stay separately scoped", {
  # The mapper splits on code, so the two subject scopes must coexist in ONE
  # run: a nested-index child earns a per-child finding while the budget stops
  # traversal. Before SITE-ppojfsed both rows were subject_type "index-child"
  # with a child ref, so a consumer could not tell the accusation from the
  # truncation notice.
  root <- "https://example.com/root.xml"
  nested <- "https://example.com/n.xml"
  b <- "https://example.com/b.xml"
  leaf <- "https://example.com/leaf.xml"
  map <- list()
  map[[root]] <- index_body(nested, b)
  map[[nested]] <- index_body(leaf)
  map[[leaf]] <- urlset_body("https://example.com/p1")
  map[[b]] <- urlset_body("https://example.com/p2")

  httr2::local_mocked_responses(mock_by_url(map))
  out <- validate_sitemap(
    root,
    index_limits = sitemapr_test_call("index_limits", max_total_sitemaps = 1)
  )

  # Both events are present — without this the test could pass vacuously.
  expect_true("SITEMAP_INDEX_NESTED" %in% out$code)
  expect_true("INDEX_TOTAL_SITEMAPS_EXCEEDED" %in% out$code)

  child <- out[out$code == "SITEMAP_INDEX_NESTED", ]
  expect_identical(child$subject_type, "index-child")
  expect_identical(
    child$subject_ref,
    paste0(
      "https://example.com/root.xml",
      "#index-child:-:https%3A%2F%2Fexample.com%2Fn.xml"
    )
  )

  budget <- out[out$code == "INDEX_TOTAL_SITEMAPS_EXCEEDED", ]
  expect_identical(budget$subject_type, "report")
  expect_identical(
    budget$subject_ref,
    "https://example.com/root.xml#report:traversal-budget"
  )
})

test_that("a LOCAL index still reports its own bad lastmod values", {
  # A local index has no origin to fetch children from, so validate_index_parts
  # returns early. Index <lastmod> is document-local, so it must be judged
  # BEFORE that gate — this pins the ordering, not just the rule.
  path <- withr::local_tempfile(fileext = ".xml")
  writeLines(
    paste0(
      '<?xml version="1.0" encoding="UTF-8"?>',
      '<sitemapindex xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">',
      "<sitemap><loc>https://example.com/a.xml</loc>",
      "<lastmod>not-a-date</lastmod></sitemap>",
      "<sitemap><loc>https://example.com/b.xml</loc>",
      "<lastmod>2024-01-15</lastmod></sitemap>",
      "<sitemap><loc>https://example.com/c.xml</loc>",
      "<lastmod>2024-12-23T18:00:15+00:00</lastmod></sitemap>",
      "</sitemapindex>"
    ),
    path
  )
  out <- validate_sitemap(path)

  bad <- out[out$code == "PROTOCOL_LASTMOD_INVALID", ]
  expect_identical(nrow(bad), 1L)
  expect_match(
    bad$subject_ref,
    "#index-child:1:https%3A%2F%2Fexample\\.com%2Fa\\.xml$"
  )

  dateonly <- out[out$code == "PROTOCOL_LASTMOD_DATE_ONLY", ]
  expect_identical(nrow(dateonly), 1L)
  expect_match(
    dateonly$subject_ref,
    "#index-child:2:https%3A%2F%2Fexample\\.com%2Fb\\.xml$"
  )
})

# A sitemap index IS a sitemap document, so the same <loc> value must earn the
# same protocol codes whether it is listed as an index child or as a page
# (SITE-dcbsvpjf). Document-level, so it exercises the real wiring rather than
# the shared helper both paths already delegate to.
vs_loc_doc <- function(locs, kind) {
  entries <- if (identical(kind, "index")) {
    paste0("<sitemap><loc>", locs, "</loc></sitemap>", collapse = "")
  } else {
    paste0("<url><loc>", locs, "</loc></url>", collapse = "")
  }
  root <- if (identical(kind, "index")) "sitemapindex" else "urlset"
  paste0(
    '<?xml version="1.0" encoding="UTF-8"?>',
    "<",
    root,
    ' xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">',
    entries,
    "</",
    root,
    ">"
  )
}

vs_loc_codes <- function(locs, kind) {
  path <- withr::local_tempfile(fileext = ".xml")
  writeLines(vs_loc_doc(locs, kind), path)
  out <- suppressWarnings(validate_sitemap(path))
  keep <- startsWith(out$code, "PROTOCOL_URL_") |
    out$code == "PROTOCOL_DUPLICATE_LOC"
  sort(out$code[keep])
}

test_that("an index child <loc> earns the same codes as a page <loc>", {
  cases <- list(
    fragment = "https://example.com/c.xml#s",
    userinfo = "https://u:p@example.com/c.xml",
    space = "https://example.com/a b.xml",
    bad_escape = "https://example.com/a%zz.xml",
    other_scheme = "ftp://example.com/c.xml",
    relative = "/child.xml",
    too_long = paste0("https://example.com/", strrep("a", 2100), ".xml"),
    duplicate = rep("https://example.com/d.xml", 2),
    equivalent = c("https://example.com/e.xml", "https://EXAMPLE.com/e.xml")
  )
  for (nm in names(cases)) {
    idx <- vs_loc_codes(cases[[nm]], "index")
    url <- vs_loc_codes(cases[[nm]], "urlset")
    expect_identical(idx, url, info = nm)
    # Guard against agreeing at zero findings, which would pass vacuously.
    expect_gt(length(idx), 0L)
  }
})

test_that("a clean index child earns no <loc> findings", {
  expect_identical(
    vs_loc_codes("https://example.com/c.xml", "index"),
    character(0)
  )
})

test_that("a duplicate child is reported BEFORE expansion dedupes it", {
  # dedup_and_cap_children() repairs a repeated child silently, so the finding
  # has to be produced from the pre-dedup child table. This pins both halves at
  # once: the duplicate is still fetched exactly once AND it is still reported.
  root <- "https://example.com/sitemap.xml"
  dup <- "https://example.com/dup.xml"
  other <- "https://example.com/other.xml"
  index_body <- vs_loc_doc(c(dup, dup, other), "index")
  leaf <- vs_loc_doc("https://example.com/page", "urlset")

  tracker <- new.env(parent = emptyenv())
  tracker$urls <- character(0)
  httr2::local_mocked_responses(function(req) {
    tracker$urls <- c(tracker$urls, req$url)
    body <- if (identical(req$url, root)) index_body else leaf
    httr2::response(
      status_code = 200,
      url = req$url,
      headers = list("Content-Type" = "application/xml; charset=UTF-8"),
      body = charToRaw(body)
    )
  })

  out <- suppressWarnings(validate_sitemap(root))

  expect_identical(sum(tracker$urls == dup), 1L)
  row <- out[out$code == "PROTOCOL_DUPLICATE_LOC", ]
  expect_identical(nrow(row), 1L)
  expect_match(
    row$subject_ref,
    "#index-child:2:https%3A%2F%2Fexample\\.com%2Fdup\\.xml$"
  )
})

# --- Internal helper guards (empty/NULL inputs) ----------------------------
# These map/feed helpers are only reached with non-empty inputs by the public
# entry point, but each documents an empty-input contract (a zero-row tibble /
# an empty character vector). Exercise that guard directly.

test_that("index_findings_from_problems is an empty tibble for no problems", {
  base <- "https://example.com/sitemap.xml"
  empty_probs <- tibble::tibble(
    category = character(0),
    message = character(0),
    subject_ref = character(0)
  )
  for (problems in list(NULL, empty_probs)) {
    out <- sitemapr_test_call("index_findings_from_problems", problems, base)
    expect_s3_class(out, "tbl_df")
    expect_identical(nrow(out), 0L)
  }
})

test_that("index_feed_children is an empty character vector for no problems", {
  empty_problems <- tibble::tibble(
    category = character(0),
    subject_ref = character(0)
  )
  for (problems in list(NULL, empty_problems)) {
    out <- sitemapr_test_call("index_feed_children", problems)
    expect_identical(out, character(0))
  }
})

test_that("index_feed_children returns only feed-category problem subjects", {
  problems <- tibble::tibble(
    category = c("fetch", "feed", "index-expansion"),
    subject_ref = c(
      "https://example.com/a.xml",
      "https://example.com/feed.xml",
      "https://example.com/b.xml"
    )
  )
  out <- sitemapr_test_call("index_feed_children", problems)
  expect_identical(out, "https://example.com/feed.xml")
})

test_that("validation_target handles a raw character target", {
  out <- sitemapr_test_ns$validation_target(fixture("valid-minimal.xml"))

  expect_identical(out$target, fixture("valid-minimal.xml"))
  expect_true(out$is_local)
  expect_identical(out$source, fixture("valid-minimal.xml"))
})

test_that("archive gzip errors are mapped inside archive validation", {
  src <- list(
    path = fixture("valid-minimal.xml"),
    base = "https://archive.tar.gz",
    final_url = NA_character_,
    byte_size = 10
  )
  testthat::local_mocked_bindings(
    parse_sitemap_archive = function(...) {
      rlang::abort("bad gzip", class = "sitemapr_decompression_error")
    }
  )

  parts <- sitemapr_test_ns$validate_archive_parts(src)

  expect_length(parts, 1L)
  expect_identical(parts[[1L]]$code, "UNSUPPORTED_MALFORMED_GZIP")
  expect_identical(parts[[1L]]$layer, "decompression")
})

test_that("archive byte limits re-propagate instead of mapping to findings", {
  cnd <- structure(
    list(message = "archive byte limit", call = NULL, limit = "byte_count"),
    class = c("sitemapr_archive_limit", "error", "condition")
  )
  src <- list(base = "https://archive.tar.gz")

  expect_error(
    sitemapr_test_ns$archive_limit_part(cnd, src),
    class = "sitemapr_archive_limit"
  )
})

test_that("batched validation source failures classify timeout and body cap", {
  source <- sitemapr_test_ns$create_source_records(
    "https://ex.com/sitemap.xml",
    as = "sitemap"
  )
  timeout <- structure(
    list(message = "timed out", call = NULL),
    class = c("sitemapr_timeout", "error", "condition")
  )
  body_cap <- structure(
    list(message = "too large", call = NULL),
    class = c("sitemapr_body_ceiling", "error", "condition")
  )

  expect_identical(
    sitemapr_test_ns$validate_failure_finding(source, timeout)$code,
    "FETCH_TIMEOUT"
  )
  expect_identical(
    sitemapr_test_ns$validate_failure_finding(source, body_cap)$code,
    "FETCH_BODY_CEILING_EXCEEDED"
  )
})

test_that("combining empty findings returns the empty contract", {
  out <- sitemapr_test_ns$combine_findings_contracts(list(
    sitemapr_test_ns$empty_findings_contract()
  ))

  expect_named(out, contract_cols)
  expect_identical(nrow(out), 0L)
})

# --- Decompression-layer findings (SITE-vtbolmya) --------------------------
# validate_sitemap() promotes the decompression conditions that the parse API
# raises (gzip_decompress() / parse_sitemap_archive()) into findings. A minimal
# in-memory ustar writer builds .tar.gz fixtures so member names / bodies are
# controlled exactly (including a truncated tar the real tar() would not emit).

test_that("decompression member findings scope archive members by fragment", {
  out <- sitemapr_test_call(
    "decompression_member_finding",
    code = "DECOMPRESS_NOT_SITEMAP",
    base = "https://archive.tar.gz",
    message = "Skipped archive member.",
    member_path = "README.md"
  )

  expect_identical(out$subject_type, "archive-member")
  expect_identical(
    out$subject_ref,
    "https://archive.tar.gz#archive-member:README.md"
  )
  expect_identical(out$evidence[[1L]]$excerpt, "README.md")
})

test_that("warning archive problems are not decompression findings", {
  problems <- sitemapr_test_ns$parse_problems(
    severity = "warning",
    category = "archive",
    subject_ref = "https://archive.tar.gz#archive-member:../evil.xml",
    message = "Skipped unsafe archive member."
  )

  out <- sitemapr_test_call("decompression_findings_from_problems", problems)

  expect_s3_class(out, "tbl_df")
  expect_identical(nrow(out), 0L)
})

vs_tar_header <- function(name, size, typeflag = "0") {
  h <- raw(512L)
  put <- function(h, off, s) {
    b <- charToRaw(s)
    h[(off + 1L):(off + length(b))] <- b
    h
  }
  h <- put(h, 0L, name)
  h <- put(h, 124L, sprintf("%011o", size))
  h <- put(h, 148L, "        ")
  h <- put(h, 156L, typeflag)
  h <- put(h, 257L, "ustar")
  put(h, 263L, "00")
}

vs_pad_block <- function(x) {
  r <- length(x) %% 512L
  if (r == 0L) x else c(x, raw(512L - r))
}

vs_urlset <- function(...) {
  urls <- paste0("<url><loc>", c(...), "</loc></url>", collapse = "")
  paste0(
    '<urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">',
    urls,
    "</urlset>"
  )
}

# entries: list(list(name=, content=<chr>)) -> gzipped ustar tempfile path.
vs_write_tar_gz <- function(entries) {
  path <- withr::local_tempfile(
    fileext = ".tar.gz",
    .local_envir = parent.frame()
  )
  blocks <- raw(0L)
  for (e in entries) {
    body <- charToRaw(e$content)
    blocks <- c(blocks, vs_tar_header(e$name, length(body)), vs_pad_block(body))
  }
  blocks <- c(blocks, raw(1024L))
  con <- gzfile(path, "wb")
  writeBin(blocks, con)
  close(con)
  path
}

test_that("a corrupt gzip source yields UNSUPPORTED_MALFORMED_GZIP", {
  path <- withr::local_tempfile(fileext = ".xml.gz")
  # 1f 8b magic (sniffs as gzip) followed by garbage that fails to inflate.
  writeBin(as.raw(c(0x1F, 0x8B, 0x08, 0x00, 0x99, 0x42, 0x17)), path)

  out <- validate_sitemap(path)
  expect_named(out, contract_cols)
  row <- out[out$code == "UNSUPPORTED_MALFORMED_GZIP", ]
  expect_identical(nrow(row), 1L)
  expect_identical(row$layer, "decompression")
  expect_identical(row$subject_type, "source")
  expect_identical(row$severity, "error")
})

test_that("a truncated tar archive yields UNSUPPORTED_MALFORMED_ARCHIVE", {
  # A header claiming a 5000-byte body, but no body bytes follow, gzipped.
  bad_tar <- c(vs_tar_header("big.xml", 5000L), raw(512L))
  path <- withr::local_tempfile(fileext = ".tar.gz")
  con <- gzfile(path, "wb")
  writeBin(bad_tar, con)
  close(con)

  out <- validate_sitemap(path)
  expect_named(out, contract_cols)
  row <- out[out$code == "UNSUPPORTED_MALFORMED_ARCHIVE", ]
  expect_identical(nrow(row), 1L)
  expect_identical(row$layer, "decompression")
  expect_identical(row$subject_type, "archive-member")
  expect_identical(row$severity, "error")
})

test_that("exceeding the archive file cap yields DECOMPRESS_TOO_MANY_FILES", {
  withr::local_options(sitemapr.archive.max_files = 2L)
  path <- vs_write_tar_gz(list(
    list(name = "a.xml", content = vs_urlset("https://a/1")),
    list(name = "b.xml", content = vs_urlset("https://b/1")),
    list(name = "c.xml", content = vs_urlset("https://c/1"))
  ))

  out <- validate_sitemap(path)
  expect_named(out, contract_cols)
  row <- out[out$code == "DECOMPRESS_TOO_MANY_FILES", ]
  expect_identical(nrow(row), 1L)
  expect_identical(row$layer, "decompression")
  expect_identical(row$subject_type, "source")
  expect_identical(row$severity, "error")
})

test_that("a non-sitemap archive member yields DECOMPRESS_NOT_SITEMAP", {
  path <- vs_write_tar_gz(list(
    list(name = "sitemap.xml", content = vs_urlset("https://a/1")),
    list(name = "README.md", content = "# hello\nsome prose\n")
  ))

  out <- validate_sitemap(path)
  expect_named(out, contract_cols)
  row <- out[out$code == "DECOMPRESS_NOT_SITEMAP", ]
  expect_identical(nrow(row), 1L)
  expect_identical(row$layer, "decompression")
  expect_identical(row$subject_type, "archive-member")
  expect_identical(row$severity, "info")
  expect_match(row$subject_ref, "#archive-member:README.md", fixed = TRUE)
})

test_that("skips and parse failures encode the same archive member alike", {
  name <- "sub/\u00e9 #archive-member:%2F?.txt"
  bad <- rawToChar(c(as.raw(c(0xff, 0xfe)), charToRaw("https://bad/")))
  path <- vs_write_tar_gz(list(
    list(name = "good.xml", content = vs_urlset("https://a/1")),
    list(name = name, content = ""),
    list(name = name, content = bad)
  ))
  ref <- paste0(
    path,
    "#archive-member:sub%2F%C3%A9%20%23archive-member%3A%252F%3F.txt"
  )
  problems <- attr(read_sitemap(path), "problems")
  expect_identical(problems$subject_ref, c(ref, ref))

  audit <- audit_sitemap(path)
  for (out in list(validate_sitemap(path), audit_findings(audit))) {
    skip <- out[out$code == "DECOMPRESS_NOT_SITEMAP", ]
    expect_identical(skip$subject_ref, ref)
    expect_identical(skip$evidence[[1L]]$excerpt, name)
    expect_identical(out$subject_ref[out$code == "UNSUPPORTED_FORMAT"], ref)
  }
})

test_that("XML member problems distinguish slashes from literal escapes", {
  path <- vs_write_tar_gz(list(
    list(name = "sub/a.xml", content = ""),
    list(name = "sub/a.xml", content = "<urlset><oops"),
    list(name = "sub%2Fa.xml", content = "<urlset><oops")
  ))
  slash <- paste0(path, "#archive-member:sub%2Fa.xml")
  literal <- paste0(path, "#archive-member:sub%252Fa.xml")
  problems <- attr(read_sitemap(path), "problems")
  expect_identical(problems$subject_ref, c(slash, slash, literal))

  out <- validate_sitemap(path)
  expect_identical(out$subject_ref[out$code == "DECOMPRESS_NOT_SITEMAP"], slash)
  expect_setequal(
    out$subject_ref[out$code == "UNSUPPORTED_FORMAT"],
    c(slash, literal)
  )
})

test_that("a clean archive yields no decompression findings", {
  path <- vs_write_tar_gz(list(
    list(name = "a.xml", content = vs_urlset("https://a/1", "https://a/2")),
    list(name = "b.xml", content = vs_urlset("https://b/1"))
  ))

  out <- validate_sitemap(path)
  expect_named(out, contract_cols)
  expect_false(any(out$layer == "decompression"))
})

# ---- request policy propagation ----------------------------------------------

test_that("validate_sitemap threads the policy to root and index children", {
  root <- "https://example.com/sitemap_index.xml"
  child <- "https://example.com/child.xml"
  httr2::local_mocked_responses(mock_by_url(list(
    "https://example.com/sitemap_index.xml" = index_body(child),
    "https://example.com/child.xml" = urlset_body("https://example.com/1")
  )))

  sink <- local_policy_spy()
  policy <- spy_policy()
  validate_sitemap(root, policy = policy)

  expect_true(root %in% sink$urls)
  expect_true(child %in% sink$urls)
})

# ---- engine-aware entry point (ADR-009 §5/§6) --------------------------------

# The four additive schema-v2 columns, in order, appended after contract_cols.
ruleset_additive_cols <- c(
  "ruleset",
  "ruleset_revision",
  "context",
  "provenance"
)

test_that("the baseline ruleset returns the exact 10-column schema v1", {
  out <- validate_sitemap_ruleset(
    fixture("urlset-duplicate-loc.xml"),
    "sitemaps.org"
  )
  expect_named(out, contract_cols)
})

test_that("the baseline ruleset matches validate_sitemap() byte-for-byte", {
  base <- validate_sitemap(fixture("urlset-duplicate-loc.xml"))
  ruleset <- validate_sitemap_ruleset(
    fixture("urlset-duplicate-loc.xml"),
    "sitemaps.org"
  )
  expect_identical(ruleset, base)
})

test_that("an engine ruleset appends the four additive columns", {
  out <- validate_sitemap_ruleset(
    fixture("urlset-duplicate-loc.xml"),
    "google"
  )
  expect_named(out, c(contract_cols, ruleset_additive_cols))
  expect_gt(nrow(out), 0L)
  expect_true(all(out$ruleset == "google"))
  expect_true(all(out$ruleset_revision == ruleset_revision("google")))
  expect_true(all(out$provenance == "inherited_protocol"))
})

test_that("the additive context column is a named-list list-column", {
  out <- validate_sitemap_ruleset(
    fixture("urlset-duplicate-loc.xml"),
    "google",
    context = ruleset_context(submission_channel = "search_console_api")
  )
  expect_type(out$context, "list")
  ctx <- out$context[[1L]]
  expect_named(
    ctx,
    c(
      "submission_channel",
      "discovery_provenance",
      "property_scope",
      "authority_evidence"
    )
  )
  expect_identical(ctx$submission_channel, "search_console_api")
})

test_that("an engine ruleset with no findings keeps the 14-column schema", {
  out <- validate_sitemap_ruleset(fixture("valid-minimal.xml"), "bing")
  expect_named(out, c(contract_cols, ruleset_additive_cols))
  expect_identical(nrow(out), 0L)
})

test_that("validation is deterministic on the engine path", {
  a <- validate_sitemap_ruleset(fixture("urlset-duplicate-loc.xml"), "yandex")
  b <- validate_sitemap_ruleset(fixture("urlset-duplicate-loc.xml"), "yandex")
  expect_identical(a, b)
})

test_that("the batch ruleset wrapper stamps the additive columns", {
  out <- validate_sitemaps_ruleset(
    c(
      fixture("urlset-duplicate-loc.xml"),
      fixture("priority-out-of-range.xml")
    ),
    "google"
  )
  expect_named(out, c(contract_cols, ruleset_additive_cols))
  expect_true(all(out$ruleset == "google"))
  expect_true("PROTOCOL_DUPLICATE_LOC" %in% out$code)
  expect_true("PROTOCOL_PRIORITY_OUT_OF_RANGE" %in% out$code)
})

# ---- guards on the index/protocol/sink helpers -------------------------------

test_that("an unsupported feed dialect falls through to the XML branch", {
  # parse_feed() raises sitemapr_unsupported_feed for a <feed> in a non-Atom
  # namespace; the source is then validated as plain XML, which names the root.
  path <- withr::local_tempfile(fileext = ".xml")
  writeLines(
    "<feed xmlns=\"http://example.com/not-atom\"><entry/></feed>",
    path
  )
  out <- validate_sitemap(path)
  expect_identical(unique(out$code), "UNSUPPORTED_ROOT")
})

test_that("index_source_row returns NULL when there is nothing to match", {
  sources <- tibble::tibble(final_url = "https://example.com/c1.xml")
  expect_null(index_source_row(NULL, "https://example.com/c1.xml"))
  expect_null(index_source_row(sources, NA_character_))
  # Present sources, but no row for this sitemap.
  expect_null(index_source_row(sources, "https://example.com/zzz.xml"))
})

test_that("a byte size is withheld when it would not be the protocol's", {
  expect_identical(index_source_byte_size(NULL), NA_real_)
  # A gzip child records its COMPRESSED size; the limit is on the uncompressed
  # bytes, so no size is claimed rather than a wrong one.
  expect_identical(
    index_source_byte_size(tibble::tibble(format = "gzip", bytes = 10)),
    NA_real_
  )
})

test_that("index_protocol_parts is empty without rows", {
  expect_identical(index_protocol_parts(NULL, NULL, "https://x"), list())
})

test_that("rows with no known source sitemap validate against the fallback", {
  rows <- sitemap_rows(
    loc = "https://example.com/a",
    source_sitemap = NA_character_
  )
  parts <- index_protocol_parts(rows, NULL, "https://example.com/s.xml")
  # One ungrouped protocol part, anchored on the fallback base.
  expect_length(parts, 1L)
})

test_that("the page sink is inert when absent or given nothing", {
  expect_null(page_sink_robots_facts(NULL))
  sink <- new.env(parent = emptyenv())
  # Blank and NA locs are dropped, leaving nothing to record.
  expect_null(page_sink_add(sink, c(NA, ""), "https://example.com/s.xml"))
  expect_null(sink$loc)
})

test_that("a source without alternates contributes one NULL per loc", {
  sink <- new.env(parent = emptyenv())
  page_sink_add(sink, "https://example.com/a", "https://example.com/s.xml")
  expect_length(sink$alt, 1L)
  expect_null(sink$alt[[1L]])
})

# ---- binary sources: the three entry points must agree (SITE-ctkdkuna) -------

# A source whose tar-magic window holds a NUL followed by a non-NUL used to make
# the SNIFFER raise a bare base R `embedded nul in string`, escaping through
# validate_sitemap() and read_sitemap() while audit_sitemap() survived. The
# shared corpus is byte-identical to the sibling port's fixtures/, so this is
# locked in here rather than as a corpus fixture.
nul_interleaved_file <- function() {
  bytes <- raw(300L)
  bytes[258:262] <- as.raw(c(0L, 97L, 0L, 97L, 0L))
  path <- withr::local_tempfile(.local_envir = parent.frame())
  writeBin(bytes, path)
  path
}

plain_binary_file <- function() {
  path <- withr::local_tempfile(.local_envir = parent.frame())
  writeBin(raw(300L), path)
  path
}

test_that("a NUL-interleaved source never raises a bare base R error", {
  path <- nul_interleaved_file()
  # validate_sitemap() reports bytes that do not parse as a finding
  # (SITE-ogrmneaq); read_sitemap() raises a classed condition.
  expect_true("UNSUPPORTED_FORMAT" %in% validate_sitemap(path)$code)
  cnd <- tryCatch(read_sitemap(path), error = function(e) e)
  expect_s3_class(cnd, "condition")
  expect_true(any(grepl("^sitemapr_", class(cnd))))
})

test_that("audit_sitemap() no longer disagrees with the other two", {
  # It always survived; the point is that the other two now do too, and that
  # all three treat the bytes as the binary they are.
  expect_s3_class(audit_sitemap(nul_interleaved_file()), "sitemap_audit")
})

test_that("NUL-interleaved bytes behave exactly like plain binary bytes", {
  outcome <- function(path) {
    vapply(
      list(validate_sitemap, read_sitemap),
      function(entry) {
        tryCatch(
          {
            entry(path)
            "returned"
          },
          error = function(e) class(e)[[1L]]
        )
      },
      character(1)
    )
  }
  expect_identical(
    outcome(nul_interleaved_file()),
    outcome(plain_binary_file())
  )
})

# ---- not-well-formed XML (SITE-ogrmneaq) -------------------------------------

nwf_file <- function(body, fileext = ".xml", env = parent.frame()) {
  path <- withr::local_tempfile(fileext = fileext, .local_envir = env)
  writeLines(body, path)
  path
}

nwf_urlset <- paste0(
  '<urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">',
  "<url><loc>https://example.com/</loc></url></urlset>"
)

expect_unsupported_format <- function(out, subject) {
  row <- out[out$code == "UNSUPPORTED_FORMAT", ]
  expect_identical(nrow(row), 1L)
  expect_identical(row$severity, "error")
  expect_identical(row$layer, "classification")
  expect_identical(row$subject_type, "source")
  expect_identical(row$subject_ref, subject)
  expect_match(row$message, "could not be parsed as XML", fixed = TRUE)
  expect_true(nzchar(row$evidence[[1L]]$excerpt))
  expect_false("FETCH_FAILED" %in% out$code)
}

test_that("a not-well-formed XML source is UNSUPPORTED_FORMAT, not an abort", {
  bad <- nwf_file("<urlset><oops")
  out <- validate_sitemap(bad)
  expect_named(out, contract_cols)
  expect_unsupported_format(out, bad)
  # Nothing past the parse ran: no schema or protocol finding for it.
  expect_false(any(out$layer %in% c("schema", "protocol")))
})

test_that("batched validation reports it the same way, beside a good source", {
  bad <- nwf_file("<urlset><oops")
  good <- nwf_file(nwf_urlset)
  expect_unsupported_format(validate_sitemaps(bad), bad)

  both <- validate_sitemaps(c(bad, good))
  expect_unsupported_format(both, bad)
  expect_false(any(both$severity == "fatal"))
})

test_that("audit_sitemap() reports UNSUPPORTED_FORMAT and the check fires", {
  bad <- nwf_file("<urlset><oops")
  a <- audit_sitemap(bad)
  expect_unsupported_format(audit_findings(a), bad)

  states <- report_check_states(
    audit_urls(a),
    audit_sources(a),
    audit_findings(a)
  )
  expect_identical(states$state[states$code == "UNSUPPORTED_FORMAT"], "fired")
})

test_that("a not-well-formed gzipped sitemap or feed is UNSUPPORTED_FORMAT", {
  gz <- withr::local_tempfile(fileext = ".xml.gz")
  con <- gzfile(gz, "wb")
  writeLines("<urlset><oops", con)
  close(con)
  out <- validate_sitemap(gz)
  expect_identical(sum(out$code == "UNSUPPORTED_FORMAT"), 1L)
  expect_false("UNSUPPORTED_MALFORMED_GZIP" %in% out$code)

  feed <- nwf_file('<rss version="2.0"><channel><item><oops', ".rss")
  out <- validate_sitemap(feed)
  expect_identical(sum(out$code == "UNSUPPORTED_FORMAT"), 1L)
})

test_that("a well-formed sitemap gets no UNSUPPORTED_FORMAT", {
  out <- validate_sitemap(nwf_file(nwf_urlset))
  expect_false("UNSUPPORTED_FORMAT" %in% out$code)
})

# A .tar.gz holding a not-well-formed member beside a good one. The good member
# has a relative loc, so a finding of its own (PROTOCOL_URL_NOT_ABSOLUTE) shows
# that it was still validated.
nwf_archive <- function(bad = "bad.xml") {
  dir <- withr::local_tempdir(.local_envir = parent.frame())
  dir.create(dirname(file.path(dir, bad)), showWarnings = FALSE)
  writeLines("<urlset><oops", file.path(dir, bad))
  writeLines(
    paste0(
      '<urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">',
      "<url><loc>https://example.com/</loc></url>",
      "<url><loc>/relative</loc></url></urlset>"
    ),
    file.path(dir, "good.xml")
  )
  archive <- withr::local_tempfile(
    fileext = ".tar.gz",
    .local_envir = parent.frame()
  )
  withr::with_dir(
    dir,
    utils::tar(archive, c(bad, "good.xml"), compression = "gzip")
  )
  archive
}

# The member payload of the finding's ref is percent-encoded, as for
# UNSUPPORTED_MALFORMED_ARCHIVE (findings-contract.md rule 2).
expect_member_unsupported_format <- function(
  out,
  archive,
  encoded = "bad.xml"
) {
  expect_unsupported_format(out, paste0(archive, "#archive-member:", encoded))
  expect_false(any(out$subject_ref == archive))
  expect_false("DECOMPRESS_NOT_SITEMAP" %in% out$code)
  expect_true("PROTOCOL_URL_NOT_ABSOLUTE" %in% out$code)
}

test_that("a .tar.gz member that is not well-formed is UNSUPPORTED_FORMAT", {
  archive <- nwf_archive()
  expect_member_unsupported_format(validate_sitemap(archive), archive)
})

test_that("the member finding's excerpt is the parser's error alone", {
  archive <- nwf_archive()
  out <- validate_sitemap(archive)
  member <- out$evidence[[which(out$code == "UNSUPPORTED_FORMAT")]]$excerpt
  # The same bytes as a source of their own give the same parser detail.
  alone <- validate_sitemap(nwf_file("<urlset><oops"))
  source <- alone$evidence[[which(alone$code == "UNSUPPORTED_FORMAT")]]$excerpt
  expect_identical(member, source)
  expect_false(grepl("bad.xml", member, fixed = TRUE))
  # The message names the member and carries that same detail.
  expect_identical(
    out$message[out$code == "UNSUPPORTED_FORMAT"],
    sprintf("Member bad.xml could not be parsed as XML: %s; skipped.", source)
  )
})

test_that("the same archive given twice is one UNSUPPORTED_FORMAT", {
  archive <- nwf_archive()
  out <- validate_sitemaps(c(archive, archive))
  expect_identical(sum(out$code == "UNSUPPORTED_FORMAT"), 1L)
})

# A member NAME that carries the "could not be parsed as XML: " wording must
# not make a skipped or rejected member look not-well-formed.
test_that("a member name with the parse-error wording is not misread", {
  png <- "could not be parsed as XML: x.png"
  evil <- "../could not be parsed as XML: x.xml"
  path <- vs_write_tar_gz(list(
    list(name = "good.xml", content = vs_urlset("https://a/1")),
    list(name = png, content = rawToChar(as.raw(c(0x89, 0x50, 0x4E, 0x47)))),
    list(name = evil, content = vs_urlset("https://e/1"))
  ))
  out <- validate_sitemap(path)
  expect_false("UNSUPPORTED_FORMAT" %in% out$code)
  # As for any other name: the .png is DECOMPRESS_NOT_SITEMAP, the traversal
  # rejection gets no finding.
  png_ref <- paste0(path, "#archive-member:", ref_encode_payload(png))
  expect_identical(
    out$code[out$subject_ref == png_ref],
    "DECOMPRESS_NOT_SITEMAP"
  )
  expect_false(any(grepl("..", out$subject_ref, fixed = TRUE)))
})

test_that("batched validation reports the member alone, beside a good source", {
  archive <- nwf_archive()
  good <- nwf_file(nwf_urlset)
  both <- validate_sitemaps(c(archive, good))
  expect_member_unsupported_format(both, archive)
  expect_false(any(both$severity == "fatal"))
})

test_that("audit_sitemap() reports the member and keeps the good rows", {
  archive <- nwf_archive()
  a <- audit_sitemap(archive)
  expect_member_unsupported_format(audit_findings(a), archive)
  expect_setequal(audit_urls(a)$loc, c("https://example.com/", "/relative"))
})

# A member whose NAME is not valid UTF-8 is UNSUPPORTED_MALFORMED_ARCHIVE on
# that member alone; the good member (with a relative loc) is still validated.
test_that("a member name that is not valid UTF-8 is reported on the member", {
  bad <- rawToChar(as.raw(c(0x62, 0xe4, 0x64, 0x2e, 0x78, 0x6d, 0x6c)))
  path <- vs_write_tar_gz(list(
    list(name = bad, content = vs_urlset("https://b/1")),
    list(name = "good.xml", content = vs_urlset("https://a/1", "/relative"))
  ))
  expect_member_bad_name <- function(out) {
    row <- out[out$code == "UNSUPPORTED_MALFORMED_ARCHIVE", ]
    expect_identical(nrow(row), 1L)
    expect_identical(row$severity, "error")
    expect_identical(row$layer, "decompression")
    expect_identical(row$subject_type, "archive-member")
    expect_identical(row$subject_ref, paste0(path, "#archive-member:b%E4d.xml"))
    expect_identical(
      row$message,
      "Rejected archive member b%E4d.xml: its name is not valid UTF-8."
    )
    expect_identical(row$evidence[[1L]]$excerpt, "b%E4d.xml")
    expect_true(all(validUTF8(out$subject_ref)))
    expect_false("FETCH_FAILED" %in% out$code)
    expect_true("PROTOCOL_URL_NOT_ABSOLUTE" %in% out$code)
  }
  expect_member_bad_name(validate_sitemap(path))
  a <- audit_sitemap(path)
  expect_member_bad_name(audit_findings(a))
  expect_setequal(audit_urls(a)$loc, c("https://a/1", "/relative"))
})

test_that("a member name with a slash, space or non-ASCII is encoded", {
  # Write the UTF-8 name straight into the tar header even in the C locale.
  archive <- vs_write_tar_gz(list(
    list(name = "dir/b\u00e4d file.xml", content = "<urlset><oops\n"),
    list(
      name = "good.xml",
      content = vs_urlset("https://example.com/", "/relative")
    )
  ))
  expect_member_unsupported_format(
    validate_sitemap(archive),
    archive,
    "dir%2Fb%C3%A4d%20file.xml"
  )
})
