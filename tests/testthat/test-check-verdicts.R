# The verdict on each check (R/check-verdicts.R, #63): one test per row of the
# ticket's table, then whole runs.

# httr2 serves the mocked responses (Suggests).
skip_if_not_installed("httr2")

cv_code <- "PROTOCOL_CHANGEFREQ_INVALID"
cv_stage <- "changefreq"

# Findings of one source whose every stage was checked, but for `stage`.
cv_source <- function(source, ..., stage = cv_stage, ruleset = NULL) {
  sink <- layer_sink_new()
  stages <- setdiff(check_stage_names, stage)
  record_evidence(sink, source, stage_evidence(stages, "checked"), ...)
  run_manifest_stamp(
    empty_findings_contract(),
    run_manifest(ruleset, evidence = sink_evidence(sink, "strict"))
  )
}

cv_checked <- function(source) {
  cv_source(source, stage_evidence(cv_stage, "checked"))
}
cv_excluded <- function(source) {
  cv_source(source, stage_evidence(cv_stage, "excluded", "No values"))
}
cv_missed <- function(source, reason = "FETCH_FAILED") {
  cv_source(source, stage_evidence(cv_stage, "missed", reason))
}

cv_row <- function(..., code = cv_code) {
  parts <- list(...)
  forward <- check_verdicts(combine_findings_contracts(parts))
  # The order of the sources makes no difference.
  backward <- check_verdicts(combine_findings_contracts(rev(parts)))
  expect_identical(forward, backward)
  as.list(forward[forward$code == code, ])
}

test_that("a check passes when each source was checked or has nothing", {
  expect_identical(cv_row(cv_checked("a"))$verdict, "passed")
  row <- cv_row(cv_checked("a"), cv_excluded("b"))
  expect_identical(row$verdict, "passed")
  expect_identical(row$missed, list(character(0)))
})

test_that("a check does not apply when every source has nothing for it", {
  row <- cv_row(cv_excluded("a"), cv_excluded("b"))
  expect_identical(row$verdict, "not-applicable")
  expect_identical(row$excluded, list("No values"))
  expect_identical(row$why, NA_character_)
})

test_that("a clean source beside an unread one is partly checked", {
  row <- cv_row(cv_checked("a"), cv_missed("b"), cv_missed("c", "Cut off"))
  expect_identical(row$verdict, "partial")
  expect_identical(row$missed, list(c("Cut off", "FETCH_FAILED")))
})

test_that("an excluded source beside an unread one did not run", {
  row <- cv_row(cv_excluded("a"), cv_missed("b"))
  expect_identical(row$verdict, "not-run")
  expect_identical(row$why, "missed")
  expect_identical(row$missed, list("FETCH_FAILED"))
})

test_that("a skipped validator is a gap, not a pass or an exclusion", {
  # The source has evidence, but none for this stage.
  silent <- cv_source("b")
  expect_identical(cv_row(silent)$verdict, "not-run")
  expect_identical(cv_row(cv_checked("a"), silent)$verdict, "partial")
  row <- cv_row(cv_excluded("a"), silent)
  expect_identical(row$verdict, "not-run")
  expect_identical(row$missed, list("No evidence"))
})

test_that("a finding fires whatever else is known, and keeps the gap", {
  fire <- function(findings, code = cv_code) {
    row <- report_findings_fixture(code, "warning", "protocol")
    run_manifest_stamp(row, findings_manifest(findings))
  }
  expect_identical(cv_row(fire(cv_checked("a")))$verdict, "fired")
  row <- cv_row(fire(cv_checked("a")), cv_missed("b"))
  expect_identical(row$verdict, "fired")
  expect_identical(row$missed, list("FETCH_FAILED"))
  # Its own code explains nothing.
  expect_identical(
    cv_row(fire(cv_missed("a", cv_code)))$missed,
    list(character(0))
  )
  # Not even a ruleset the run never selected outranks a finding.
  gated <- "PROTOCOL_URL_DECODED_TOO_LONG"
  row <- cv_row(fire(cv_checked("a"), gated), code = gated)
  expect_identical(row$verdict, "fired")
})

test_that("a check nobody asked for names the call that adds it", {
  asked <- stage_evidence(cv_stage, "not-requested", "f(x = TRUE)")
  row <- cv_row(add_call_evidence(cv_missed("a"), call_evidence(asked)))
  expect_identical(row$verdict, "not-run")
  expect_identical(row$why, "request")
  expect_identical(row$request, list("f(x = TRUE)"))
})

test_that("a table without a manifest has no evidence for anything", {
  findings <- report_findings_fixture(cv_code, "warning", "protocol")
  attr(findings, "layers_run") <- c("robots", "schema")
  verdicts <- check_verdicts(findings)
  fired <- verdicts$code == cv_code
  expect_identical(verdicts$verdict[fired], "fired")
  expect_setequal(verdicts$verdict[!fired], "not-run")
  expect_setequal(verdicts$why[!fired], "evidence")
})

test_that("a manifest without evidence proves nothing either", {
  findings <- with_manifest(empty_findings(), layers = c("robots", "schema"))
  verdicts <- check_verdicts(findings)
  expect_setequal(verdicts$verdict, "not-run")
  expect_setequal(verdicts$why, "evidence")
})

test_that("each ruleset of a run has verdicts of its own", {
  yandex <- cv_source(
    "a",
    stage_evidence(cv_stage, "checked"),
    ruleset = "yandex"
  )
  google <- cv_source(
    "a",
    stage_evidence(cv_stage, "missed", "Cut off"),
    ruleset = "google"
  )
  both <- combine_findings_contracts(list(yandex, google))
  verdict <- function(ruleset, code) {
    verdicts <- check_verdicts(both, ruleset)
    verdicts$verdict[verdicts$code == code]
  }
  expect_identical(verdict("yandex", cv_code), "passed")
  expect_identical(verdict("google", cv_code), "not-run")
  gated <- "ENGINE_UNSUPPORTED_SITEMAP_FORMAT"
  expect_identical(verdict("yandex", gated), "passed")
  expect_identical(verdict("google", gated), "not-run")
  # A ruleset the run did not apply has no evidence.
  expect_setequal(check_verdicts(both, "bing")$verdict, "not-run")

  # A finding counts under the ruleset its row names.
  row <- report_findings_fixture(cv_code, "warning", "protocol")
  row$ruleset <- "google"
  both <- run_manifest_stamp(row, findings_manifest(both))
  expect_identical(verdict("google", cv_code), "fired")
  expect_identical(verdict("yandex", cv_code), "passed")
})

test_that("an active code without a stage can never pass", {
  codes <- findings_active_codes()
  codes$code[codes$code == cv_code] <- "NEW_CODE"
  local_mocked_bindings(findings_active_codes = function() codes)
  row <- cv_row(cv_checked("a"), code = "NEW_CODE")
  expect_identical(row$verdict, "not-run")
  expect_identical(row$why, "evidence")
})

test_that("the checks come in one order in every locale (#95)", {
  # "_" sorts after the letters in the C locale and before them in the others.
  order_in <- function(locale) {
    suppressWarnings(withr::local_locale(c(LC_COLLATE = locale)))
    check_verdicts(empty_findings())$code
  }
  expected <- order_in("C")
  expect_identical(order_in("en_US.UTF-8"), expected)
  expect_identical(order_in("tr_TR.UTF-8"), expected)
  pair <- c("PROTOCOL_URL_NOT_ABSOLUTE", "PROTOCOL_URL_NO_HOST")
  expect_identical(intersect(expected, pair), pair)
  # In pipeline order, not registry order.
  layers <- unique(check_verdicts(empty_findings())$layer)
  expect_identical(layers, intersect(report_layer_order, layers))
})

# ---- whole runs --------------------------------------------------------------

cv_file <- function(lines, ext = ".xml", env = parent.frame()) {
  path <- withr::local_tempfile(fileext = ext, .local_envir = env)
  writeLines(lines, path)
  path
}

cv_urlset <- function(...) {
  paste0(
    '<urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">',
    ...,
    "</urlset>"
  )
}

cv_all <- function(findings) {
  verdicts <- check_verdicts(findings)
  stats::setNames(verdicts$verdict, verdicts$code)
}

test_that("one run can show all five verdicts", {
  clean <- cv_file(cv_urlset(
    "<url><loc>https://e.com/a</loc><priority>7</priority></url>"
  ))
  broken <- cv_file("<urlset")
  verdicts <- cv_all(validate_sitemaps(c(clean, broken)))
  expect_setequal(verdicts, check_verdict_names)
  expect_identical(verdicts[["PROTOCOL_PRIORITY_OUT_OF_RANGE"]], "fired")
  expect_identical(verdicts[["UNSUPPORTED_HTML_MASQUERADE"]], "passed")
  # The broken file was never looked at for these.
  expect_identical(verdicts[["PROTOCOL_LOC_MISSING"]], "partial")
  expect_identical(verdicts[["SCHEMA_INVALID"]], "fired")
  # No date in the one file, and the other is unread.
  expect_identical(verdicts[["PROTOCOL_LASTMOD_INVALID"]], "not-run")
  expect_identical(verdicts[["FETCH_FAILED"]], "not-applicable")
  expect_identical(verdicts[["PAGE_FETCH_FAILED"]], "not-run")

  # Alone, the clean file has no dates to check.
  alone <- cv_all(validate_sitemap(clean))
  expect_identical(alone[["PROTOCOL_LASTMOD_INVALID"]], "not-applicable")
  expect_identical(alone[["PROTOCOL_LOC_MISSING"]], "passed")
  expect_false("partial" %in% alone)
})

test_that("a missing sitemap origin leaves the scope check not run", {
  path <- cv_file(cv_urlset("<url><loc>https://e.com/a</loc></url>"))
  verdicts <- check_verdicts(validate_sitemap(path))
  row <- verdicts[verdicts$code == "PROTOCOL_URL_OUT_OF_SCOPE", ]
  expect_identical(row$verdict, "not-run")
  expect_identical(row$missed, list("No sitemap origin"))
})

test_that("a page inspection stopped by its cap is partly checked", {
  entries <- sprintf("<url><loc>https://e.com/%d</loc></url>", 1:3)
  path <- cv_file(cv_urlset(paste(entries, collapse = "")))
  httr2::local_mocked_responses(function(req) {
    httr2::response(
      status_code = 200L,
      url = req$url,
      headers = list("Content-Type" = "text/html"),
      body = charToRaw(sprintf(
        '<html><head><link rel="canonical" href="%s"></head></html>',
        req$url
      ))
    )
  })
  inspect <- function(n) {
    findings <- validate_sitemap(path, inspect_pages = TRUE, page_sample = n)
    verdicts <- check_verdicts(findings)
    as.list(verdicts[verdicts$code == "PAGE_CANONICAL_MISSING", ])
  }
  expect_identical(inspect(3L)$verdict, "passed")
  row <- inspect(1L)
  expect_identical(row$verdict, "partial")
  expect_length(row$missed[[1L]], 1L)
})

# ---- false passes the review found -------------------------------------------

cv_index <- function(...) {
  paste0(
    '<sitemapindex xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">',
    ...,
    "</sitemapindex>"
  )
}
cv_child <- function(loc) {
  paste(sprintf("<sitemap><loc>%s</loc></sitemap>", loc), collapse = "")
}
cv_url <- function(loc, fields = "") {
  sprintf("<url><loc>%s</loc>%s</url>", loc, fields)
}

# Serve `bodies` by URL. `status` and `redirect` change single responses.
cv_serve <- function(
  bodies,
  status = list(),
  redirect = list(),
  env = parent.frame()
) {
  httr2::local_mocked_responses(
    function(req) {
      url <- req$url
      if (!is.null(redirect[[url]])) {
        return(httr2::response(
          301L,
          url = url,
          headers = list(Location = redirect[[url]])
        ))
      }
      body <- bodies[[url]]
      if (is.null(body)) {
        return(httr2::response(404L, url = url))
      }
      code <- if (is.null(status[[url]])) 200L else status[[url]]
      httr2::response(
        code,
        url = url,
        headers = list("Content-Type" = "application/xml"),
        body = if (is.raw(body)) body else charToRaw(body)
      )
    },
    env = env
  )
}

# validate_sitemap() and both kinds of audit have to agree.
cv_agreed <- function(url, ...) {
  q <- suppressWarnings
  valid <- check_verdicts(q(validate_sitemap(url, ...)))
  expect_identical(
    check_verdicts(audit_findings(q(audit_sitemap(url, ...)))),
    valid
  )
  streamed <- q(audit_sitemap(url, collect = FALSE, ...))
  expect_identical(check_verdicts(audit_findings(streamed)), valid)
  expect_false(no_evidence %in% unlist(valid$missed))
  list(
    verdict = stats::setNames(valid$verdict, valid$code),
    missed = stats::setNames(valid$missed, valid$code)
  )
}

test_that("a filtered or joined table is not vouched for by its old run", {
  bad <- cv_file(cv_urlset(cv_url("https://e.com/a", "<priority>7</priority>")))
  broken <- cv_file("<urlset")
  findings <- validate_sitemap(bad)
  passes <- function(x) "passed" %in% check_verdicts(x)$verdict
  expect_true(passes(findings))
  # The same rows in another order are the same findings.
  expect_true(passes(findings[rev(seq_len(nrow(findings))), ]))

  for (table in list(
    findings[0L, ],
    findings[1L, ],
    rbind(findings, validate_sitemap(broken)),
    rbind(validate_sitemap(broken), findings)
  )) {
    verdicts <- check_verdicts(table)
    fired <- verdicts$code %in% table$code
    expect_setequal(verdicts$verdict[!fired], "not-run")
    expect_setequal(verdicts$why[!fired], "changed")
    expect_true(all(verdicts$verdict[fired] == "fired"))
  }
  section <- as.character(report_checks_section(findings[0L, ]))
  expect_match(section, ">The findings were changed after the run</td>")
  expect_match(section, "have no per-source evidence")
})

test_that("a baseline finding does not fire under an engine", {
  bad <- cv_file(cv_urlset(cv_url("https://e.com/a", "<priority>7</priority>")))
  findings <- validate_sitemap(bad)
  fired <- function(ruleset) {
    "fired" %in% expect_no_warning(check_verdicts(findings, ruleset))$verdict
  }
  expect_true(fired("sitemaps.org"))
  expect_false(fired("bing"))
})

test_that("a page that was cut off can have more than was seen", {
  body <- paste0(
    '<html><head><meta name="robots" content="index">',
    '<link rel="canonical" href="https://e.com/a">',
    strrep(" ", 400L),
    '<meta name="robots" content="noindex">',
    '<link rel="canonical" href="/other"></head></html>'
  )
  states <- function(outcome) {
    art <- list(
      outcome = outcome,
      body = charToRaw(body),
      requested_url = "https://e.com/a",
      final_url = "https://e.com/a",
      terminal_headers = list("content-type" = "text/html"),
      hops = list(list(status = 200L))
    )
    set <- page_artifact_evidence(art, FALSE)
    tapply(set$state, set$stage, function(x) paste(sort(x), collapse = "+"))
  }
  cut <- states("partial")
  expect_identical(cut[["page-canonical-target"]], "checked+missed")
  expect_identical(cut[["page-meta-robots"]], "checked+missed")
  # One link is proof that a canonical is there.
  expect_identical(cut[["page-canonical"]], "checked")
  expect_false("checked+missed" %in% states("usable_body"))
})

test_that("a URL limit leaves the sitemaps after it unread", {
  two <- cv_urlset(cv_url("https://e.com/1"), cv_url("https://e.com/2"))
  kids <- paste0("https://e.com/", c("a.xml", "b.xml"))
  index <- "https://e.com/index.xml"
  one <- index_limits(max_total_urls = 1)
  cv_serve(stats::setNames(
    list(cv_index(cv_child(kids)), two, two),
    c(index, kids)
  ))
  got <- cv_agreed(index, index_limits = one)
  limit <- "INDEX_TOTAL_URLS_EXCEEDED"
  expect_identical(got$verdict[[limit]], "fired")
  expect_identical(got$verdict[["FETCH_FAILED"]], "partial")
  expect_identical(got$missed[["FETCH_FAILED"]], limit)
  expect_identical(got$verdict[["UNSUPPORTED_HTML_MASQUERADE"]], "partial")
  expect_identical(got$verdict[["UNSUPPORTED_MALFORMED_GZIP"]], "not-run")

  # The last sitemap leaves none behind.
  cv_serve(stats::setNames(
    list(cv_index(cv_child(kids[1L])), two),
    c(index, kids[1L])
  ))
  got <- cv_agreed(index, index_limits = one)
  expect_identical(got$verdict[["FETCH_FAILED"]], "passed")
  expect_identical(got$verdict[["PROTOCOL_LOC_MISSING"]], "partial")
})

test_that("part of a file is not the whole of it", {
  leaf <- "https://e.com/s.xml"
  index <- "https://e.com/index.xml"
  body <- cv_urlset(cv_url("https://e.com/a"))
  bodies <- stats::setNames(
    list(body, cv_index(cv_child(leaf))),
    c(leaf, index)
  )
  cut <- "The server sent only part of the file"
  cv_serve(bodies, status = stats::setNames(list(206L), leaf))
  for (url in c(leaf, index)) {
    got <- cv_agreed(url)
    for (code in c("PROTOCOL_LOC_MISSING", "PROTOCOL_URL_FRAGMENT")) {
      expect_identical(got$verdict[[code]], "partial")
      expect_true(cut %in% got$missed[[code]])
    }
    expect_identical(got$verdict[["FETCH_FAILED"]], "passed")
  }
  # An index may list sitemaps past the cut.
  cv_serve(bodies, status = stats::setNames(list(206L), index))
  expect_identical(cv_agreed(index)$verdict[["FETCH_FAILED"]], "partial")
})

test_that("a root audit is as complete as the robots.txt it read", {
  leaf <- "https://e.com/sitemap.xml"
  robots <- "https://e.com/robots.txt"
  audit <- function(text, status = 200L, ...) {
    bodies <- list(cv_urlset(cv_url("https://e.com/a")))
    names(bodies) <- leaf
    bodies[[robots]] <- text
    cv_serve(bodies, status = stats::setNames(list(status), robots))
    findings <- audit_findings(suppressWarnings(
      audit_sitemap("https://e.com/", from = "root", ...)
    ))
    verdicts <- check_verdicts(findings)
    codes <- c("DISCOVERY_ROBOTS_SITEMAP_CROSS_HOST", "PROTOCOL_LOC_MISSING")
    verdicts$verdict[match(codes, verdicts$code)]
  }
  declares <- paste("Sitemap:", leaf)
  expect_identical(audit(declares), c("passed", "passed"))
  expect_identical(audit(declares, 206L), c("partial", "partial"))
  expect_identical(audit("x", 500L), c("not-run", "partial"))
  # A file without a declaration, and no file, are both an answer.
  expect_identical(audit("User-agent: *"), c("not-applicable", "passed"))
  expect_identical(audit(NULL), c("not-applicable", "passed"))
  expect_identical(audit(declares, use_robots = FALSE), c("not-run", "passed"))
})

test_that("an address nobody read is a gap for the checks of addresses", {
  # Two addresses in one entry: the second is lost.
  second <- "<loc>https://e.com/b#x</loc>"
  got <- cv_agreed(cv_file(cv_urlset(cv_url("https://e.com/a", second))))
  expect_identical(got$verdict[["PROTOCOL_LOC_MULTIPLE"]], "fired")
  expect_identical(got$verdict[["PROTOCOL_URL_FRAGMENT"]], "partial")
  expect_identical(
    got$missed[["PROTOCOL_URL_FRAGMENT"]],
    "PROTOCOL_LOC_MULTIPLE"
  )
  expect_identical(got$verdict[["PROTOCOL_URL_COUNT_EXCEEDED"]], "passed")
  # An entry outside the namespace is lost with all its fields.
  got <- cv_agreed(cv_file(cv_urlset(
    cv_url("https://e.com/a"),
    '<url xmlns=""><loc>https://e.com/b#x</loc></url>'
  )))
  expect_identical(got$verdict[["PROTOCOL_URL_COUNT_EXCEEDED"]], "partial")

  index <- "https://e.com/index.xml"
  leaf <- "https://e.com/s.xml"
  child <- sub(
    "</loc>",
    "</loc><loc>https://e.com/t.xml</loc>",
    cv_child(leaf),
    fixed = TRUE
  )
  cv_serve(stats::setNames(
    list(cv_index(child), cv_urlset(cv_url("https://e.com/a"))),
    c(index, leaf)
  ))
  got <- cv_agreed(index)
  expect_identical(got$verdict[["FETCH_FAILED"]], "partial")
  expect_identical(got$missed[["FETCH_FAILED"]], "PROTOCOL_LOC_MULTIPLE")
})

test_that("two children behind one URL keep their own compression", {
  plain <- cv_urlset(cv_url("https://e.com/a"))
  index <- "https://e.com/index.xml"
  kids <- paste0("https://e.com/", c("a.xml", "b.xml"))
  gzip <- function(text) {
    path <- withr::local_tempfile()
    con <- gzfile(path, "wb")
    writeBin(charToRaw(text), con)
    close(con)
    readBin(path, "raw", file.size(path))
  }
  verdict <- function(first, second) {
    seen <- new.env()
    seen$n <- 0L
    httr2::local_mocked_responses(function(req) {
      if (req$url %in% kids) {
        to <- list(Location = "https://e.com/s.xml")
        return(httr2::response(301L, url = req$url, headers = to))
      }
      body <- charToRaw(cv_index(cv_child(kids)))
      if (req$url != index) {
        seen$n <- seen$n + 1L
        body <- if (seen$n == 1L) first else second
      }
      httr2::response(200L, url = req$url, body = body)
    })
    verdicts <- check_verdicts(suppressWarnings(validate_sitemap(index)))
    verdicts$verdict[verdicts$code == "UNSUPPORTED_MALFORMED_GZIP"]
  }
  expect_identical(verdict(charToRaw(plain), gzip(plain)), "passed")
  expect_identical(verdict(gzip(plain), charToRaw(plain)), "passed")
})

test_that("a nested index was held to the same limits", {
  urls <- paste0("https://e.com/", c("root.xml", "nested.xml", "s.xml"))
  cv_serve(stats::setNames(
    list(
      cv_index(cv_child(urls[2L])),
      cv_index(cv_child(urls[3L])),
      cv_urlset(cv_url("https://e.com/a"))
    ),
    urls
  ))
  got <- cv_agreed(
    urls[1L],
    index_limits = index_limits(max_total_sitemaps = 10, max_total_urls = 10)
  )
  for (code in c(
    "INDEX_CHILD_COUNT_EXCEEDED",
    "INDEX_CYCLE_DETECTED",
    "INDEX_DEPTH_EXCEEDED",
    "INDEX_TOTAL_SITEMAPS_EXCEEDED",
    "INDEX_TOTAL_URLS_EXCEEDED"
  )) {
    expect_identical(got$verdict[[code]], "passed", label = code)
  }
  expect_identical(got$verdict[["SITEMAP_INDEX_NESTED"]], "fired")
  expect_length(got$missed[["SITEMAP_INDEX_NESTED"]], 0L)
})

test_that("lines nobody could read were not counted either", {
  path <- withr::local_tempfile(fileext = ".txt")
  writeBin(c(charToRaw("https://e.com/a\n"), as.raw(c(0xff, 0x0a))), path)
  got <- cv_agreed(path)
  expect_identical(got$verdict[["PROTOCOL_URL_COUNT_EXCEEDED"]], "partial")
})

test_that("a limit an option took away is no check", {
  withr::local_options(
    sitemapr.max_url_count = NA_integer_,
    sitemapr.max_uncompressed_bytes = NA_real_
  )
  path <- cv_file(cv_urlset(cv_url("https://e.com/a")))
  verdicts <- check_verdicts(validate_sitemap(path))
  limits <- c("PROTOCOL_URL_COUNT_EXCEEDED", "PROTOCOL_SIZE_EXCEEDED")
  row <- verdicts[verdicts$code %in% limits, ]
  expect_setequal(row$verdict, "not-run")
  expect_setequal(unlist(row$request), "No limit is set")
})

test_that("a sitemap whose URLs cannot be pages has none to inspect", {
  odd <- cv_file(cv_urlset(cv_url("https://e.com:foo/path")))
  good <- cv_file(cv_urlset(cv_url("https://e.com/a")))
  httr2::local_mocked_responses(function(req) {
    httr2::response(
      200L,
      url = req$url,
      headers = list("Content-Type" = "text/html"),
      body = charToRaw("<html></html>")
    )
  })
  verdict <- function(paths) {
    cv_all(validate_sitemaps(paths, inspect_pages = TRUE))[[
      "PAGE_FETCH_FAILED"
    ]]
  }
  expect_identical(verdict(odd), "not-applicable")
  expect_identical(verdict(c(odd, good)), "passed")
})

test_that("a strict-only check does not apply to an unread file either", {
  clean <- cv_file("https://e.com/a", ".txt")
  broken <- cv_file("<urlset")
  verdicts <- cv_all(validate_sitemaps(c(clean, broken), mode = "non-strict"))
  strict <- check_stage_codes(check_strict_stages)
  expect_length(strict, 3L)
  expect_setequal(verdicts[strict], "not-applicable")
})

test_that("a feed in an archive lists pages that nobody checked", {
  body <- cv_urlset(cv_url("https://e.com/a", "<lastmod>2024-01-01</lastmod>"))
  feed <- '<rss version="2.0"><channel/></rss>'
  verdicts <- function(members) {
    path <- withr::local_tempfile(fileext = ".tar.gz")
    withr::with_dir(withr::local_tempdir(), {
      for (name in names(members)) {
        writeLines(members[[name]], name)
      }
      utils::tar(path, names(members), compression = "gzip", tar = "internal")
    })
    check_verdicts(validate_sitemap(path))
  }
  gap <- "A feed in the archive was not read"
  got <- verdicts(list("a.xml" = body, "f.xml" = feed))
  for (code in c("PROTOCOL_URL_FRAGMENT", "PROTOCOL_LASTMOD_INVALID")) {
    row <- got[got$code == code, ]
    expect_identical(row$verdict, "partial")
    expect_true(gap %in% row$missed[[1L]])
  }
  # Its entries may lack an address, and it has no schema to break.
  row <- got[got$code == "PROTOCOL_LOC_MISSING", ]
  expect_identical(row$verdict, "partial")
  row <- got[got$code == "SCHEMA_UNKNOWN_NAMESPACE", ]
  expect_false(gap %in% row$missed[[1L]])

  # A member of no known kind may be a page posing as a sitemap.
  got <- verdicts(list("a.xml" = body, "note.md" = "x"))
  row <- got[got$code == "UNSUPPORTED_HTML_MASQUERADE", ]
  expect_identical(row$missed[[1L]], "Archive members were skipped")
  expect_false(gap %in% unlist(got$missed))
})

test_that("the addresses of a text sitemap are checked as those of XML", {
  verdict <- function(body, url) {
    cv_serve(stats::setNames(list(body), url))
    got <- check_verdicts(validate_sitemap(url))
    codes <- c(
      "PROTOCOL_URL_OUT_OF_SCOPE",
      "PROTOCOL_URL_FRAGMENT",
      "PROTOCOL_URL_NOT_ABSOLUTE",
      "PROTOCOL_DUPLICATE_LOC"
    )
    got$verdict[match(codes, got$code)]
  }
  addresses <- c("https://e.com/a", "https://e.com/b#c")
  text <- verdict(paste(addresses, collapse = "\n"), "https://e.com/s.txt")
  expect_identical(text, c("passed", "fired", "passed", "passed"))
  xml <- cv_urlset(cv_url(addresses[1]), cv_url(addresses[2]))
  expect_identical(verdict(xml, "https://e.com/s.xml"), text)
})

test_that("a sitemap that is also submitted has no gaps of a child", {
  index <- "https://e.com/index.xml"
  leaf <- "https://e.com/s.xml"
  cv_serve(stats::setNames(
    list(cv_index(cv_child(leaf)), cv_urlset(cv_url("https://e.com/a"))),
    c(index, leaf)
  ))
  verdict <- function(urls) {
    got <- cv_all(suppressWarnings(validate_sitemaps(urls)))
    got[["SCHEMA_UNKNOWN_NAMESPACE"]]
  }
  expect_identical(verdict(index), "partial")
  expect_identical(verdict(c(index, leaf)), "passed")
  expect_identical(verdict(c(leaf, index)), "passed")
})

test_that("a sitemap that discovery could not read is a gap", {
  home <- "https://e.com/"
  clean <- cv_urlset(cv_url("https://e.com/a"))
  audit <- function(robots = NULL, status = list(), ...) {
    bodies <- list(clean, "x")
    names(bodies) <- paste0(home, c("sitemap.xml", "sitemap_index.xml"))
    bodies[[paste0(home, "robots.txt")]] <- robots
    if (length(status) == 0L) {
      bodies[[2L]] <- NULL
    }
    cv_serve(bodies, status = status)
    found <- suppressWarnings(audit_sitemap(home, from = "root", ...))
    got <- check_verdicts(audit_findings(found))
    split(got, got$code)
  }
  bad <- "robots.txt names a sitemap by an unusable URL"
  cross <- "DISCOVERY_ROBOTS_SITEMAP_CROSS_HOST"
  got <- audit("Sitemap: /real.xml")
  expect_identical(got[[cross]]$verdict, "not-run")
  expect_identical(got[[cross]]$missed[[1L]], bad)
  expect_identical(got$FETCH_FAILED$verdict, "partial")
  expect_true(bad %in% got$PROTOCOL_URL_FRAGMENT$missed[[1L]])

  # One good line does not make up for a bad one.
  got <- audit("Sitemap: https://e.com/sitemap.xml\nSitemap: /real.xml")
  expect_identical(got[[cross]]$verdict, "partial")

  # A usual address that is not there is no gap, one that fails is.
  got <- audit("User-agent: *")
  expect_identical(got$FETCH_FAILED$verdict, "passed")
  down <- list("https://e.com/sitemap_index.xml" = 503L)
  got <- audit("User-agent: *", status = down)
  expect_identical(got$FETCH_FAILED$verdict, "partial")
  expect_identical(
    got$FETCH_FAILED$missed[[1L]],
    "A usual sitemap address gave no answer that can be read"
  )
})

test_that("a sitemap in an archive that nobody opened has no encoding", {
  verdicts <- function(members) {
    path <- withr::local_tempfile(fileext = ".tar.gz")
    withr::with_dir(withr::local_tempdir(), {
      for (name in names(members)) {
        writeLines(members[[name]], name)
      }
      utils::tar(path, names(members), compression = "gzip", tar = "internal")
    })
    got <- check_verdicts(validate_sitemap(path))
    split(got, got$code)
  }
  body <- cv_urlset(cv_url("https://e.com/a"))
  gap <- "A sitemap in the archive was not read"
  got <- verdicts(list("a.xml" = body, "b.smap" = body))$ENCODING_BOM_DETECTED
  expect_identical(got$verdict, "partial")
  expect_identical(got$missed[[1L]], gap)
  got <- verdicts(list("b.smap" = body))$ENCODING_BOM_DETECTED
  expect_identical(got$verdict, "not-run")
  expect_identical(got$missed[[1L]], gap)

  # The sitemaps an index lists may be on a server.
  index <- cv_index(cv_child("https://e.com/s.xml"))
  got <- verdicts(list("a.xml" = body, "i.xml" = index))$FETCH_FAILED
  expect_identical(got$verdict, "not-run")
  expect_identical(
    got$missed[[1L]],
    "A sitemap index in the archive was not read"
  )
})

test_that("a limit is named only if it stopped the run", {
  url <- function(name) sprintf("https://e.com/%s.xml", name)
  body <- cv_urlset(cv_url("https://e.com/a"))
  cv_serve(stats::setNames(
    list(
      cv_index(cv_child(url(c("n", "b")))),
      cv_index(cv_child(url(c("c", "d")))),
      body,
      body,
      body
    ),
    url(c("index", "n", "b", "c", "d"))
  ))
  got <- cv_agreed(
    url("index"),
    index_limits = index_limits(max_total_sitemaps = 2)
  )
  gaps <- unlist(got$missed)
  expect_true("INDEX_TOTAL_SITEMAPS_EXCEEDED" %in% gaps)
  expect_false("INDEX_TOTAL_URLS_EXCEEDED" %in% gaps)
})

test_that("an index none of whose sitemaps was read says so", {
  index <- "https://e.com/index.xml"
  gone <- cv_child("https://e.com/gone.xml")
  cv_serve(stats::setNames(list(cv_index(gone)), index))
  got <- cv_agreed(index)
  expect_identical(got$verdict[["INDEX_CYCLE_DETECTED"]], "not-run")
  expect_true(
    "None of the sitemaps of an index was read" %in%
      got$missed[["INDEX_CYCLE_DETECTED"]]
  )
})

test_that("a missing robotstxtr is named, not taken for a check left out", {
  local_mocked_bindings(robotstxtr_available = function() FALSE)
  path <- cv_file(cv_urlset(cv_url("https://e.com/a")))
  findings <- suppressWarnings(validate_sitemap(path, check_robots = TRUE))
  verdicts <- check_verdicts(findings)
  row <- verdicts[verdicts$code == "ROBOTS_DISALLOWED", ]
  expect_identical(
    report_check_reasons(row),
    evidence_no_robotstxtr()
  )
  expect_false("robots" %in% check_requests(verdicts)$layer)
})
