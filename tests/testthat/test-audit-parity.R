# One audit, however its rows are delivered (#68): collected, dropped, or handed
# to a callback leaf by leaf, an audit finds the same, and proves the same about
# every check. So does validate_sitemap() on the same source.

skip_if_not_installed("httr2")

# What an audit says, apart from its rows and the time each fetch took.
audit_facts <- function(audit) {
  sources <- audit_sources(audit)
  sources$timing <- NULL
  attr(sources, "body") <- NULL
  findings <- audit_findings(audit)
  c(
    finding_facts(findings),
    list(
      problems = audit_problems(audit),
      sources = sources,
      tree = audit_tree(audit)
    )
  )
}

finding_facts <- function(findings) {
  manifest <- findings_manifest(findings)
  baseline <- manifest$rulesets[[run_manifest_baseline]]
  list(
    findings = as.data.frame(findings),
    verdicts = check_verdicts(findings),
    gaps = baseline$evidence,
    checks = baseline$checks,
    totals = manifest$totals,
    levels = manifest$levels,
    layers = manifest$layers
  )
}

# Audit `url` in the three ways and compare them, and with the two single calls.
# `again` is what is requested more than once, and `rss` the pages that an RSS
# feed lists. Returns the collected audit.
expect_parity <- function(
  pages,
  leaves,
  url = op_url("index.xml"),
  ...,
  again = character(0),
  rss = character(0)
) {
  seen <- op_serve(pages)
  collected <- op_quiet(audit_sitemap(url, ...))
  requests <- seen$urls
  expect_identical(requests[duplicated(requests)], op_url(again))

  seen <- op_serve(pages)
  dropped <- op_quiet(audit_sitemap(url, ..., collect = FALSE))
  expect_identical(seen$urls, requests)

  seen <- op_serve(pages)
  got <- new.env()
  streamed <- op_quiet(audit_sitemap(
    url,
    ...,
    on_urls = function(rows, source) {
      got$urls <- c(got$urls, source$final_url)
      got$rows <- c(got$rows, list(rows))
    }
  ))
  expect_identical(seen$urls, requests)

  facts <- audit_facts(collected)
  for (audit in list(dropped, streamed)) {
    other <- audit_facts(audit)
    for (part in names(facts)) {
      expect_identical(other[[part]], facts[[part]], label = part)
    }
    expect_identical(nrow(audit_urls(audit)), 0L)
    expect_named(audit_urls(audit), names(audit_urls(collected)))
  }
  # One delivery per leaf that was read, in the order they were read.
  expect_identical(as.character(got$urls), op_url(leaves))
  rows <- do.call(rbind, c(list(empty_sitemap_rows()), got$rows))
  expect_identical(
    as.data.frame(project_typed_rows(rows, rows$loc %in% op_url(rss))),
    as.data.frame(audit_urls(collected))
  )
  for (audit in list(dropped, streamed)) {
    count <- attr(audit_urls(audit), "streamed_row_count")
    expect_identical(as.integer(count), nrow(audit_urls(collected)))
  }

  op_serve(pages)
  valid <- finding_facts(op_quiet(validate_sitemap(url, ...)))
  for (part in names(valid)) {
    expect_identical(facts[[part]], valid[[part]], label = part)
  }
  read <- op_quiet(read_sitemap(url, ...))
  expect_identical(
    as.data.frame(audit_urls(collected)),
    as.data.frame(read)[names(audit_urls(collected))]
  )
  expect_identical(facts$problems, problems(read))
  collected
}

verdict_of <- function(audit, code) {
  states <- check_verdicts(audit_findings(audit))
  states$verdict[match(code, states$code)]
}

test_that("a clean index is the same collected, dropped and streamed", {
  audit <- expect_parity(
    list(
      "index.xml" = op_index("a.xml", "b.txt", "c.xml"),
      "a.xml" = op_urlset("a1", "a2", lastmod = "2024-01-02T10:00:00Z"),
      "b.txt" = paste(op_url("b1"), op_url("b2"), sep = "\n"),
      "c.xml" = op_gzip(op_urlset("c1", lastmod = "2024-01-02T10:00:00Z"))
    ),
    c("a.xml", "b.txt", "c.xml")
  )
  expect_identical(nrow(audit_urls(audit)), 5L)
  expect_identical(verdict_of(audit, "PROTOCOL_LASTMOD_INVALID"), "passed")
})

test_that("a failed child changes nothing beside it", {
  audit <- expect_parity(
    list(
      "index.xml" = op_index("a.xml", "gone.xml", "cut.xml", "slow", "b.xml"),
      "a.xml" = op_urlset("a1", lastmod = "nope"),
      "cut.xml" = "<urlset><url>",
      "slow" = op_timeout,
      "b.xml" = op_urlset("b1")
    ),
    c("a.xml", "b.xml")
  )
  codes <- c("FETCH_FAILED", "FETCH_TIMEOUT", "UNSUPPORTED_FORMAT")
  expect_identical(verdict_of(audit, codes), rep("fired", 3L))
})

test_that("findings are capped over all leaves together", {
  withr::local_options(sitemapr.max_findings_per_code = 2)
  bad <- function(...) op_urlset(..., lastmod = "nope")
  audit <- expect_parity(
    list(
      "index.xml" = op_index("a.xml", "b.xml", "c.xml"),
      "a.xml" = bad("a1", "a2", "a3"),
      "b.xml" = bad("b1"),
      "c.xml" = bad("c1", "c2")
    ),
    c("a.xml", "b.xml", "c.xml")
  )
  found <- audit_findings(audit)
  expect_identical(sum(found$code == "PROTOCOL_LASTMOD_INVALID"), 2L)
  totals <- findings_manifest(found)$totals
  expect_identical(totals[["PROTOCOL_LASTMOD_INVALID"]], 6L)
})

test_that("a part of an index proves no check about the rest", {
  audit <- expect_parity(
    list(
      "index.xml" = list(status = 206L, body = op_index("a.xml")),
      "a.xml" = op_urlset("a1", lastmod = "2024-01-02T10:00:00Z")
    ),
    "a.xml"
  )
  codes <- c(
    "FETCH_TIMEOUT",
    "PROTOCOL_LASTMOD_INVALID",
    "PROTOCOL_URL_OUT_OF_SCOPE",
    "INDEX_CYCLE_DETECTED"
  )
  expect_identical(verdict_of(audit, codes), rep("partial", 4L))
})

test_that("an empty leaf is delivered too", {
  expect_parity(
    list(
      "index.xml" = op_index("none.xml", "a.xml"),
      "none.xml" = op_urlset(),
      "a.xml" = op_urlset("a1")
    ),
    c("none.xml", "a.xml")
  )
})

test_that("a nested index, a feed and a repeated child agree", {
  feed <- paste0(
    '<rss version="2.0"><channel><item><link>',
    op_url("f1"),
    "</link></item><item/></channel></rss>"
  )
  expect_parity(
    list(
      "index.xml" = op_index("in.xml", "feed.xml", "a.xml", "in.xml"),
      "in.xml" = op_index("a.xml", "b.xml", ""),
      "a.xml" = op_urlset("a1"),
      "b.xml" = op_urlset("b1"),
      "feed.xml" = feed
    ),
    c("a.xml", "b.xml", "feed.xml")
  )
})

test_that("children that redirect to one sitemap are two documents (#105)", {
  moved <- list(status = 301L, headers = list(Location = op_url("x.xml")))
  pages <- list(
    "index.xml" = op_index("a.xml", "b.xml"),
    "a.xml" = moved,
    "b.xml" = moved,
    "x.xml" = op_urlset("x1", "x2", lastmod = c("bad", "2024-01-02"))
  )
  leaves <- c("x.xml", "x.xml")
  findings <- audit_findings(expect_parity(pages, leaves, again = "x.xml"))
  # No finding on an entry 3 or 4, which the sitemap does not have.
  entries <- op_url("x.xml#entry:", 1:2)
  expect_setequal(findings$subject_ref, entries)
  expect_false("PROTOCOL_DUPLICATE_LOC" %in% findings$code)
  expect_false("PROTOCOL_LASTMOD_ALL_IDENTICAL" %in% findings$code)

  pages$x.xml <- op_urlset("x1", "x2")
  same <- expect_parity(pages, leaves, again = "x.xml")
  expect_identical(verdict_of(same, "PROTOCOL_LASTMOD_ALL_IDENTICAL"), "fired")
  pages$x.xml <- op_urlset("x1", "x2", lastmod = c("2024-01-02", "2024-01-03"))
  apart <- expect_parity(pages, leaves, again = "x.xml")
  expect_identical(
    verdict_of(apart, "PROTOCOL_LASTMOD_ALL_IDENTICAL"),
    "passed"
  )
})

test_that("a nested index keeps its gap beside a child at its URL (#105)", {
  moved <- list(status = 301L, headers = list(Location = op_url("x.xml")))
  visits <- new.env()
  visits$n <- 0L
  pages <- list(
    "index.xml" = op_index("a.xml", "b.xml"),
    "a.xml" = moved,
    "b.xml" = moved,
    "c.xml" = op_urlset("c1"),
    "x.xml" = function() {
      visits$n <- visits$n + 1L
      if (visits$n %% 2L == 1L) op_urlset("x1") else op_index("c.xml")
    }
  )
  audit <- expect_parity(pages, c("x.xml", "c.xml"), again = "x.xml")
  expect_identical(audit_tree(audit)$status, rep("accepted", 3L))
  # Nobody checks the dates that a nested index gives its children.
  checks <- finding_facts(audit_findings(audit))$checks
  dates <- checks$code == "PROTOCOL_LASTMOD_INVALID"
  at <- dates & checks$source == op_url("x.xml")
  expect_setequal(checks$state[at], c("passed", "blocked"))
  expect_identical(verdict_of(audit, "PROTOCOL_LASTMOD_INVALID"), "partial")
})

test_that("each visit to one URL has the dialect it was read in (#105)", {
  moved <- list(status = 301L, headers = list(Location = op_url("x.xml")))
  pages <- list(
    "index.xml" = op_index("a.xml", "b.xml"),
    "a.xml" = moved,
    "b.xml" = moved
  )
  visits <- new.env()
  visits$n <- 0L
  # An RSS date is no W3C date, so only the feed may hold one (#87).
  date <- "Tue, 02 Jan 2024 10:00:00 GMT"
  feed <- sprintf(
    paste0(
      '<rss version="2.0"><channel><item><link>%s</link>',
      "<pubDate>%s</pubDate></item></channel></rss>"
    ),
    op_url("f1"),
    date
  )
  pages$x.xml <- function() {
    visits$n <- visits$n + 1L
    if (visits$n %% 2L == 1L) feed else op_urlset("x1", lastmod = date)
  }
  leaves <- c("x.xml", "x.xml")
  audit <- expect_parity(pages, leaves, again = "x.xml", rss = "f1")
  dates <- audit_findings(audit)$code == "PROTOCOL_LASTMOD_INVALID"
  expect_identical(sum(dates), 1L)
})

test_that("an index behind an odd comment is read as one (#102)", {
  audit <- expect_parity(
    list(
      "index.xml" = paste0("<!--><feed> -->", op_index("feed.xml", "a.xml")),
      "feed.xml" = paste0(
        '<!--><urlset> --><rss version="2.0"><channel><item><link>',
        op_url("f1"),
        "</link></item></channel></rss>"
      ),
      "a.xml" = paste0("<!---><html> -->", op_urlset("a1"))
    ),
    c("feed.xml", "a.xml")
  )
  expect_identical(audit_urls(audit)$loc, op_url(c("f1", "a1")))
  expect_identical(audit_tree(audit)$status, c("accepted", "accepted"))
})

test_that("an index whose DOCTYPE names a tag is read as one (#102)", {
  dtd <- '<!DOCTYPE %s SYSTEM "x><feed>">'
  audit <- expect_parity(
    list(
      "index.xml" = paste0(
        sprintf(dtd, "sitemapindex"),
        op_index("gone.xml", "a.xml")
      ),
      "a.xml" = paste0(sprintf(dtd, "urlset"), op_urlset("a1", lastmod = "x"))
    ),
    "a.xml"
  )
  expect_identical(audit_urls(audit)$loc, op_url("a1"))
  expect_in(
    c("FETCH_FAILED", "PROTOCOL_LASTMOD_INVALID"),
    audit_findings(audit)$code
  )
})

test_that("a sitemap taken for a feed never passes its checks (#102)", {
  refused <- check_verdicts(validate_sitemap(op_file("<foo/>")))
  # Should the sniffer be wrong again, the index counts as unread.
  local_mocked_bindings(sniff_format = function(bytes) "feed")
  findings <- validate_sitemap(op_file(op_index("a.xml")))
  expect_identical(findings$code, "UNSUPPORTED_ROOT")
  expect_identical(check_verdicts(findings)$verdict, refused$verdict)
})

test_that("a budget that stops the traversal leaves the same gaps", {
  audit <- expect_parity(
    list(
      "index.xml" = op_index("a.xml", "b.xml", "c.xml"),
      "a.xml" = op_urlset("a1", "a2"),
      "b.xml" = op_urlset("b1", "b2"),
      "c.xml" = op_urlset("c1")
    ),
    "a.xml",
    index_limits = index_limits(max_total_urls = 3)
  )
  code <- "INDEX_TOTAL_URLS_EXCEEDED"
  expect_identical(verdict_of(audit, code), "fired")
})

test_that("a single document is delivered once, and only with rows", {
  expect_parity(list("a.xml" = op_urlset("a1")), "a.xml", op_url("a.xml"))
  expect_parity(list("n.xml" = op_urlset()), character(0), op_url("n.xml"))
})

test_that("a cut gzip stream has one gap, and a cut document another", {
  part <- function(body) list(status = 206L, body = body)
  op_serve(list(
    "cut.gz" = part(head(op_gzip(op_urlset("a1")), -12L)),
    "a.xml" = part(op_urlset("a1"))
  ))
  reasons <- function(findings) {
    unlist(lapply(finding_facts(findings)$gaps$profiles, `[[`, "reason"))
  }
  for (page in c("cut.gz", "a.xml")) {
    valid <- reasons(validate_sitemap(op_url(page)))
    audit <- reasons(audit_findings(audit_sitemap(op_url(page))))
    expect_identical(audit, valid)
    # What the server cut off a stream that is corrupt is not told apart.
    expect_identical(
      "The server sent only part of the file" %in% valid,
      page == "a.xml"
    )
  }
})

test_that("a corrupt gzip file behind a redirect has its final URL (#101)", {
  op_serve(list(
    "old.gz" = list(status = 301L, headers = list(Location = op_url("new.gz"))),
    "new.gz" = head(op_gzip(op_urlset("a1")), -12L)
  ))
  broken <- function(findings) {
    named <- findings$code == "UNSUPPORTED_MALFORMED_GZIP"
    findings$subject_ref[named]
  }
  expect_identical(broken(validate_sitemap(op_url("old.gz"))), op_url("new.gz"))
  audit <- audit_sitemap(op_url("old.gz"))
  expect_identical(broken(audit_findings(audit)), op_url("new.gz"))
  # The problem is about the source as it was given, as in a batch read.
  expect_identical(audit_problems(audit)$subject_ref, op_url("old.gz"))
})

test_that("a fetched tar.gz is refused in the same words everywhere (#101)", {
  op_serve(list("s.tar.gz" = op_gzip(op_tar(list("a.xml" = op_urlset("a"))))))
  url <- op_url("s.tar.gz")
  message <- paste(
    "tar.gz archives are supported only as local files,",
    "not over the network."
  )
  expect_error(read_sitemap(url), message, fixed = TRUE)
  batch <- op_quiet(read_sitemap(c(url, op_url("other"))))
  problems <- rbind(
    attr(batch, "problems")[1L, ],
    audit_problems(audit_sitemap(url))
  )
  expect_match(problems$message, message, fixed = TRUE)
})

test_that("a file compressed twice is refused everywhere (#98)", {
  twice <- op_gzip(op_gzip(op_urlset("a1")))
  op_serve(list("twice.gz" = twice))
  message <- "Unsupported sitemap content (sniffed format: gzip)."
  for (source in c(op_file(twice, ".xml.gz"), op_url("twice.gz"))) {
    refused <- expect_error(
      read_sitemap(source),
      message,
      fixed = TRUE,
      class = "sitemapr_unsupported_format"
    )
    audit <- audit_sitemap(source)
    expect_identical(nrow(audit_urls(audit)), 0L)
    batch <- op_quiet(read_sitemap(c(source, op_url("other"))))
    problems <- audit_problems(audit)
    expect_identical(problems, attr(batch, "problems")[1L, ])
    expect_match(problems$message, conditionMessage(refused), fixed = TRUE)
    expect_in("UNSUPPORTED_FORMAT", audit_findings(audit)$code)
    expect_identical(
      finding_facts(audit_findings(audit)),
      finding_facts(validate_sitemap(source))
    )
  }
})

test_that("rows that cannot be made leave the evidence of the checks", {
  withr::local_options(sitemapr.archive.max_files = 2)
  sources <- c(
    root = op_file("<foo><bar/></foo>"),
    feed = op_file('<feed xmlns="urn:x"><entry/></feed>'),
    html = op_file("<!doctype html><html><body>404</body></html>"),
    cut = op_file("<urlset><url>"),
    gzip = op_file(head(op_gzip(op_urlset("a")), -12L)),
    files = op_file(op_gzip(op_tar(rep(list(a.xml = op_urlset("a")), 3L))))
  )
  for (name in names(sources)) {
    path <- sources[[name]]
    expect_error(read_sitemap(path), class = "rlang_error")
    valid <- finding_facts(op_quiet(validate_sitemap(path)))
    expect_gt(nrow(valid$findings), 0L)
    for (collect in c(TRUE, FALSE)) {
      audit <- op_quiet(audit_sitemap(path, collect = collect))
      expect_identical(nrow(audit_problems(audit)), 1L)
      facts <- finding_facts(audit_findings(audit))
      for (part in names(valid)) {
        expect_identical(facts[[part]], valid[[part]], label = c(name, part))
      }
    }
  }
})

test_that("callback failures end the audit, whatever class they have", {
  op_serve(list(
    "index.xml" = op_index("a.xml", "b.xml"),
    "a.xml" = op_urlset("a1"),
    "b.xml" = op_urlset("b1")
  ))
  seen <- new.env()
  seen$calls <- 0L
  boom <- rlang::catch_cnd(audit_sitemap(
    op_url("index.xml"),
    on_urls = function(rows, source) {
      seen$calls <- seen$calls + 1L
      if (seen$calls == 2L) rlang::abort("boom", class = "sitemapr_timeout")
    }
  ))
  expect_s3_class(boom, "sitemapr_stream_callback_error")
  expect_identical(boom$leaf, op_url("b.xml"))
  expect_s3_class(boom$parent, "sitemapr_timeout")
  expect_identical(seen$calls, 2L)
})

test_that("robots.txt files are fetched in the order of the children's URLs", {
  skip_if_not_installed("robotstxtr")
  on_host <- function(host, x) sub("example.com", host, x, fixed = TRUE)
  seen <- op_serve(list(
    "index.xml" = op_index("b.xml", "a.xml"),
    "a.xml" = on_host("one.com", op_urlset("p")),
    "b.xml" = on_host("two.com", op_urlset("p"))
  ))
  op_quiet(validate_sitemap(op_url("index.xml"), check_robots = TRUE))
  robots <- grep("example.com", seen$urls, value = TRUE, invert = TRUE)
  expect_identical(
    robots,
    c("https://one.com/robots.txt", "https://two.com/robots.txt")
  )
})

test_that("the shared path runs engine rules and robots checks for an audit", {
  skip_if_not_installed("robotstxtr")
  # audit_sitemap() has no arguments for them yet (#83).
  op_serve(list(
    "index.xml" = op_index("a.xml", "feed.xml"),
    "a.xml" = op_urlset("a1", "private/a2", lastmod = c("bad", "2024-01-02")),
    "feed.xml" = '<rss version="2.0"><channel/></rss>',
    "robots.txt" = "User-agent: *\nDisallow: /private/"
  ))
  source <- sitemap_public_source_records(op_url("index.xml"))
  for (engine in c("google", "yandex")) {
    ruleset <- findings_ruleset_spec(engine, ruleset_context())
    want <- op_quiet(validate_sitemap_ruleset(
      op_url("index.xml"),
      sitemap_ruleset = engine,
      check_robots = TRUE
    ))
    expect_in("ROBOTS_DISALLOWED", want$code)
    for (delivery in list(NULL, stream_delivery(NULL))) {
      robots <- resolve_ruleset_robots_axis(NULL, "*")
      run <- source_run(
        default_user_agent(),
        fetch_limits(),
        index_limits(),
        request_policy(),
        rows = TRUE,
        checks = list(
          mode = "strict",
          ruleset = ruleset,
          robots_ctx = resolve_robots_context(TRUE, robots)
        ),
        delivery = delivery
      )
      out <- op_quiet(audit_one_source(source, run))
      got <- add_call_evidence(
        findings_cap_per_code(out$findings, ruleset),
        call_evidence(option_evidence(TRUE, pages = FALSE, root = FALSE))
      )
      got <- run_manifest_set_settings(got, run_settings(run))
      expect_identical(as.data.frame(got), as.data.frame(want))
    }
  }
})
