# compare_sitemap_audits() where an audit does not have all rows: the cap cut
# the findings of a code, or the URLs were streamed (R/row-digests.R, #155).

skip_on_cran()

# An audit of a sitemap with `n` entries, of which those in `bad` have a
# priority that is out of range.
cut_audit <- function(bad, n = 150L, host = "https://shop.test/", ...) {
  priority <- rep("0.5", n)
  priority[bad] <- "7.5"
  dir <- withr::local_tempdir()
  withr::local_dir(dir)
  writeLines(
    c(
      '<urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">',
      sprintf(
        "<url><loc>%sp%d</loc><priority>%s</priority></url>",
        host,
        seq_len(n),
        priority
      ),
      "</urlset>"
    ),
    "sitemap.xml"
  )
  audit_sitemap("sitemap.xml", offline = TRUE, ...)
}

priority_code <- "PROTOCOL_PRIORITY_OUT_OF_RANGE"

change_counts <- function(diff, component) {
  counts <- summary(diff)
  counts <- counts[counts$component == component, ]
  unlist(as.list(counts[-1L]))
}

counts_of <- function(added = 0L, removed = 0L, changed = 0L, unlisted = 0L) {
  c(added = added, removed = removed, changed = changed, unlisted = unlisted)
}

no_unlisted <- function() audit_diff_unlisted()

# ---- findings that the cap cut -----------------------------------------------

test_that("a problem that is fixed does not list one that moved up as added", {
  old <- cut_audit(1:150)
  new <- cut_audit(2:150)
  diff <- compare_sitemap_audits(old, new)

  expect_identical(change_counts(diff, "findings"), counts_of(removed = 1L))
  expect_match(diff$components$findings$removed$subject_ref, "#entry:1$")
  expect_identical(diff$unlisted, no_unlisted())
  expect_false(audit_unchanged(diff))

  back <- compare_sitemap_audits(new, old)
  expect_identical(change_counts(back, "findings"), counts_of(added = 1L))
  expect_match(back$components$findings$added$subject_ref, "#entry:1$")
})

test_that("a change below the cut is told without a row", {
  old <- cut_audit(1:150)
  # Entry 99 sorts after the rows that the cap kept.
  new <- cut_audit(setdiff(1:150, 99))
  diff <- compare_sitemap_audits(old, new)

  expect_identical(change_counts(diff, "findings"), counts_of(unlisted = 1L))
  expect_identical(diff$unlisted$component, "findings")
  expect_identical(diff$unlisted$subject, priority_code)
  expect_identical(diff$unlisted$old, 150)
  expect_identical(diff$unlisted$new, 149)
  expect_true(diff$unlisted$changed)
  expect_false(audit_unchanged(diff))
  expect_output(
    print(diff),
    paste0(
      "changed, in rows that an audit did not keep:\n",
      "    findings PROTOCOL_PRIORITY_OUT_OF_RANGE: 150 -> 149"
    ),
    fixed = TRUE
  )
})

test_that("a change below the cut is told when the number stays the same", {
  old <- cut_audit(setdiff(1:151, 99), n = 151L)
  new <- cut_audit(setdiff(1:151, 98), n = 151L)
  diff <- compare_sitemap_audits(old, new)

  expect_false(audit_unchanged(diff))
  expect_identical(diff$unlisted$old, 150)
  expect_identical(diff$unlisted$new, 150)
  expect_identical(nrow(diff$components$findings$added), 0L)
  expect_identical(nrow(diff$components$findings$removed), 0L)
})

test_that("a cut audit that found the same is unchanged", {
  old <- cut_audit(1:150)
  expect_true(audit_unchanged(compare_sitemap_audits(old, cut_audit(1:150))))

  # Another cap is a setting, and no change of the site.
  withr::local_options(sitemapr.max_findings_per_code = Inf)
  whole <- cut_audit(1:150)
  expect_identical(sum(whole$findings$code == priority_code), 150L)
  for (diff in list(
    compare_sitemap_audits(old, whole),
    compare_sitemap_audits(whole, old)
  )) {
    expect_true(audit_unchanged(diff))
    expect_identical(diff$unlisted, no_unlisted())
  }
})

test_that("a code that is cut in one audit only is compared in full", {
  whole <- cut_audit(1:100)
  cut <- cut_audit(1:103)
  expect_false("REPORT_TRUNCATED" %in% whole$findings$code)
  diff <- compare_sitemap_audits(whole, cut)

  # The whole table shows that its audit did not find 101 and 102. The cut one
  # leaves out other rows, so what it left out is told as a number.
  expect_identical(nrow(diff$components$findings$removed), 0L)
  expect_true(all(
    sub("^.*:", "", diff$components$findings$added$subject_ref) %in% 101:103
  ))
  expect_false(audit_unchanged(diff))
})

test_that("a cut code is compared under each engine that both checked", {
  old <- cut_audit(1:150, checks = c("google", "yandex"))
  same <- cut_audit(1:150, checks = c("google", "bing"))
  expect_true(audit_unchanged(compare_sitemap_audits(old, same)))
  expect_true(audit_unchanged(compare_sitemap_audits(old, cut_audit(1:150))))

  new <- cut_audit(setdiff(1:150, 99), checks = c("google", "bing"))
  diff <- compare_sitemap_audits(old, new)
  expect_identical(nrow(diff$components$findings$removed), 0L)
  expect_identical(nrow(diff$components$findings$added), 0L)
  expect_identical(unique(diff$unlisted$subject), priority_code)
  expect_match(diff$unlisted$rulesets, "sitemaps.org", fixed = TRUE)
  expect_output(print(diff), "OUT_OF_RANGE under sitemaps.org", fixed = TRUE)
})

test_that("tables put together again have no number of cut rows by engine", {
  # The one row that tells of the cut counts what was left out under any.
  withr::local_options(sitemapr.max_findings_per_code = 2)
  rebuilt <- function(checks) {
    audit <- cut_audit(1:4, n = 5L, checks = checks)
    sitemap_audit(audit_urls(audit), tibble::as_tibble(audit_findings(audit)))
  }
  diff <- compare_sitemap_audits(
    cut_audit(1:4, n = 5L),
    rebuilt(c("google", "yandex"))
  )
  expect_identical(change_counts(diff, "findings")[["added"]], 0L)
  expect_false(any(diff$unlisted$changed, na.rm = TRUE))
})

test_that("a row below the cut that has another severity is not added", {
  # As in strict mode, of which the other audit knows nothing.
  withr::local_options(sitemapr.max_findings_per_code = 2)
  cut <- cut_audit(1:4, n = 5L)
  withr::local_options(sitemapr.max_findings_per_code = 100)
  whole <- cut_audit(1:4, n = 5L)
  at <- whole$findings$code == priority_code
  expect_false("error" %in% whole$findings$severity[at])
  whole$findings$severity[at] <- "error"
  for (diff in list(
    compare_sitemap_audits(cut, whole),
    compare_sitemap_audits(whole, cut)
  )) {
    listed <- diff$components$findings
    expect_false(priority_code %in% c(listed$added$code, listed$removed$code))
    expect_true(priority_code %in% listed$changed$code)
  }
})

test_that("a cut table without a record may have changed", {
  audit <- cut_audit(1:150)
  attr(audit$findings, "run_manifest") <- NULL
  diff <- compare_sitemap_audits(audit, audit)

  expect_false(audit_unchanged(diff))
  expect_identical(diff$unlisted$changed, NA)
  expect_identical(diff$unlisted$old, 150)
  expect_output(
    print(diff),
    paste0(
      "may have changed, as an audit has no record of all its rows:\n",
      "    findings PROTOCOL_PRIORITY_OUT_OF_RANGE: 150 -> 150"
    ),
    fixed = TRUE
  )
  # Another number is a change, even so.
  fewer <- compare_sitemap_audits(audit, cut_audit(setdiff(1:150, 99)))
  expect_true(fewer$unlisted$changed)
})

test_that("a record counts only while the table has the rows it is of", {
  audit <- cut_audit(1:150)
  edited <- audit
  at <- which(edited$findings$code == priority_code)[[5L]]
  edited$findings$severity[[at]] <- "fatal"
  diff <- compare_sitemap_audits(audit, edited)

  expect_identical(diff$components$findings$changed$severity, "fatal")
  expect_identical(diff$unlisted$changed, NA)
})

test_that("a code that is not cut is compared next to one that is", {
  old <- cut_audit(1:150)
  new <- cut_audit(1:150)
  new$findings <- new$findings[new$findings$code != "REPORT_TRUNCATED", ]
  one <- new$findings[1L, ]
  one$code <- "PROTOCOL_LASTMOD_FUTURE"
  new$findings <- rbind(new$findings, one)
  diff <- compare_sitemap_audits(old, new)
  expect_identical(
    diff$components$findings$added$code,
    "PROTOCOL_LASTMOD_FUTURE"
  )
})

test_that("more than ten subjects are cut in the printout", {
  rows <- audit_diff_unlisted(
    rep("urls", 12L),
    sprintf("https://shop.test/%d.xml", 1:12),
    rep(100000, 12L),
    c(NA, rep(2, 11L)),
    rep(TRUE, 12L)
  )
  withr::local_options(scipen = -5, OutDec = ",")
  out <- capture.output(audit_diff_print_unlisted(rows))
  expect_length(out, 12L)
  expect_identical(
    out[[2L]],
    "    urls of https://shop.test/1.xml: 100000 -> unknown"
  )
  expect_identical(out[[12L]], "    and 2 more, in `unlisted`")
})

# ---- URLs that were streamed -------------------------------------------------

test_that("two streamed audits with other URLs are not unchanged", {
  old <- cut_audit(integer(0), 10L, "https://aaaa.test/", collect = FALSE)
  new <- cut_audit(integer(0), 10L, "https://bbbb.test/", collect = FALSE)
  diff <- compare_sitemap_audits(old, new)

  expect_false(audit_unchanged(diff))
  expect_identical(change_counts(diff, "urls"), counts_of(unlisted = 1L))
  expect_identical(diff$unlisted$subject, "sitemap.xml")
  expect_identical(c(diff$unlisted$old, diff$unlisted$new), c(10, 10))
  expect_output(
    print(diff),
    "    urls of sitemap.xml: 10 -> 10",
    fixed = TRUE
  )
})

test_that("a streamed audit is unchanged when its rows are the same", {
  stream <- function() cut_audit(3, 10L, collect = FALSE)
  expect_true(audit_unchanged(compare_sitemap_audits(stream(), stream())))
  # Also against one that kept its rows.
  kept <- cut_audit(3, 10L)
  expect_true(audit_unchanged(compare_sitemap_audits(stream(), kept)))
  expect_true(audit_unchanged(compare_sitemap_audits(kept, stream())))
  kept$urls <- kept$urls[-1L, ]
  diff <- compare_sitemap_audits(kept, stream())
  expect_identical(c(diff$unlisted$old, diff$unlisted$new), c(9, 10))
})

test_that("a streamed feed has the record of its collected rows", {
  dir <- withr::local_tempdir()
  withr::local_dir(dir)
  writeLines(
    c(
      '<rss version="2.0"><channel><title>t</title>',
      "<link>https://a.test/</link><description>d</description><item>",
      "<link>https://a.test/1</link>",
      "<pubDate>Tue, 02 Jan 2024 03:04:05 GMT</pubDate></item></channel></rss>"
    ),
    "feed.xml"
  )
  kept <- audit_sitemap("feed.xml", offline = TRUE)
  expect_identical(nrow(kept$urls), 1L)
  streamed <- audit_sitemap("feed.xml", offline = TRUE, collect = FALSE)
  expect_true(audit_unchanged(compare_sitemap_audits(kept, streamed)))
})

test_that("streamed URLs without a record may have changed", {
  audit <- cut_audit(integer(0), 10L, collect = FALSE)
  attr(audit$urls, "streamed_sitemaps") <- NULL
  diff <- compare_sitemap_audits(audit, audit)

  expect_false(audit_unchanged(diff))
  expect_identical(diff$unlisted$subject, NA_character_)
  expect_identical(diff$unlisted$changed, NA)
  expect_output(print(diff), "urls of all sitemaps: 10 -> 10", fixed = TRUE)

  # Another number is a change, even so.
  attr(audit$urls, "streamed_row_count") <- 11
  other <- cut_audit(integer(0), 10L, collect = FALSE)
  expect_true(compare_sitemap_audits(audit, other)$unlisted$changed)
})

test_that("a record in another format is not compared", {
  audit <- cut_audit(integer(0), 10L, collect = FALSE)
  later <- audit
  attr(attr(later$urls, "streamed_sitemaps"), "format") <- 2L
  expect_identical(
    compare_sitemap_audits(audit, later)$unlisted$changed,
    NA
  )
})

# ---- rows with the same key --------------------------------------------------

test_that("one of two equal URLs that is gone is a change", {
  twice <- sitemap_audit(
    urls = sitemap_rows(loc = c("https://shop.test/a", "https://shop.test/a"))
  )
  once <- sitemap_audit(urls = sitemap_rows(loc = "https://shop.test/a"))
  diff <- compare_sitemap_audits(twice, once)
  expect_identical(change_counts(diff, "urls"), counts_of(removed = 1L))
  expect_true(audit_unchanged(compare_sitemap_audits(twice, twice)))
})

test_that("the second row with a key is compared too", {
  build <- function(priority) {
    sitemap_audit(
      urls = sitemap_rows(
        loc = rep("https://shop.test/a", 2L),
        priority = priority
      )
    )
  }
  diff <- compare_sitemap_audits(build(c("0.1", "0.2")), build(c("0.1", "0.3")))
  expect_identical(change_counts(diff, "urls"), counts_of(changed = 1L))
  expect_identical(diff$components$urls$changed$priority, "0.3")
})

test_that("another language of a link is a change", {
  audit <- function(lang, ...) {
    page <- paste0(
      "<url><loc>https://a.test/1</loc><x:link rel='alternate' hreflang='",
      lang,
      "' href='https://a.test/1'/></url>"
    )
    space <- "xmlns:x='http://www.w3.org/1999/xhtml'"
    path <- file.path(dir, "s.xml")
    writeLines(sprintf("<urlset %s %s>%s</urlset>", op_ns, space, page), path)
    audit_sitemap(path, ...)
  }
  dir <- withr::local_tempdir()
  diff <- compare_sitemap_audits(audit("en"), audit("de"))
  expect_identical(change_counts(diff, "urls"), counts_of(changed = 1L))
  diff <- compare_sitemap_audits(
    audit("en", collect = FALSE),
    audit("de", collect = FALSE)
  )
  expect_identical(change_counts(diff, "urls"), counts_of(unlisted = 1L))
  same <- compare_sitemap_audits(audit("en"), audit("en", collect = FALSE))
  expect_identical(change_counts(same, "urls"), counts_of())
})

test_that("the order of the columns is no change", {
  path <- op_file(op_urlset("a", "b"))
  audit <- audit_sitemap(path)
  audit$urls <- audit$urls[rev(names(audit$urls))]
  diff <- compare_sitemap_audits(audit, audit_sitemap(path, collect = FALSE))
  expect_true(audit_unchanged(diff))
})

# ---- the digest --------------------------------------------------------------

test_that("a digest does not depend on the order or on how rows are split", {
  text <- c("a", "b", "b", "c")
  key <- c("x", "x", "y", "x")
  all <- digest_rows(text, key)
  expect_identical(all$rows, c(3L, 1L))
  shuffled <- digest_rows(rev(text), rev(key))
  expect_identical(shuffled$digest[match(all$key, shuffled$key)], all$digest)
  parts <- digest_add(
    digest_rows("a", "x")$digest,
    digest_rows(c("b", "c"), c("x", "x"))$digest
  )
  expect_identical(parts, all$digest[[1L]])
  expect_identical(
    digest_add(parts, digest_rows("a", "x")$digest, -1),
    digest_rows(c("b", "c"), c("x", "x"))$digest
  )
  expect_identical(digest_add(digest_none, digest_none, -1), digest_none)
})

test_that("cells read a field at a time have the text of each alone", {
  one <- function(cells) vapply(cells, audit_diff_serialize_value, "")
  same <- finding_evidence(c("a", NA, "\u00e9"), c(1L, NA, 100000L))
  other <- list(excerpt = "a", line = 1.5, column = NA)
  lists <- list(
    same,
    c(same, list(other)),
    list(list(a = 1:2, b = list(1)), list(a = 3L, b = NULL)),
    list(list(a = 1), list(b = 1)),
    list(list(1, 2), list(3)),
    list(c(a = "x"), c(a = "y")),
    list(list(a = c(b = "x")), list(a = c(c = "x"))),
    list(list("a\"b" = "\\"), list("a\"b" = "\"")),
    lapply(c("en", "de"), function(x) structure(list(a = 1), lang = x))
  )
  for (cells in lists) {
    expect_identical(audit_diff_serialize_cells(cells), one(cells))
  }
  expect_identical(
    one(same)[[3L]],
    "{\"excerpt\"=\"\u00e9\",\"line\"=100000,\"column\"=<NA>}"
  )
})

test_that("only cells that say the same have the same text", {
  link <- function(...) structure(list(), ...)
  cells <- list(
    list(link(href = "/b,title=b", title = "c")),
    list(link(href = "/b", title = "b,title=c")),
    list(link(href = "/b\"", title = "c")),
    list(link(href = "/b\\\"", title = "c")),
    list(link(href = "/b")),
    link(href = "/b"),
    list(list(href = "/b")),
    list("a", "b"),
    list("a,b"),
    list("a;b"),
    list(c("a", "b")),
    list("a\",\"b"),
    list(a = "b"),
    list("a=b"),
    list(c(a = "b")),
    list(list("a"), "b"),
    list(list("a", "b")),
    list(1),
    list("1"),
    list(TRUE),
    list("TRUE"),
    list(NA),
    list("<NA>"),
    list("NA"),
    list(""),
    list(character(0L)),
    list(list())
  )
  one <- vapply(cells, audit_diff_serialize_value, "")
  expect_identical(anyDuplicated(one), 0L)
  rows <- tibble::tibble(cell = c(cells, list(list())))
  expect_identical(anyDuplicated(audit_diff_row_keys(rows, "cell")), 0L)
})

test_that("the order of attributes in an XML element is no change", {
  audit <- function(attributes, collect) {
    op_serve(list(
      "s.xml" = sprintf(
        paste0(
          "<urlset %s xmlns:x=\"http://www.w3.org/1999/xhtml\"><url>",
          "<loc>%sa</loc><x:link rel=\"alternate\" %s/></url></urlset>"
        ),
        op_ns,
        op_site,
        attributes
      )
    ))
    op_quiet(audit_sitemap(op_url("s.xml"), collect = collect))
  }
  one <- "hreflang=\"en\" href=\"https://a.test/b,hreflang=de\""
  for (collect in c(TRUE, FALSE)) {
    before <- audit(one, collect)
    after <- audit(
      "href=\"https://a.test/b,hreflang=de\" hreflang=\"en\"",
      TRUE
    )
    diff <- compare_sitemap_audits(before, after)
    expect_identical(change_counts(diff, "urls"), counts_of())
    other <- audit(
      "hreflang=\"de,href=https://a.test/b\" href=\"en\"",
      collect
    )
    diff <- compare_sitemap_audits(before, other)
    changed <- if (collect) {
      counts_of(changed = 1L)
    } else {
      counts_of(unlisted = 1L)
    }
    expect_identical(change_counts(diff, "urls"), changed)
  }
})

test_that("text that is not valid in its encoding is escaped by its bytes", {
  bad <- "\"\xff"
  text <- audit_diff_serialize_value(list(bad))
  expect_identical(
    charToRaw(text),
    c(charToRaw("{\"\\\""), as.raw(0xff), charToRaw("\"}"))
  )
  accent <- audit_diff_serialize_value(list("\"\u00e9"))
  expect_identical(accent, "{\"\\\"\u00e9\"}")
  expect_identical(Encoding(accent), "UTF-8")
})

test_that("a digest is the same on every machine and in every session", {
  urls <- sitemap_rows(
    loc = c("https://shop.test/caf\u00e9", "https://shop.test/b"),
    lastmod = c("2024-01-02T03:04:05Z", NA),
    priority = c("0.5", NA)
  )
  urls$source_sitemap <- "https://shop.test/sitemap.xml"
  urls <- project_typed_rows(urls, logical(2L))
  pinned <- digest_urls(urls)
  expect_identical(pinned$rows, 2L)
  # Another value means that a saved audit no longer compares: change
  # row_digest_format with it.
  expect_identical(pinned$digest, "100351ebac1f4accbd5228295382")

  withr::local_options(OutDec = ",", scipen = -9, digits = 3)
  withr::local_timezone("Asia/Tokyo")
  withr::local_locale(c(LC_CTYPE = "C", LC_COLLATE = "C"))
  expect_identical(digest_urls(urls[2:1, ]), pinned)
})

test_that("the record of a stream does not depend on the order of requests", {
  one <- stream_delivery(NULL)
  other <- stream_delivery(NULL)
  rows <- function(name, n) {
    out <- sitemap_rows(
      loc = sprintf("https://shop.test/%s%d", name, seq_len(n))
    )
    out$source_sitemap <- paste0("https://shop.test/", name, ".xml")
    out
  }
  record_streamed(one, rows("a", 2L))
  record_streamed(one, rows("b", 3L))
  record_streamed(one, rows("a", 1L))
  record_streamed(other, rows("b", 3L))
  record_streamed(other, rows("a", 1L))
  record_streamed(other, rows("a", 2L))
  record_streamed(other, rows("a", 0L))
  expect_identical(streamed_sitemaps(one), streamed_sitemaps(other))
  expect_identical(streamed_sitemaps(one)$rows, c(3L, 3L))
  expect_identical(nrow(streamed_sitemaps(stream_delivery(NULL))), 0L)
})
