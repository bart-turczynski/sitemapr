# RSS dates are RFC 822, Atom and XML dates are W3C (#87).

rss_feed <- function(dates) {
  items <- sprintf(
    "<item><link>https://example.com/%d</link><pubDate>%s</pubDate></item>",
    seq_along(dates),
    dates
  )
  paste0(
    '<rss version="2.0"><channel>',
    paste(items, collapse = ""),
    "</channel></rss>"
  )
}

feed_file <- function(xml, env = parent.frame()) {
  path <- withr::local_tempfile(fileext = ".xml", .local_envir = env)
  writeLines(xml, path)
  path
}

rfc822_iso <- function(x) format(parse_rfc822(x), "%Y-%m-%dT%H:%M:%SZ")

test_that("parse_rfc822() reads the RFC 822 forms", {
  expect_identical(
    rfc822_iso(c(
      "Mon, 06 Sep 2010 16:45:00 +0000",
      "6 Sep 2010 16:45 GMT",
      "mon, 6 sep 10 16:45:00 ut",
      "06 Sep 2010 12:45:00 EDT",
      "06 Sep 2010 22:15:00 +0530",
      "06 Sep 2010 16:45:00 +0000 (UTC)",
      "06 Sep (a (b) \\) c) 2010 16:45:00 GMT",
      " 06  Sep 2010 16:45:00Z "
    )),
    rep("2010-09-06T16:45:00Z", 8L)
  )
  expect_identical(rfc822_iso("29 Feb 96 00:00 GMT"), "1996-02-29T00:00:00Z")
  expect_identical(rfc822_iso("31 Dec 2010 23:00 PST"), "2011-01-01T07:00:00Z")
})

test_that("parse_rfc822() gives NA for anything else", {
  bad <- c(
    NA,
    "",
    "2010-09-06",
    "2010-09-06T16:45:00Z",
    "Mon, 06 Sep 2010",
    "Mon, 06 Sep 2010 16:45:00",
    "Tue, 06 Sep 2010 16:45:00 GMT",
    "31 Sep 2010 16:45:00 GMT",
    "06 Sep 2010 24:00:00 GMT",
    "06 Sep 2010 16:45:00 UTC",
    "06 Sep 2010 16:45:00 +0060",
    "06 Sep 2010 16:45:00 J",
    "06 Wrz 2010 16:45:00 GMT",
    "06 Sep 2010 16:45:00 GMT extra",
    "06 Sep 2010 16:45:00 GMT (a",
    strrep("(", 1e5)
  )
  expect_true(all(is.na(parse_rfc822(bad))))
  expect_length(parse_rfc822(bad), length(bad))
  expect_s3_class(parse_rfc822(character()), "POSIXct")
})

test_that("a correct RSS feed has no date finding under any ruleset", {
  path <- test_path("fixtures", "feed-rss2.xml")
  expect_identical(nrow(validate_sitemap(path, mode = "strict")), 0L)
  for (engine in sitemap_rulesets()) {
    out <- validate_sitemap_ruleset(path, engine)
    expect_false("PROTOCOL_LASTMOD_INVALID" %in% out$code)
  }
})

test_that("an invalid RSS date names its own tag and format", {
  path <- feed_file(rss_feed(c("2010-09-06", "Mon, 06 Sep 2010 16:45:00 GMT")))
  out <- validate_sitemap(path, mode = "strict")
  expect_identical(out$code, "PROTOCOL_LASTMOD_INVALID")
  expect_identical(out$subject_ref, paste0(path, "#entry:1"))
  expect_identical(
    out$message,
    "<pubDate> '2010-09-06' is not a valid RFC 822 Date-Time value."
  )
})

test_that("Atom dates stay W3C dates", {
  atom <- function(ns, tag, date) {
    sprintf(
      paste0(
        '<feed xmlns="%s"><entry><link href="https://example.com/a"/>',
        "<%s>%s</%s></entry></feed>"
      ),
      ns,
      tag,
      date,
      tag
    )
  }
  bad <- "Mon, 06 Sep 2010 16:45:00 GMT"
  new <- "http://www.w3.org/2005/Atom"
  old <- "http://purl.org/atom/ns#"
  expect_match(
    validate_sitemap(feed_file(atom(new, "updated", bad)))$message,
    "^<updated> '.*' is not a valid W3C Date-Time value"
  )
  expect_match(
    validate_sitemap(feed_file(atom(old, "modified", bad)))$message,
    "^<modified> '.*' is not a valid W3C Date-Time value"
  )
  good <- atom(new, "updated", "2010-09-06T16:45:00Z")
  expect_identical(nrow(validate_sitemap(feed_file(good))), 0L)
})

test_that("an RFC 822 date stays invalid in an XML sitemap", {
  xml <- urlset_xml("https://example.com/a")
  xml <- sub(
    "</loc>",
    "</loc><lastmod>Mon, 06 Sep 2010 16:45:00 GMT</lastmod>",
    xml,
    fixed = TRUE
  )
  out <- validate_sitemap(feed_file(xml))
  expect_true("PROTOCOL_LASTMOD_INVALID" %in% out$code)
})

test_that("identical RSS dates are reported, whatever zone they are in", {
  path <- feed_file(rss_feed(c(
    "Mon, 06 Sep 2010 16:45:00 GMT",
    "Mon, 06 Sep 2010 12:45:00 EDT"
  )))
  out <- validate_sitemap(path)
  expect_identical(out$code, "PROTOCOL_LASTMOD_ALL_IDENTICAL")
  expect_match(out$message, "share one <pubDate> value", fixed = TRUE)
})

test_that("a feed listed in an index is checked by its own format", {
  root <- "https://example.com/index.xml"
  good <- "https://example.com/good.xml"
  bad <- "https://example.com/bad.xml"
  page <- "https://example.com/page.xml"
  bodies <- list()
  bodies[[root]] <- index_xml(good, bad, page)
  bodies[[good]] <- rss_feed("Mon, 06 Sep 2010 16:45:00 GMT")
  bodies[[bad]] <- rss_feed("2010-09-06")
  bodies[[page]] <- urlset_xml("https://example.com/a")
  local_index_server(bodies)

  collected <- audit_findings(audit_sitemap(root))
  streamed <- audit_findings(audit_sitemap(root, collect = FALSE))
  for (out in list(validate_sitemap(root), collected, streamed)) {
    dates <- out[out$code == "PROTOCOL_LASTMOD_INVALID", ]
    expect_identical(dates$subject_ref, paste0(bad, "#entry:1"))
    expect_match(dates$message, "<pubDate>", fixed = TRUE)
  }
})

test_that("a report on a dated RSS feed does not ask for dates", {
  advice <- "Add &lt;lastmod&gt; to your URLs"
  dated <- render_string(test_path("fixtures", "feed-rss2.xml"))
  expect_no_match(dated, advice, fixed = TRUE)

  undated <- sub("<pubDate>.*</pubDate>", "", rss_feed("x"))
  expect_match(render_string(feed_file(undated)), advice, fixed = TRUE)
})
