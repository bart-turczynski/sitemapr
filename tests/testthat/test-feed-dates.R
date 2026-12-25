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

test_that("RSS dates are read as RFC 822 dates and nothing else (#93)", {
  rss <- rss_feed(c("Mon, 06 Sep 2010 18:45:00 +0200", "2024", "2024-05-01"))
  want <- as.POSIXct(c("2010-09-06 16:45:00", NA, NA), tz = "UTC")
  path <- feed_file(rss)
  expect_identical(read_sitemap(path)$lastmod, want)
  expect_identical(audit_urls(audit_sitemap(path))$lastmod, want)

  # The same text is no date in a sitemap, and an Atom date is a W3C one.
  sitemap <- feed_file(paste0(
    '<urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">',
    "<url><loc>https://example.com/a</loc>",
    "<lastmod>Mon, 06 Sep 2010 18:45:00 +0200</lastmod></url>",
    "<url><loc>https://example.com/b</loc><lastmod>2024</lastmod></url>",
    "</urlset>"
  ))
  year <- as.POSIXct(c(NA, "2024-01-01"), tz = "UTC")
  expect_identical(read_sitemap(sitemap)$lastmod, year)
  atom <- test_path("fixtures", "feed-atom10.xml")
  dates <- read_sitemap(atom)$lastmod
  expect_identical(is.na(dates), c(FALSE, FALSE, TRUE))

  # Each source keeps its own format in a batch.
  files <- c(sitemap, path, atom)
  batch <- c(year, want, dates)
  expect_identical(read_sitemap(files)$lastmod, batch)
  expect_identical(audit_urls(audit_sitemap(files))$lastmod, batch)
})

test_that("an RSS feed listed by an index has its dates (#93)", {
  root <- "https://example.com/index.xml"
  children <- paste0("https://example.com/", c("page", "rss", "atom"), ".xml")
  page <- sprintf(
    '<urlset xmlns="%s"><url><loc>%s</loc><lastmod>%s</lastmod></url></urlset>',
    "http://www.sitemaps.org/schemas/sitemap/0.9",
    "https://example.com/a",
    "Mon, 06 Sep 2010 16:45:00 GMT"
  )
  bodies <- list()
  bodies[[root]] <- do.call(index_xml, as.list(children))
  bodies[[children[[1L]]]] <- page
  bodies[[children[[2L]]]] <- rss_feed(c(
    "Mon, 06 Sep 2010 16:45:00 GMT",
    "2024"
  ))
  atom <- readLines(test_path("fixtures", "feed-atom10.xml"))
  bodies[[children[[3L]]]] <- paste(atom, collapse = "\n")
  local_index_server(bodies)

  urls <- read_sitemap(root)
  expect_identical(
    format(urls$lastmod, "%Y-%m-%d"),
    c(NA, "2010-09-06", NA, "2026-01-02", "2026-01-03", NA)
  )
  expect_identical(audit_urls(audit_sitemap(root))$lastmod, urls$lastmod)
})

test_that("two visits to one URL each have their own dates (#93)", {
  # Two children redirect to one URL, which serves a feed and then a sitemap.
  date <- "Mon, 06 Sep 2010 16:45:00 GMT"
  moved <- list(status = 301L, headers = list(Location = op_url("x.xml")))
  visits <- new.env()
  visits$n <- 0L
  op_serve(list(
    "index.xml" = op_index("a.xml", "b.xml"),
    "a.xml" = moved,
    "b.xml" = moved,
    "x.xml" = function() {
      visits$n <- visits$n + 1L
      if (visits$n == 1L) rss_feed(date) else op_urlset("b", lastmod = date)
    }
  ))
  dates <- read_sitemap(op_url("index.xml"))$lastmod
  expect_identical(format(dates, "%Y-%m-%d"), c("2010-09-06", NA))
})

test_that("a streamed RSS feed leaves no row and no date (#93)", {
  path <- feed_file(rss_feed(rep("Mon, 06 Sep 2010 16:45:00 GMT", 2L)))
  urls <- audit_urls(audit_sitemap(path, collect = FALSE))
  expect_identical(nrow(urls), 0L)
  expect_identical(attr(urls, "streamed_row_count"), 2)
})

test_that("a wrong page date counts when its finding is not kept (#93)", {
  withr::local_options(sitemapr.max_findings_per_code = 1)
  dated <- "</loc><lastmod>bad</lastmod></sitemap>"
  index <- sub("</loc></sitemap>", dated, op_index("p.xml"), fixed = TRUE)
  op_serve(list(
    "index.xml" = index,
    "p.xml" = op_urlset("a", lastmod = "bad")
  ))
  findings <- validate_sitemap(op_url("index.xml"))
  wrong <- findings$code == "PROTOCOL_LASTMOD_INVALID"
  # The one that is kept is about the index.
  expect_match(findings$subject_ref[wrong], op_url("index.xml"), fixed = TRUE)
  expect_true(report_rec_pages_misdated(findings))
})

test_that("a report counts the dates of an RSS feed (#93)", {
  path <- feed_file(rss_feed(c("Mon, 06 Sep 2010 16:45:00 GMT", "2024")))
  html <- render_string(path)
  expect_match(html, "Most dated URLs have not been touched", fixed = TRUE)
  expect_match(html, "1 of 1 dated URLs", fixed = TRUE)
  # A wrong date is still a date: the advice is to correct it, not to add one.
  wrong <- render_string(feed_file(rss_feed("2024")))
  expect_no_match(wrong, "Add &lt;lastmod&gt; to your URLs", fixed = TRUE)
})
