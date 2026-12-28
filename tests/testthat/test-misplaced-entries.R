# Elements that look like entries and are none, entries of a feed without an
# address, and addresses with a part that is not read (#152). Each was missing
# from the rows, or wrong in them, without a word.

skip_on_cran()

me_xml <- function(body, root = "urlset", ns = op_ns) {
  sprintf("<%1$s %2$s>%3$s</%1$s>", root, ns, body)
}

me_url <- function(n, tag = "url") {
  sprintf("<%1$s><loc>https://example.com/%2$s</loc></%1$s>", tag, n)
}

me_item <- function(n) {
  sprintf("<item><link>https://example.com/%s</link></item>", n)
}

me_rss <- function(..., attrs = "") {
  sprintf("<rss version='2.0'%s>%s</rss>", attrs, paste0(..., collapse = ""))
}

me_atom <- function(...) {
  body <- paste0(..., collapse = "")
  sprintf("<feed xmlns='http://www.w3.org/2005/Atom'>%s</feed>", body)
}

# What read_sitemap(), probe_url() and validate_sitemap() say of one document,
# the first two in one form: `rows`, `problems` and the `findings` with a code
# for a missing address.
me_said <- function(doc) {
  path <- op_file(doc)
  out <- op_quiet(read_sitemap(path, offline = TRUE))
  said <- sitemap_problems(out)
  probed <- op_quiet(probe_url(path))$problems
  own <- !grepl("is not read|not fetched|offline", said$message) |
    grepl("entity", said$message, fixed = TRUE)
  said <- said[own, ]
  expect_identical(probed$message, said$message)
  expect_true(all(said$severity == "warning"))
  found <- as.data.frame(op_quiet(validate_sitemap(path, offline = TRUE)))
  found <- found[startsWith(found$code, "PROTOCOL_LOC_"), ]
  expect_true(all(found$severity == "error"))
  list(
    rows = out$loc,
    problems = said$message,
    refs = sub(".*#", "#", said$subject_ref),
    findings = found$message,
    found_refs = sub(".*#", "#", found$subject_ref),
    types = found$subject_type
  )
}

test_that("a feed whose items are elsewhere is reported", {
  userland <- " xmlns='http://backend.userland.com/rss2'"
  channel <- function(...) paste0("<channel>", ..., "</channel>")
  cases <- list(
    "is in the namespace 'http://backend.userland.com/rss2'" = me_rss(
      channel(me_item(1)),
      attrs = userland
    ),
    "is not in the <channel> of the feed" = me_rss(channel(), me_item(1)),
    "must be <item>: XML names are case-sensitive" = me_rss(channel(
      gsub("item", "Item", me_item(1), fixed = TRUE)
    )),
    "is outside the feed's namespace" = me_atom(
      "<entry xmlns=''><link href='https://example.com/1'/></entry>"
    )
  )
  for (why in names(cases)) {
    said <- me_said(cases[[why]])
    expect_length(said$rows, 0L)
    expect_length(said$problems, 1L)
    expect_match(said$problems, "^The <(item|Item|entry)> in position 1 ")
    expect_match(said$problems, why, fixed = TRUE)
    expect_match(said$problems, "; skipped.", fixed = TRUE)
    expect_identical(said$findings, said$problems)
    expect_match(said$refs, "^#field:(item|Item|entry)$")
    expect_identical(said$found_refs, said$refs)
    expect_identical(said$types, "field")
  }
})

test_that("the items that are read keep their numbers beside others", {
  doc <- me_rss(
    "<channel>",
    me_item(1),
    sub(">", " xmlns='http://purl.org/rss/1.0/'>", me_item(2), fixed = TRUE),
    "<item><title>No link</title></item>",
    "</channel>",
    me_item(3)
  )
  said <- me_said(doc)
  expect_identical(said$rows, c("https://example.com/1", NA))
  expect_identical(
    said$problems,
    c(
      paste(
        "The <item> in position 2 is in the namespace",
        "'http://purl.org/rss/1.0/', and RSS elements have none; skipped."
      ),
      "Entry 2 has no <link> with an address; kept without a URL.",
      "The <item> in position 4 is not in the <channel> of the feed; skipped."
    )
  )
  expect_identical(said$refs, c("#field:item", "#entry:2", "#field:item"))
  expect_setequal(said$findings, said$problems)
})

test_that("an extension may have elements of these names in a feed", {
  media <- paste0(
    "<m:item xmlns:m='urn:m'/><m:entry xmlns:m='urn:m'/>",
    "<item xmlns='urn:m'/><entry xmlns='urn:m'/>"
  )
  rss <- me_rss("<channel>", me_item(1), media, "</channel>", media)
  atom <- me_atom(
    media,
    "<entry><link href='https://example.com/1'/></entry>"
  )
  for (doc in c(rss, atom)) {
    said <- me_said(doc)
    expect_identical(said$rows, "https://example.com/1")
    expect_length(c(said$problems, said$findings), 0L)
  }
})

test_that("feed entries without a usable link are reported", {
  said <- me_said(me_rss(
    "<channel>",
    me_item(1),
    "<item><link/></item><item><link> </link></item>",
    "<item><link href='https://example.com/2'/></item>",
    "</channel>"
  ))
  text <- "Entry %d has no <link> with an address; kept without a URL."
  expect_identical(said$problems, sprintf(text, 2:4))
  expect_identical(said$refs, paste0("#entry:", 2:4))
  expect_identical(said$findings, said$problems)
  expect_identical(said$types, rep("entry", 3L))

  said <- me_said(me_atom(
    "<entry><link rel='self' href='https://example.com/1'/></entry>",
    "<entry><link/></entry>",
    "<entry/>"
  ))
  expect_identical(said$problems, sprintf(text, 1:3))
  expect_identical(said$findings, said$problems)
})

test_that("a feed listed by an index has the same findings", {
  op_serve(list(
    "index.xml" = op_index("feed.xml"),
    "feed.xml" = me_rss(
      "<channel>",
      me_item(1),
      "<item/></channel>",
      me_item(2)
    )
  ))
  out <- op_quiet(read_sitemap(op_url("index.xml")))
  expect_identical(out$loc, c("https://example.com/1", NA))
  expect_setequal(
    sitemap_problems(out)$subject_ref,
    op_url("feed.xml", c("#entry:2", "#field:item"))
  )
  found <- op_quiet(validate_sitemap(op_url("index.xml")))
  found <- found[found$code == "PROTOCOL_LOC_MISSING", ]
  expect_setequal(found$subject_ref, sitemap_problems(out)$subject_ref)
})

test_that("an entry of the wrong kind or in capitals is reported", {
  said <- me_said(me_xml(paste0(
    me_url("a.xml", "sitemap"),
    me_url(1),
    me_url(2, "URL"),
    me_url(3, "Url"),
    me_url("b.xml", "SITEMAP")
  )))
  expect_identical(said$rows, "https://example.com/1")
  expect_identical(
    said$problems,
    c(
      "The <sitemap> in position 1 does not belong in a <urlset>; skipped.",
      paste(
        "The <URL> in position 1 must be <url>: XML names are",
        "case-sensitive; skipped."
      ),
      paste(
        "The <Url> in position 1 must be <url>: XML names are",
        "case-sensitive; skipped."
      ),
      "The <SITEMAP> in position 1 does not belong in a <urlset>; skipped."
    )
  )
  refs <- paste0("#field:", c("sitemap", "URL", "Url", "SITEMAP"))
  expect_identical(said$refs, refs)
  expect_setequal(said$findings, said$problems)
  expect_setequal(said$found_refs, refs)

  said <- me_said(me_xml(me_url(1), "sitemapindex"))
  text <- paste(
    "The <url> in position 1 does not belong in a <sitemapindex>;",
    "skipped."
  )
  expect_identical(said$problems, text)
  expect_identical(said$findings, text)
})

test_that("a foreign element of the other kind is an extension", {
  extra <- "<x:sitemap xmlns:x='urn:x'/><x:URL xmlns:x='urn:x'/>"
  said <- me_said(me_xml(paste0(me_url(1), extra)))
  expect_length(c(said$problems, said$findings), 0L)
})

test_that("an entry inside another one is reported", {
  # As after a lost end tag. The same holds under any other element.
  within <- paste0("<url><loc>https://example.com/1</loc>", me_url(2), "</url>")
  text <- paste(
    "The <%s> in position %d is inside another element, not directly under",
    "the root; skipped."
  )
  doc <- me_xml(paste0(within, me_url(3), "<x>", me_url(4), "</x>"))
  said <- me_said(doc)
  expect_identical(said$rows, paste0("https://example.com/", c(1, 3)))
  expect_identical(said$problems, sprintf(text, "url", c(2L, 4L)))
  expect_identical(said$findings, said$problems)
  expect_identical(said$refs, rep("#field:url", 2L))

  child <- paste0(
    "<sitemap><loc>https://example.com/a.xml</loc>",
    me_url("b.xml", "sitemap"),
    "</sitemap>"
  )
  path <- op_file(me_xml(child, "sitemapindex"))
  expect_identical(
    op_quiet(probe_url(path))$problems$message,
    sprintf(text, "sitemap", 2L)
  )

  # One of an extension is its own affair.
  extra <- "<x:a xmlns:x='urn:x'><x:url/></x:a>"
  said <- me_said(me_xml(sub(
    "<loc>",
    paste0(extra, "<loc>"),
    me_url(1),
    fixed = TRUE
  )))
  expect_length(c(said$problems, said$findings), 0L)
})

test_that("one line per kind and name counts what is not listed", {
  withr::local_options(sitemapr.max_findings_per_code = 2)
  doc <- me_xml(paste0(
    strrep(me_url(1, "sitemap"), 4L),
    strrep(me_url(1, "URL"), 3L)
  ))
  said <- me_said(doc)$problems
  expect_length(said, 6L)
  expect_identical(
    said[5:6],
    c(
      "2 more <sitemap> entries have no usable <loc>.",
      "1 more <url> entries have no usable <loc>."
    )
  )
})

# ---- entities in an address --------------------------------------------------

me_dtd <- paste0(
  "<!DOCTYPE a [<!ENTITY dir SYSTEM 'dir.txt'><!ENTITY own 'b/c'>",
  "<!ENTITY deep 'x&dir;'>]>"
)

test_that("an address with a part that is not read is no address", {
  loc <- function(x) sprintf("<url><loc>https://example.com/%s</loc></url>", x)
  said <- me_said(paste0(
    me_dtd,
    me_xml(paste0(loc("&dir;a"), loc("&own;"), loc("&deep;"), loc("d")))
  ))
  expect_identical(
    said$rows,
    c(NA, "https://example.com/b/c", NA, "https://example.com/d")
  )
  text <- paste(
    "Entry %d has the XML entity '%s' in its <loc>, which is not read;",
    "kept without a URL."
  )
  expect_identical(said$problems, sprintf(text, c(1L, 3L), c("dir", "deep")))
  # A gap in what was read, and no fault of the sitemap (#103).
  expect_length(said$findings, 0L)

  said <- me_said(paste0(
    me_dtd,
    me_rss(
      "<channel><item><link>https://example.com/&dir;a</link></item></channel>"
    )
  ))
  expect_identical(said$rows, NA_character_)
  expect_match(said$problems, "'dir' in its <link>, which is not read; kept")
  expect_length(said$findings, 0L)
})

test_that("an index entry with such an address is not fetched", {
  index <- op_index("&dir;a.xml", "b.xml")
  seen <- op_serve(list(
    "index.xml" = paste0(me_dtd, index),
    "a.xml" = op_urlset("1"),
    "b.xml" = op_urlset("2")
  ))
  out <- op_quiet(read_sitemap(op_url("index.xml")))
  expect_identical(out$loc, op_url("2"))
  expect_false(op_url("a.xml") %in% seen$urls)
  expect_identical(
    sitemap_problems(out)$message,
    paste(
      "Index entry 1 has the XML entity 'dir' in its <loc>, which is not read;",
      "skipped."
    )
  )
  found <- op_quiet(validate_sitemap(op_url("index.xml")))
  expect_false("PROTOCOL_LOC_MISSING" %in% found$code)
})

test_that("many misplaced entries take linear time", {
  make <- function(n) {
    many <- paste(me_url(seq_len(n / 2), "URL"), collapse = "")
    xml2::read_xml(charToRaw(me_xml(paste0(many, me_url(1)))))
  }
  look <- function(doc) nrow(sitemap_xml_content(doc, NA)$missing_locs)
  expect_gt(expect_linear_time(look, make, 2e4), 0L)
})
