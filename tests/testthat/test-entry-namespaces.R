# Entries that each declare a namespace, such as `<url xmlns="">` (#60). The
# lookups on the entries resolve no prefix. With the default `ns`, xml2
# registers every declaration in the document again for each entry.

en_ns <- "http://www.sitemaps.org/schemas/sitemap/0.9"
en_doc <- function(root, ...) {
  paste0("<", root, ' xmlns="', en_ns, '">', ..., "</", root, ">")
}
en_fields <- paste0(
  "<loc> https://e.com/a </loc><lastmod>2024-01-02</lastmod>",
  "<changefreq>daily</changefreq><priority>0.5</priority>"
)
en_index <- en_doc(
  "sitemapindex",
  "<sitemap><loc>https://e.com/a.xml</loc><lastmod/></sitemap>",
  '<sitemap xmlns=""><loc>https://e.com/no.xml</loc></sitemap>',
  '<sitemap><loc xmlns="">https://e.com/no.xml</loc></sitemap>',
  '<s:sitemap xmlns:s="',
  en_ns,
  '"><s:loc>https://e.com/b.xml</s:loc><s:lastmod>2024</s:lastmod></s:sitemap>'
)
en_rss <- paste0(
  '<rss version="2.0"><channel>',
  '<item xmlns=""><link>https://e.com/a</link><pubDate>x</pubDate></item>',
  '<item xmlns:q="urn:q"><q:link>no</q:link><pubDate/></item>',
  "</channel></rss>"
)

# The namespaces each lookup on a set of nodes passes to xml2.
en_lookups <- function(code) {
  log <- new.env()
  log$ns <- list()
  real <- xml2::xml_find_first
  local_mocked_bindings(
    xml_find_first = function(x, xpath, ns = xml2::xml_ns(x)) {
      if (inherits(x, "xml_nodeset")) {
        log$ns[[length(log$ns) + 1L]] <- unclass(ns)
      }
      real(x, xpath, ns = ns)
    },
    .package = "xml2"
  )
  force(code)
  log$ns
}

test_that("urlset entries with their own namespaces read by expanded name", {
  rows <- parse_sitemap_xml(en_doc(
    "urlset",
    "<url>",
    en_fields,
    "</url>",
    '<url xmlns="">',
    en_fields,
    "</url>",
    '<s:url xmlns:s="',
    en_ns,
    '"><s:loc>https://e.com/b</s:loc><priority>1</priority></s:url>',
    '<url><loc xmlns="">https://e.com/no</loc><changefreq> </changefreq></url>',
    '<url><loc>https://e.com/c</loc><i:image xmlns:i="',
    sitemap_xml_ns[["image"]],
    '"><i:loc>https://e.com/i.png</i:loc></i:image></url>'
  ))$rows
  expect_identical(
    rows$loc,
    c("https://e.com/a", "https://e.com/b", NA, "https://e.com/c")
  )
  expect_identical(rows$lastmod, c("2024-01-02", NA, NA, NA))
  expect_identical(rows$changefreq, c("daily", NA, NA, NA))
  expect_identical(rows$priority, c("0.5", "1", NA, NA))
  expect_identical(lengths(rows$images), c(0L, 0L, 0L, 1L))
})

test_that("index entries with their own namespaces read by expanded name", {
  children <- parse_sitemap_xml(en_index)$children
  expect_identical(
    children$loc,
    c("https://e.com/a.xml", NA, "https://e.com/b.xml")
  )
  expect_identical(children$lastmod, c(NA, NA, "2024"))
})

test_that("RSS items with their own namespaces read by expanded name", {
  rows <- parse_feed(en_rss)$rows
  expect_identical(rows$loc, c("https://e.com/a", NA))
  expect_identical(rows$lastmod, c("x", NA))
})

test_that("lookups on entries pass no namespaces to xml2", {
  urlset <- en_doc("urlset", "<url>", en_fields, '</url><url xmlns=""/>')
  item <- '<item xmlns:q="urn:q"><link>https://e.com/a</link></item>'
  index <- decode_document(charToRaw(en_index), NA)
  calls <- list(
    urlset = en_lookups(parse_sitemap_xml(urlset)),
    index = en_lookups(parse_sitemap_xml(en_index)),
    unread = en_lookups(index_missing_loc_docs(index)),
    probe = en_lookups(probe_xml_details(charToRaw(urlset), "xml-urlset")),
    rss = en_lookups(parse_feed(sub("<item.*</item>", item, en_rss)))
  )
  expect_identical(
    lengths(calls),
    c(urlset = 4L, index = 2L, unread = 1L, probe = 1L, rss = 2L)
  )
  for (path in names(calls)) {
    expect_identical(unique(calls[[path]]), list(character()), label = path)
  }
})
