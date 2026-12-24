# Unit tests for the XML sitemap parser (R/parse-xml.R). Pure/offline: every
# fixture is an inline string, no network and no temp files.

urlset_minimal <- paste0(
  '<urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">',
  "<url><loc>https://a/</loc></url>",
  "<url><loc>https://b/</loc></url>",
  "</urlset>"
)

test_that("a urlset parses to the contract row tibble", {
  res <- parse_sitemap_xml(urlset_minimal)
  expect_identical(res$kind, "urlset")
  expect_null(res$children)
  expect_s3_class(res$rows, "tbl_df")
  expect_named(
    res$rows,
    c(
      "loc",
      "lastmod",
      "changefreq",
      "priority",
      "images",
      "video",
      "news",
      "alternates",
      "source_sitemap"
    )
  )
  expect_identical(res$rows$loc, c("https://a/", "https://b/"))
})

test_that("absent core fields default to NA and absent extensions to NULL", {
  rows <- parse_sitemap_xml(urlset_minimal)$rows
  expect_true(all(is.na(rows$lastmod)))
  expect_true(all(is.na(rows$changefreq)))
  expect_true(all(is.na(rows$priority)))
  expect_null(rows$images[[1L]])
  expect_null(rows$video[[2L]])
})

test_that("source_sitemap provenance is written to every row", {
  rows <- parse_sitemap_xml(
    urlset_minimal,
    source_sitemap = "child-of-index"
  )$rows
  expect_identical(rows$source_sitemap, rep("child-of-index", 2L))
})

test_that("an empty urlset yields the zero-row schema", {
  empty <- paste0(
    '<urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9"></urlset>'
  )
  rows <- parse_sitemap_xml(empty)$rows
  expect_identical(nrow(rows), 0L)
  expect_type(rows$lastmod, "character")
})

test_that("collect_extension returns an empty list for zero url nodes", {
  root <- xml2::read_xml(paste0(
    '<urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9" ',
    'xmlns:image="http://www.google.com/schemas/sitemap-image/1.1"/>'
  ))
  out <- collect_extension(
    xml2::xml_root(root),
    xml2::xml_find_all(root, ".//*[local-name()='url']"),
    "http://www.google.com/schemas/sitemap-image/1.1",
    "image"
  )

  expect_identical(out, list())
})

test_that("core fields are parsed into the faithful (raw character) form", {
  xml <- paste0(
    '<urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9"><url>',
    "<loc>https://a/</loc><lastmod>2026-01-02T03:04:05Z</lastmod>",
    "<changefreq>daily</changefreq><priority>0.8</priority>",
    "</url></urlset>"
  )
  rows <- parse_sitemap_xml(xml)$rows
  expect_type(rows$lastmod, "character")
  expect_identical(rows$lastmod[[1L]], "2026-01-02T03:04:05Z")
  expect_identical(rows$changefreq, "daily")
  expect_type(rows$priority, "character")
  expect_identical(rows$priority, "0.8")
})

test_that("lastmod accepts date-only and timezone offsets, NA on garbage", {
  expect_identical(
    parse_lastmod("2026-06-01"),
    as.POSIXct("2026-06-01 00:00:00", tz = "UTC")
  )
  expect_identical(
    parse_lastmod("2026-01-02T03:04:05+02:00"),
    as.POSIXct("2026-01-02 01:04:05", tz = "UTC")
  )
  expect_true(is.na(parse_lastmod("not-a-date")))
  expect_true(is.na(parse_lastmod("")))
})

test_that("image extension data appears as a per-row list-column", {
  xml <- paste0(
    '<urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9" ',
    'xmlns:image="http://www.google.com/schemas/sitemap-image/1.1">',
    "<url><loc>https://a/</loc>",
    "<image:image><image:loc>https://a/1.jpg</image:loc>",
    "<image:title>One</image:title></image:image>",
    "<image:image><image:loc>https://a/2.jpg</image:loc></image:image>",
    "</url>",
    "<url><loc>https://b/</loc></url>",
    "</urlset>"
  )
  rows <- parse_sitemap_xml(xml)$rows
  expect_type(rows$images, "list")
  expect_length(rows$images[[1L]], 2L)
  expect_identical(rows$images[[1L]][[1L]]$loc[[1L]], "https://a/1.jpg")
  expect_identical(rows$images[[1L]][[1L]]$title[[1L]], "One")
  expect_null(rows$images[[2L]])
})

test_that("a non-image extension stays NULL when only images are present", {
  xml <- paste0(
    '<urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9" ',
    'xmlns:image="http://www.google.com/schemas/sitemap-image/1.1">',
    "<url><loc>https://a/</loc>",
    "<image:image><image:loc>https://a/1.jpg</image:loc></image:image>",
    "</url></urlset>"
  )
  rows <- parse_sitemap_xml(xml)$rows
  expect_null(rows$video[[1L]])
  expect_null(rows$news[[1L]])
  expect_null(rows$alternates[[1L]])
})

test_that("xhtml hreflang alternates preserve href/hreflang attributes", {
  xml <- paste0(
    '<urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9" ',
    'xmlns:xhtml="http://www.w3.org/1999/xhtml">',
    "<url><loc>https://a/</loc>",
    '<xhtml:link rel="alternate" hreflang="de" href="https://a/de"/>',
    '<xhtml:link rel="alternate" hreflang="fr" href="https://a/fr"/>',
    "</url></urlset>"
  )
  rows <- parse_sitemap_xml(xml)$rows
  alt <- rows$alternates[[1L]]
  expect_length(alt, 2L)
  expect_identical(attr(alt[[1L]], "hreflang"), "de")
  expect_identical(attr(alt[[1L]], "href"), "https://a/de")
  expect_identical(attr(alt[[2L]], "hreflang"), "fr")
})

test_that("extension matching is namespace-aware, not prefix-bound", {
  # The image namespace is bound to a non-conventional prefix.
  xml <- paste0(
    '<urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9" ',
    'xmlns:img="http://www.google.com/schemas/sitemap-image/1.1">',
    "<url><loc>https://a/</loc>",
    "<img:image><img:loc>https://a/1.jpg</img:loc></img:image>",
    "</url></urlset>"
  )
  rows <- parse_sitemap_xml(xml)$rows
  expect_length(rows$images[[1L]], 1L)
  expect_identical(rows$images[[1L]][[1L]]$loc[[1L]], "https://a/1.jpg")
})

test_that("a sitemapindex yields child loc/lastmod and empty rows", {
  xml <- paste0(
    '<sitemapindex xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">',
    "<sitemap><loc>https://a/s1.xml</loc>",
    "<lastmod>2026-01-01</lastmod></sitemap>",
    "<sitemap><loc>https://a/s2.xml</loc></sitemap>",
    "</sitemapindex>"
  )
  res <- parse_sitemap_xml(xml)
  expect_identical(res$kind, "sitemapindex")
  expect_identical(nrow(res$rows), 0L)
  expect_identical(res$children$loc, c("https://a/s1.xml", "https://a/s2.xml"))
  # ADR-004 faithful rows: the RAW string, matching parse_urlset(). Coercing
  # here would destroy the text the lastmod validators judge.
  expect_type(res$children$lastmod, "character")
  expect_identical(res$children$lastmod[[1L]], "2026-01-01")
  expect_true(is.na(res$children$lastmod[[2L]]))
})

test_that("an index carries an unparseable lastmod through verbatim", {
  xml <- paste0(
    '<sitemapindex xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">',
    "<sitemap><loc>https://a/s1.xml</loc>",
    "<lastmod> not-a-date </lastmod></sitemap>",
    "<sitemap><loc>https://a/s2.xml</loc><lastmod></lastmod></sitemap>",
    "</sitemapindex>"
  )
  children <- parse_sitemap_xml(xml)$children
  expect_identical(children$lastmod[[1L]], "not-a-date")
  expect_true(is.na(children$lastmod[[2L]]))
})

test_that("an unsupported root raises a classed condition", {
  expect_error(
    parse_sitemap_xml("<rss><channel/></rss>"),
    class = "sitemapr_unsupported_root"
  )
})

test_that("malformed XML raises a classed parse error", {
  expect_error(
    parse_sitemap_xml("<urlset><url><loc>x"),
    class = "sitemapr_xml_parse_error"
  )
})

test_that("external entities are not resolved (XXE-safe)", {
  # A SYSTEM entity must not load file contents; loc resolves to empty text.
  xxe <- paste0(
    '<?xml version="1.0"?>',
    '<!DOCTYPE urlset [ <!ENTITY xxe SYSTEM "file:///etc/hostname"> ]>',
    '<urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">',
    "<url><loc>&xxe;</loc></url></urlset>"
  )
  rows <- parse_sitemap_xml(xxe)$rows
  expect_identical(rows$loc, "")
})

test_that("extension list-columns align to owning url across gaps/repeats", {
  # collect_extension() groups document-level extension hits back to their
  # owning <url> by each url's count. Exercises the cases the ns-* fixtures
  # don't: a url with NO extension, a url with TWO, and a third with one.
  doc <- paste0(
    '<?xml version="1.0"?>',
    '<urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9" ',
    'xmlns:image="http://www.google.com/schemas/sitemap-image/1.1">',
    "<url><loc>https://e.com/a</loc></url>",
    "<url><loc>https://e.com/b</loc>",
    "<image:image><image:loc>https://e.com/i1.jpg</image:loc></image:image>",
    "<image:image><image:loc>https://e.com/i2.jpg</image:loc></image:image>",
    "</url>",
    "<url><loc>https://e.com/c</loc>",
    "<image:image><image:loc>https://e.com/i3.jpg</image:loc></image:image>",
    "</url></urlset>"
  )
  imgs <- parse_sitemap_xml(doc)$rows$images
  expect_null(imgs[[1L]])
  expect_length(imgs[[2L]], 2L)
  expect_length(imgs[[3L]], 1L)
  expect_identical(imgs[[2L]][[1L]]$loc[[1L]], "https://e.com/i1.jpg")
  expect_identical(imgs[[2L]][[2L]]$loc[[1L]], "https://e.com/i2.jpg")
  expect_identical(imgs[[3L]][[1L]]$loc[[1L]], "https://e.com/i3.jpg")
})

test_that("each url keeps its own extensions, in document order (#61)", {
  link <- function(id) {
    sprintf('<x:link rel="alternate" hreflang="%s" href="/%s"/>', id, id)
  }
  image <- function(id) {
    sprintf("<i:image><i:loc>%s</i:loc><i:image/></i:image>", id)
  }
  doc <- paste0(
    '<urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9" xmlns:i="',
    sitemap_xml_ns[["image"]],
    '" xmlns:x="',
    sitemap_xml_ns[["xhtml"]],
    '">',
    image("root"),
    "<url>",
    link("b"),
    image("1"),
    link("a"),
    "<loc>https://e.com/a</loc>",
    image("2"),
    link("c"),
    "</url>",
    '<o:url xmlns:o="urn:o">',
    image("foreign"),
    "</o:url>",
    "<url><loc>https://e.com/b</loc></url>",
    "<url>",
    link("d"),
    image("3"),
    "<wrap>",
    image("nested"),
    "</wrap></url>",
    "</urlset>"
  )
  rows <- parse_sitemap_xml(doc)$rows
  locs <- lapply(rows$images, function(x) {
    vapply(x, function(i) i$loc[[1L]], "")
  })
  langs <- lapply(rows$alternates, vapply, attr, "", "hreflang")
  expect_identical(lengths(rows$images), c(2L, 0L, 1L))
  expect_identical(locs[c(1L, 3L)], list(c("1", "2"), "3"))
  expect_identical(langs[c(1L, 3L)], list(c("b", "a", "c"), "d"))
  expect_null(rows$images[[2L]])
  expect_null(names(rows$images))
  expect_null(names(rows$images[[1L]]))
})

test_that("extensions are matched to their url without node paths (#61)", {
  # xml_path() counts the preceding siblings of every node: quadratic.
  local_mocked_bindings(
    xml_path = function(...) stop("xml_path() called"),
    .package = "xml2"
  )
  doc <- paste0(
    '<urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9" xmlns:i="',
    sitemap_xml_ns[["image"]],
    '"><url><loc>https://e.com/a</loc><i:image/></url></urlset>'
  )
  expect_identical(lengths(parse_sitemap_xml(doc)$rows$images), 1L)
})

# ---- core elements and foreign namespaces (SITE-mhpogeou) --------------------
#
# A core element (url, loc, lastmod, changefreq, priority, sitemap) is one in
# its parent's namespace, whatever URI that is, or none, or one in the 0.9
# namespace. Under a 0.9 root, an element in another namespace that shares a
# core local name is not core.

mh_ns <- "http://www.sitemaps.org/schemas/sitemap/0.9"
mh_f <- "https://e.com/f"
mh_r <- "https://e.com/r"
mh_urlset <- function(...) {
  paste0('<urlset xmlns="', mh_ns, '">', ..., "</urlset>")
}
mh_index <- function(...) {
  paste0('<sitemapindex xmlns="', mh_ns, '">', ..., "</sitemapindex>")
}
# `name` in the foreign namespace urn:other, holding `text`.
mh_foreign <- function(name, text) {
  sprintf('<x:%s xmlns:x="urn:other">%s</x:%s>', name, text, name)
}
mh_loc <- function(text) paste0("<loc>", text, "</loc>")
mh_locs <- function(xml) parse_sitemap_xml(xml)$rows$loc

test_that("a foreign loc placed first does not displace the core loc", {
  xml <- mh_urlset("<url>", mh_foreign("loc", mh_f), mh_loc(mh_r), "</url>")
  expect_identical(mh_locs(xml), mh_r)
})

test_that("a foreign loc is not core under a root with no namespace", {
  xml <- paste0(
    "<urlset><url>",
    mh_foreign("loc", mh_f),
    mh_loc(mh_r),
    "</url><url>",
    mh_foreign("loc", mh_f),
    "</url></urlset>"
  )
  expect_identical(mh_locs(xml), c(mh_r, NA))
})

test_that("a foreign loc placed after the core loc leaves it read", {
  xml <- mh_urlset("<url>", mh_loc(mh_r), mh_foreign("loc", mh_f), "</url>")
  expect_identical(mh_locs(xml), mh_r)
})

test_that("a foreign-only url entry reads as a missing loc", {
  xml <- mh_urlset("<url>", mh_foreign("loc", mh_f), "</url>")
  expect_identical(mh_locs(xml), NA_character_)
})

test_that("a foreign lastmod, changefreq and priority are not read", {
  xml <- mh_urlset(
    "<url>",
    mh_loc(mh_r),
    mh_foreign("lastmod", "2001-01-01"),
    mh_foreign("changefreq", "never"),
    mh_foreign("priority", "0.1"),
    "</url>"
  )
  rows <- parse_sitemap_xml(xml)$rows
  expect_identical(rows$loc, mh_r)
  expect_identical(rows$lastmod, NA_character_)
  expect_identical(rows$changefreq, NA_character_)
  expect_identical(rows$priority, NA_character_)
})

test_that("a url or loc that resets to no namespace is not core", {
  # Under a namespaced root, xmlns="" puts the element in no namespace, which
  # is not the root's: the url is no row, the loc no loc.
  expect_identical(
    mh_locs(mh_urlset('<url xmlns="">', mh_loc(mh_r), "</url>")),
    character(0)
  )
  expect_identical(
    mh_locs(mh_urlset('<url><loc xmlns="">', mh_r, "</loc></url>")),
    NA_character_
  )
})

test_that("a foreign url wrapper is no row and takes no image", {
  xml <- mh_urlset(
    '<x:url xmlns:x="urn:other">',
    mh_loc(mh_f),
    '<i:image xmlns:i="http://www.google.com/schemas/sitemap-image/1.1">',
    "<i:loc>https://e.com/i.jpg</i:loc></i:image></x:url>",
    "<url>",
    mh_loc(mh_r),
    "</url>"
  )
  rows <- parse_sitemap_xml(xml)$rows
  # The image under the foreign wrapper does not attach to the next row.
  expect_identical(rows$loc, mh_r)
  expect_null(rows$images[[1L]])
})

test_that("a core prefix rebound to a foreign namespace is not core", {
  xml <- paste0(
    '<sm:urlset xmlns:sm="',
    mh_ns,
    '"><sm:url><sm:loc xmlns:sm="urn:other">',
    mh_f,
    "</sm:loc><sm:loc>",
    mh_r,
    '</sm:loc></sm:url><sm:url xmlns:sm="urn:other"><sm:loc>',
    "https://e.com/g</sm:loc></sm:url></sm:urlset>"
  )
  expect_identical(mh_locs(xml), mh_r)
})

test_that("an index reads no foreign sitemap entry or loc", {
  xml <- mh_index(
    "<sitemap>",
    mh_foreign("loc", mh_f),
    "</sitemap>",
    '<x:sitemap xmlns:x="urn:other">',
    mh_loc("https://e.com/g"),
    "</x:sitemap>",
    "<sitemap>",
    mh_foreign("loc", mh_f),
    mh_loc(mh_r),
    mh_foreign("lastmod", "2001-01-01"),
    "</sitemap>"
  )
  children <- parse_sitemap_xml(xml)$children
  # The foreign-only entry is a missing loc; the foreign wrapper is no entry.
  expect_identical(children$loc, c(NA, mh_r))
  expect_identical(children$lastmod, c(NA_character_, NA_character_))
})

test_that("invalid UTF-8 in a foreign element chooses no loc at all", {
  xml <- strsplit(
    mh_urlset("<url>", mh_foreign("loc", mh_f), mh_loc(mh_r), "</url>"),
    mh_f,
    fixed = TRUE
  )[[1L]]
  xml <- c(charToRaw(xml[[1L]]), as.raw(0xff), charToRaw(xml[[2L]]))
  # Not well-formed: the document is refused whole, neither loc is read.
  expect_error(parse_sitemap_xml(xml), class = "sitemapr_xml_parse_error")
})

test_that("the first of two core locs in one url is read", {
  xml <- mh_urlset("<url>", mh_loc(mh_r), mh_loc(mh_f), "</url>")
  expect_identical(mh_locs(xml), mh_r)
})

test_that("a prefixed, default or absent core namespace reads every loc", {
  # The corpus fixtures whose core elements sit under an sm: prefix, in a
  # mistyped or wrong-version namespace, or in none: each reads every loc.
  files <- c(
    "namespace-prefix-variations.xml",
    "missing-namespace.xml",
    "namespace-uri-typo.xml",
    "namespace-version-wrong.xml",
    "bad-namespace.xml"
  )
  for (f in files) {
    bytes <- readBin(
      test_path("fixtures", "corpus", "xml", f),
      "raw",
      file.size(test_path("fixtures", "corpus", "xml", f))
    )
    doc <- xml2::read_xml(bytes)
    every_loc <- trimws(xml2::xml_text(xml2::xml_find_all(
      doc,
      "/*/*[local-name()='url']/*[local-name()='loc']"
    )))
    expect_gt(length(every_loc), 0L)
    expect_identical(mh_locs(bytes), every_loc, label = f)
  }
})

# A 0.9 element is core under any parent, so a root outside 0.9 still reads
# its 0.9 entries, alongside the entries in its own namespace.
mh_count <- function(xml, fmt = "xml-urlset") {
  probe_xml_details(charToRaw(xml), fmt)$count
}

test_that("a 0.9 entry is read under a root with no namespace", {
  for (xml in c(
    paste0(
      '<urlset><url xmlns="',
      mh_ns,
      '"><loc>',
      mh_r,
      "</loc></url></urlset>"
    ),
    paste0(
      '<urlset xmlns:sm="',
      mh_ns,
      '"><sm:url><sm:loc>',
      mh_r,
      "</sm:loc></sm:url></urlset>"
    )
  )) {
    expect_identical(mh_locs(xml), mh_r)
    expect_identical(mh_count(xml), 1L)
  }
})

test_that("a foreign root reads its own entries and its 0.9 entries", {
  xml <- paste0(
    '<x:urlset xmlns:x="urn:other" xmlns="',
    mh_ns,
    '"><url><loc>',
    mh_r,
    "</loc></url><x:url><x:loc>",
    mh_f,
    "</x:loc></x:url></x:urlset>"
  )
  expect_identical(mh_locs(xml), c(mh_r, mh_f))
  expect_identical(mh_count(xml), 2L)
  idx <- paste0(
    '<x:sitemapindex xmlns:x="urn:other"><x:sitemap><x:loc>',
    mh_f,
    '</x:loc></x:sitemap><sitemap xmlns="',
    mh_ns,
    '"><loc>',
    mh_r,
    "</loc></sitemap></x:sitemapindex>"
  )
  expect_identical(parse_sitemap_xml(idx)$children$loc, c(mh_f, mh_r))
  expect_identical(mh_count(idx, "xml-sitemapindex"), 2L)
})

test_that("the probe counts no foreign url or sitemap wrapper", {
  wrapper <- function(name) {
    sprintf('<x:%s xmlns:x="urn:other">%s</x:%s>', name, mh_loc(mh_f), name)
  }
  xml <- mh_urlset(wrapper("url"), "<url>", mh_loc(mh_r), "</url>")
  expect_identical(mh_count(xml), 1L)
  idx <- mh_index(wrapper("sitemap"), "<sitemap>", mh_loc(mh_r), "</sitemap>")
  expect_identical(mh_count(idx, "xml-sitemapindex"), 1L)
})
