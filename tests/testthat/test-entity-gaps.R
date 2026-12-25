# Whole elements inside an XML entity are not read, and every check that would
# have looked at them says so (#103).

eg_reason <- "Elements inside an XML entity are not read"

eg_doc <- function(root, entities, ..., ns = NULL) {
  if (is.null(ns)) {
    ns <- paste(
      'xmlns="http://www.sitemaps.org/schemas/sitemap/0.9"',
      'xmlns:i="http://www.google.com/schemas/sitemap-image/1.1"'
    )
  }
  sprintf(
    '<?xml version="1.0"?>\n<!DOCTYPE %s [%s]>\n<%s %s>%s</%s>',
    root,
    paste(entities, collapse = ""),
    root,
    ns,
    paste0(...),
    root
  )
}
eg_entity <- function(name, value) sprintf("<!ENTITY %s '%s'>", name, value)
eg_loc <- function(path) sprintf("<loc>%s%s</loc>", op_site, path)

# The rows, the problems and the checks that an entity kept from something. The
# parser warns about a prefix it does not know inside an entity.
eg_views <- function(x) {
  rows <- op_quiet(read_sitemap(x))
  findings <- op_quiet(validate_sitemap(x))
  for (collect in c(TRUE, FALSE)) {
    audit <- op_quiet(audit_sitemap(x, collect = collect))
    expect_identical(
      as.data.frame(audit_findings(audit)),
      as.data.frame(findings)
    )
    expect_identical(
      as.data.frame(audit_problems(audit)),
      as.data.frame(problems(rows))
    )
  }
  checks <- check_verdicts(findings)
  gaps <- vapply(checks$missed, function(x) eg_reason %in% x, NA)
  list(
    loc = rows$loc,
    problems = problems(rows)$message,
    refs = sub("^.*(/|[.]xml)", "", problems(rows)$subject_ref),
    codes = findings$code,
    gaps = checks$code[gaps],
    passed = checks$code[checks$verdict == "passed"]
  )
}

eg_missing <- "PROTOCOL_LOC_MISSING"

test_that("an entry whose loc is in an entity is not said to have none", {
  for (entities in list(
    eg_entity("e", eg_loc("1")),
    # One entity in another.
    c(eg_entity("f", eg_loc("1")), eg_entity("e", "&f;"))
  )) {
    doc <- eg_doc("urlset", entities, "<url>&e;</url><url/>")
    seen <- eg_views(op_file(doc))
    expect_identical(seen$loc, c(NA_character_, NA_character_))
    # The other entry has none.
    expect_identical(sum(seen$codes == eg_missing), 1L)
    expect_match(seen$problems[[1L]], "Entry 2 has an empty or missing <loc>")
    expect_identical(
      seen$problems[[2L]],
      "Entry 1 has the XML entity 'e'; elements inside it are not read."
    )
    expect_identical(seen$refs, c("#entry:2", "#entry:1"))
    expect_in(
      c("PROTOCOL_LOC_MULTIPLE", "PROTOCOL_URL_NOT_ABSOLUTE"),
      seen$gaps
    )
  }
  # Alone, no check of a <loc> fires or passes.
  doc <- eg_doc("urlset", eg_entity("e", eg_loc("1")), "<url>&e;</url>")
  seen <- eg_views(op_file(doc))
  expect_false(eg_missing %in% c(seen$codes, seen$passed))
  expect_in(eg_missing, seen$gaps)
})

test_that("a whole entry in an entity is a gap in every check of entries", {
  doc <- eg_doc(
    "urlset",
    eg_entity("e", sprintf("<url>%s</url>", eg_loc("1"))),
    "&e;<url>",
    eg_loc("2"),
    "</url>"
  )
  seen <- eg_views(op_file(doc))
  expect_identical(seen$loc, op_url("2"))
  expect_identical(
    seen$problems,
    "<url> elements inside the XML entity 'e' are not read."
  )
  expect_identical(seen$refs, "")
  expect_in(
    c(
      eg_missing,
      "PROTOCOL_URL_COUNT_EXCEEDED",
      "PROTOCOL_DUPLICATE_LOC",
      "PROTOCOL_IMAGE_FIELD_INVALID",
      "HREFLANG_FORMAT_INVALID",
      "PROTOCOL_LASTMOD_INVALID"
    ),
    seen$gaps
  )
})

test_that("an extension in an entity leaves the checks of the loc whole", {
  image <- sprintf("<i:image><i:loc>%s</i:loc></i:image>", op_url("1.png"))
  doc <- eg_doc(
    "urlset",
    eg_entity("e", paste0(image, image)),
    "<url>",
    eg_loc("1"),
    "&e;</url><url>&e;</url>"
  )
  seen <- eg_views(op_file(doc))
  expect_in("PROTOCOL_IMAGE_FIELD_INVALID", seen$gaps)
  expect_disjoint(
    c("PROTOCOL_LOC_MULTIPLE", "PROTOCOL_URL_NOT_ABSOLUTE"),
    seen$gaps
  )
  # The entity surely holds no loc, so the second entry has none.
  expect_identical(sum(seen$codes == eg_missing), 1L)
  expect_length(seen$problems, 3L)
})

test_that("an external entity may hold anything", {
  doc <- eg_doc(
    "urlset",
    "<!ENTITY e SYSTEM 'file:///etc/hosts'>",
    "&e;<url>&e;</url>"
  )
  seen <- eg_views(op_file(doc))
  expect_identical(seen$refs, c("", "#entry:1"))
  expect_false(eg_missing %in% seen$codes)
  expect_in(eg_missing, seen$gaps)
})

test_that("an entity without elements, or without a reference, is no gap", {
  doc <- eg_doc(
    "urlset",
    c(
      eg_entity("h", sub("/$", "", op_site)),
      eg_entity("c", "<!-- a comment -->"),
      eg_entity("s", " "),
      eg_entity("n", ""),
      eg_entity("u", "<url/>")
    ),
    "&c;&s;&n;<url>&c;&s;&n;<loc>&h;/1</loc></url>"
  )
  seen <- eg_views(op_file(doc))
  expect_identical(seen$loc, op_url("1"))
  expect_length(seen$problems, 0L)
  expect_length(seen$gaps, 0L)
})

test_that("a sitemap in an entity of an index is one nobody fetched", {
  hidden <- c(
    eg_entity("e", eg_loc("a.xml")),
    eg_entity("d", "<lastmod>2024-01-01</lastmod>")
  )
  entries <- paste0(
    "<sitemap>&e;</sitemap><sitemap>",
    eg_loc("b.xml"),
    "&d;</sitemap>"
  )
  index <- eg_doc("sitemapindex", hidden, entries)
  op_serve(list(
    "i.xml" = index,
    "top.xml" = op_index("i.xml"),
    "b.xml" = op_urlset("1")
  ))
  for (source in c("i.xml", "top.xml")) {
    seen <- eg_views(op_url(source))
    expect_identical(seen$loc, op_url("1"))
    expect_false(eg_missing %in% c(seen$codes, seen$passed))
    expect_identical(
      grep("entity", seen$problems, value = TRUE, fixed = TRUE),
      sprintf(
        paste(
          "Index entry %d has the XML entity '%s';",
          "elements inside it are not read."
        ),
        1:2,
        c("e", "d")
      )
    )
    expect_false(any(grepl("missing <loc>", seen$problems, fixed = TRUE)))
    # Of a sitemap that was not fetched, nothing passed.
    expect_in(c("FETCH_FAILED", "PROTOCOL_URL_NOT_ABSOLUTE"), seen$gaps)
  }
  # The tree has a row for what it does not name.
  tree <- op_quiet(sitemap_tree(op_url("i.xml"), from = "sitemap"))
  expect_identical(tree$sitemap_url, c(op_url("i.xml"), NA, op_url("b.xml")))
  expect_identical(tree$status, c("accepted", "rejected", "accepted"))
  expect_identical(tree$reason, c(NA, "unfetchable", NA))
  # So it has for entries that are in one as a whole.
  whole <- sprintf("<sitemap>%s</sitemap>", eg_loc("a.xml"))
  op_serve(list(
    "i.xml" = eg_doc("sitemapindex", eg_entity("e", whole), "&e;")
  ))
  tree <- op_quiet(sitemap_tree(op_url("i.xml"), from = "sitemap"))
  expect_identical(tree$status, c("accepted", "rejected"))
  expect_identical(
    audit_tree(op_quiet(audit_sitemap(op_url("i.xml"))))$reason,
    "unfetchable"
  )
})

test_that("hreflang links in an entity are a gap in the check of pages", {
  link <- '<x:link rel="alternate" hreflang="%s" href="%s"/>'
  links <- paste(
    sprintf(link, c("en", "de"), op_url(c("1", "2"))),
    collapse = ""
  )
  doc <- eg_doc(
    "urlset",
    eg_entity("s", links),
    "<url>",
    eg_loc("1"),
    "&s;</url>",
    ns = paste(op_ns, 'xmlns:x="http://www.w3.org/1999/xhtml"')
  )
  op_serve(list("1" = "<html><head></head><body>x</body></html>"))
  found <- op_quiet(validate_sitemap(op_file(doc), inspect_pages = TRUE))
  checks <- check_verdicts(found)
  page <- checks[checks$code == "PAGE_HREFLANG_MISMATCH", ]
  expect_identical(page$verdict, "not-run")
  expect_in(eg_reason, page$missed[[1L]])
})

test_that("an index entry with only its date in an entity is still followed", {
  op_serve(list(
    "i.xml" = eg_doc(
      "sitemapindex",
      eg_entity("d", "<lastmod>2024-01-01</lastmod>"),
      "<sitemap>",
      eg_loc("b.xml"),
      "&d;</sitemap>"
    ),
    "b.xml" = op_urlset("1")
  ))
  seen <- eg_views(op_url("i.xml"))
  expect_in("PROTOCOL_LASTMOD_INVALID", seen$gaps)
  expect_false("FETCH_FAILED" %in% seen$gaps)
})

test_that("an item of a feed in an entity is a gap", {
  item <- function(path) sprintf("<item><link>%s</link></item>", op_url(path))
  rss <- function(entities, ...) {
    eg_doc("rss", entities, ..., ns = 'version="2.0"')
  }
  seen <- eg_views(op_file(rss(
    c(eg_entity("e", item("1")), eg_entity("t", "<title>x</title>")),
    "<channel>&e;&t;",
    item("2"),
    "</channel>"
  )))
  expect_identical(seen$loc, op_url("2"))
  expect_identical(
    seen$problems,
    "<item> elements inside the XML entity 'e' are not read."
  )
  expect_in(
    c("PROTOCOL_URL_NOT_ABSOLUTE", "PROTOCOL_LASTMOD_INVALID"),
    seen$gaps
  )
  expect_false("PROTOCOL_IMAGE_FIELD_INVALID" %in% seen$gaps)

  whole <- sprintf("<channel>%s</channel>", item("1"))
  seen <- eg_views(op_file(rss(eg_entity("e", whole), "&e;")))
  expect_match(seen$problems, "<channel> elements inside")

  atom <- eg_doc(
    "feed",
    eg_entity("e", sprintf('<link href="%s"/>', op_url("1"))),
    "<entry>&e;</entry>",
    ns = 'xmlns="http://www.w3.org/2005/Atom"'
  )
  seen <- eg_views(op_file(atom))
  expect_match(seen$problems, "Entry 1 has the XML entity 'e'")
  op_serve(list("feed.xml" = atom, "old.xml" = "<feed>x</feed>"))
  probe <- op_quiet(probe_url(op_url("feed.xml")))
  expect_identical(probe$problems$message, seen$problems)
  # A dialect that is not read hides nothing that would be.
  expect_identical(nrow(probe_url(op_url("old.xml"))$problems), 0L)
})

test_that("an archive member and a probe report the same", {
  doc <- eg_doc("urlset", eg_entity("e", eg_loc("1")), "<url>&e;</url>")
  tar <- op_file(op_gzip(op_tar(list("a.xml" = doc))), ".tar.gz")
  seen <- eg_views(tar)
  expect_match(seen$problems, "Entry 1 has the XML entity 'e'")
  expect_false(eg_missing %in% c(seen$codes, seen$passed))
  expect_in(eg_missing, seen$gaps)

  op_serve(list("a.xml" = doc))
  probe <- op_quiet(probe_url(op_url("a.xml")))
  expect_match(probe$problems$message, "Entry 1 has the XML entity 'e'")
})

test_that("many entries with an entity give a bounded report", {
  withr::local_options(sitemapr.max_findings_per_code = 2L)
  doc <- eg_doc(
    "urlset",
    eg_entity("e", eg_loc("1")),
    strrep("<url>&e;</url>", 5L)
  )
  # libxml2 2.9 warns about each <url>.
  rows <- op_quiet(read_sitemap(op_file(doc)))
  expect_identical(nrow(rows), 5L)
  expect_match(
    problems(rows)$message[[3L]],
    "3 more <url> entries have elements inside an XML entity."
  )
})

test_that("the checks by source do not pass over an entity", {
  states <- function(x, ...) {
    checks <- attr(op_quiet(validate_sitemap(x, ...)), "source_checks")
    expect_identical(checks$complete, checks$state != "blocked")
    out <- checks$state
    names(out) <- sub("^PROTOCOL_(LASTMOD_|URL_)?", "", checks$code)
    expect_identical(
      unique(checks$reason[checks$state == "blocked"]),
      eg_reason
    )
    out
  }
  date <- function(x) sprintf("<lastmod>%s</lastmod>", x)
  url <- function(path, rest) {
    sprintf("<url><loc>%s</loc>%s</url>", op_url(path), rest)
  }
  doc <- eg_doc(
    "urlset",
    eg_entity("e", date("not-a-date")),
    url("1", date("2024-01-01")),
    url("2", "&e;")
  )
  blocked <- c(
    OUT_OF_SCOPE = "passed",
    INVALID = "blocked",
    DATE_ONLY = "fired",
    ALL_IDENTICAL = "blocked"
  )
  op_serve(list("a.xml" = doc, "index.xml" = op_index("a.xml")))
  expect_identical(states(op_url("a.xml")), blocked)
  child <- states(op_url("index.xml"))
  expect_identical(child[1:4], blocked)
  blocked[["DATE_ONLY"]] <- "not-applicable"
  expect_identical(states(op_url("a.xml"), mode = "non-strict"), blocked)
  # A whole entry may have an address out of scope too.
  whole <- eg_doc(
    "urlset",
    eg_entity("e", url("/3", date("2024-01-01"))),
    url("1", ""),
    "&e;"
  )
  op_serve(list("b.xml" = whole))
  expect_identical(unique(states(op_url("b.xml"))), "blocked")
})
