# The four severity levels say what is lost (docs/findings-contract.md "Severity
# levels", #80).

sl_core <- 'xmlns="http://www.sitemaps.org/schemas/sitemap/0.9"'
sl_url <- "https://example.com/maps/sitemap.xml"

# Each entry has one problem, or one that two codes report.
sl_entries <- c(
  "<loc>https://example.com/maps/1</loc><lastmod>01/02/2024</lastmod>",
  "<loc>https://example.com/maps/2</loc><changefreq>Daily</changefreq>",
  "<loc>https://example.com/maps/3</loc><priority>2</priority>",
  # Wrong order, and a tag given twice: structure.
  paste0(
    "<loc>https://example.com/maps/4</loc><priority>0.5</priority>",
    "<changefreq>daily</changefreq>"
  ),
  paste0(
    "<loc>https://example.com/maps/5</loc><priority>0.5</priority>",
    "<priority>0.5</priority>"
  ),
  "<loc>https://example.com/maps/1</loc>",
  "<loc>https://EXAMPLE.com/maps/2</loc>",
  "<loc>https://example.com/other/8</loc>",
  "<loc>https://example.com/maps/%zz</loc>",
  "<loc></loc>",
  "<loc>https://example.com/maps/11</loc><image:image/>",
  paste0(
    "<loc>https://example.com/maps/12</loc><video:video>",
    "<video:thumbnail_loc>https://example.com/t.jpg</video:thumbnail_loc>",
    "<video:title>T</video:title><video:description>D</video:description>",
    "<video:content_loc>https://example.com/v.mp4</video:content_loc>",
    "<video:duration>x</video:duration></video:video>"
  ),
  paste0(
    "<loc>https://example.com/maps/13</loc><video:video>",
    "<video:thumbnail_loc>https://example.com/t.jpg</video:thumbnail_loc>",
    "<video:title>T</video:title><video:description>D</video:description>",
    "</video:video>"
  )
)

sl_broken <- paste0(
  "<urlset ",
  sl_core,
  ' xmlns:image="http://www.google.com/schemas/sitemap-image/1.1"',
  ' xmlns:video="http://www.google.com/schemas/sitemap-video/1.1">',
  paste0("<url>", sl_entries, "</url>", collapse = ""),
  "</urlset>"
)

# The whole result of one call, one line per finding.
sl_result <- function(xml, ruleset = "sitemaps.org", ...) {
  bodies <- list()
  bodies[[sl_url]] <- xml
  local_index_server(bodies)
  out <- validate_sitemap_ruleset(sl_url, ruleset, ...)
  sort(paste(
    out$severity,
    out$code,
    sub(sl_url, "", out$subject_ref, fixed = TRUE)
  ))
}

sl_expected <- sort(c(
  "warning PROTOCOL_LASTMOD_INVALID #entry:1",
  "warning SCHEMA_INVALID #field:lastmod",
  "info PROTOCOL_CHANGEFREQ_INVALID #entry:2",
  "info SCHEMA_INVALID #field:changefreq",
  "info PROTOCOL_PRIORITY_OUT_OF_RANGE #entry:3",
  "info SCHEMA_INVALID #field:priority",
  "warning SCHEMA_INVALID #field:changefreq",
  "warning SCHEMA_INVALID #field:priority",
  "info PROTOCOL_DUPLICATE_LOC #entry:6",
  "info PROTOCOL_URL_EQUIVALENT #entry:7",
  "warning PROTOCOL_URL_OUT_OF_SCOPE #entry:8",
  "error PROTOCOL_URL_INVALID_ESCAPE #entry:9",
  "error PROTOCOL_LOC_MISSING #entry:10",
  # An empty <loc>, and one with a bad escape.
  "warning SCHEMA_INVALID #field:loc",
  "warning SCHEMA_INVALID #field:loc",
  "error PROTOCOL_IMAGE_FIELD_INVALID #entry:11:image:1",
  "warning SCHEMA_INVALID #field:image",
  "warning PROTOCOL_VIDEO_FIELD_INVALID #entry:12:video:1",
  "warning SCHEMA_INVALID #field:duration",
  "error PROTOCOL_VIDEO_FIELD_INVALID #entry:13:video:1"
))

test_that("one broken sitemap has these levels under every ruleset", {
  for (ruleset in c("sitemaps.org", "google", "bing")) {
    expect_identical(
      sl_result(sl_broken, ruleset),
      sl_expected,
      info = ruleset
    )
  }
  # Yandex is the one engine that uses <priority>: the bad value has one level,
  # its own, in both codes that report it.
  yandex <- sub("^info (.*(PRIORITY|priority))", "warning \\1", sl_expected)
  # Counting the decoded length of the bad escape gives an R warning.
  expect_identical(
    suppressWarnings(sl_result(sl_broken, "yandex")),
    sort(yandex)
  )
})

test_that("the modes do not change a schema finding's level", {
  expect_identical(sl_result(sl_broken, mode = "non-strict"), sl_expected)
})

test_that("a schema finding says whether the value or the structure is wrong", {
  schema <- function(inner) {
    xml <- sprintf(
      "<urlset %s><url><loc>https://example.com/a</loc>%s</url></urlset>",
      sl_core,
      inner
    )
    out <- validate_schema(read_sitemap_xml(xml))
    expect_identical(out$code, "SCHEMA_INVALID")
    c(out$severity, sub(" <.*", "", out$message))
  }
  value <- "The value of element"
  # Text from the document cannot pass for the parser's own words.
  tricky <- "This element is not expected."
  for (text in c("Daily", "", tricky, paste0("': ", tricky), "a\nb")) {
    expect_identical(
      schema(sprintf("<changefreq>%s</changefreq>", text)),
      c("info", value)
    )
  }
  for (text in c("2", "-1", "high", "0,5", tricky)) {
    expect_identical(
      schema(sprintf("<priority>%s</priority>", text)),
      c("info", value)
    )
  }
  expect_identical(schema("<lastmod>x</lastmod>"), c("warning", value))
  structure <- c(
    "<priority>0.5</priority><changefreq>daily</changefreq>",
    "<changefreq>daily</changefreq><changefreq>daily</changefreq>",
    "<priority>0.5</priority><lastmod>2024-01-01</lastmod>",
    '<priority a="1">0.5</priority>',
    "<unknown/>"
  )
  for (inner in structure) {
    expect_identical(schema(inner), c("warning", "Element"))
  }
})

test_that("a document that is not UTF-8 is a warning, and is still read", {
  xml <- paste0('<?xml version="1.0" encoding="ISO-8859-1"?>', "<urlset ")
  xml <- paste0(
    xml,
    sl_core,
    "><url><loc>https://example.com/maps/a</loc></url></urlset>"
  )
  path <- withr::local_tempfile(fileext = ".xml")
  writeLines(xml, path)
  out <- validate_sitemap(path)
  expect_identical(out$code, "ENCODING_NOT_UTF8")
  expect_identical(out$severity, "warning")
  expect_identical(read_sitemap(path)$loc, "https://example.com/maps/a")
})

test_that("an index loop is a warning and a nested index an error", {
  nested <- "https://example.com/maps/nested.xml"
  leaf <- "https://example.com/maps/leaf.xml"
  bodies <- list()
  bodies[[sl_url]] <- index_xml(nested)
  bodies[[nested]] <- index_xml(sl_url, leaf)
  bodies[[leaf]] <- urlset_xml("https://example.com/maps/a")
  local_index_server(bodies)
  out <- validate_sitemap(sl_url)
  expect_setequal(
    paste(out$severity, out$code),
    c("error SITEMAP_INDEX_NESTED", "warning INDEX_CYCLE_DETECTED")
  )
  expect_identical(read_sitemap(sl_url)$loc, "https://example.com/maps/a")
})

test_that("only a missing return link is an error among hreflang groups", {
  link <- function(lang, href) {
    sprintf('<x:link rel="alternate" hreflang="%s" href="%s"/>', lang, href)
  }
  a <- "https://example.com/maps/a"
  b <- "https://example.com/maps/b"
  xml <- paste0(
    "<urlset ",
    sl_core,
    ' xmlns:x="http://www.w3.org/1999/xhtml">',
    "<url><loc>",
    a,
    "</loc>",
    link("en", a),
    link("de", b),
    link("x-default", "https://example.com/"),
    "</url><url><loc>",
    b,
    "</loc></url></urlset>"
  )
  for (ruleset in sitemap_rulesets()) {
    expect_identical(
      sl_result(xml, ruleset),
      "error HREFLANG_NON_RECIPROCAL ",
      info = ruleset
    )
  }
})

test_that("a URL out of scope says when it may be fine", {
  bodies <- list()
  bodies[[sl_url]] <- urlset_xml(
    "https://example.com/a#b",
    "https://example.com/maps/c"
  )
  local_index_server(bodies)
  out <- validate_sitemap(sl_url)
  expect_identical(
    out$code,
    c("PROTOCOL_URL_OUT_OF_SCOPE", "PROTOCOL_URL_FRAGMENT")
  )
  expect_match(out$remediation_hint[[1L]], "Search Console", fixed = TRUE)
  expect_match(out$remediation_hint[[1L]], "root folder", fixed = TRUE)
  expect_identical(out$remediation_hint[[2L]], NA_character_)
})

test_that("an explicit index keeps a noindex page a warning under Yandex", {
  page <- function(content) {
    paste0('<html><head><meta name="robots" content="', content, '"></head>')
  }
  loc <- "https://example.com/maps/a"
  levels <- function(content, ruleset) {
    bodies <- list()
    bodies[[sl_url]] <- urlset_xml(loc)
    bodies[[loc]] <- page(content)
    local_index_server(bodies)
    out <- validate_sitemap_ruleset(sl_url, ruleset, inspect_pages = TRUE)
    out$severity[out$code == "PAGE_META_ROBOTS_NOINDEX"]
  }
  for (ruleset in sitemap_rulesets()) {
    expect_identical(levels("noindex", ruleset), "error", info = ruleset)
  }
  for (ruleset in c("sitemaps.org", "google", "bing")) {
    expect_identical(levels("index, noindex", ruleset), "error", info = ruleset)
  }
  expect_identical(levels("index, noindex", "yandex"), "warning")
})

test_that("the report says how much is left when there are no errors", {
  # The run is of a clean sitemap, and the rows are as if it had found them.
  clean <- validate_sitemap(
    test_path("fixtures", "corpus", "xml", "valid-core.xml")
  )
  manifest <- findings_manifest(clean)
  label <- function(severity) {
    findings <- empty_findings_contract()[rep(NA_integer_, length(severity)), ]
    findings$severity <- severity
    report_status(run_manifest_stamp(findings, manifest))$label
  }
  expect_identical(label(character()), "No errors (0 warnings, 0 infos)")
  expect_identical(
    label(c("warning", "info", "info")),
    "No errors (1 warning, 2 infos)"
  )
  expect_identical(label(c("warning", "error")), "Issues found")
  expect_identical(label("fatal"), "Issues found")
})
