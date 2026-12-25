# Direct unit tests for the Layer C finding-producer (R/schema-validate.R),
# driven by the S6.5 fixtures. These exercise validate_schema() in isolation;
# the cucumber feature (tests/testthat/features/schema_validation.feature) is
# deliberately NOT wired here — it activates in Layer F (SITE-ymzvnlpr) once
# validate_sitemap() exists (architecture.md §3; repo convention).

ref <- "https://example.com/sitemap.xml"

read_fixture_doc <- function(name) {
  path <- test_path("fixtures", name)
  read_sitemap_xml(readBin(path, "raw", n = file.info(path)$size))
}

validate_fixture <- function(name, subject_ref = ref) {
  validate_schema(read_fixture_doc(name), subject_ref = subject_ref)
}

# --- Valid documents produce no schema findings ----------------------------

valid_fixtures <- c(
  "valid-minimal.xml",
  "valid-index.xml",
  "ns-image.xml",
  "ns-news.xml",
  "ns-video.xml",
  "ns-hreflang.xml",
  "ns-all-four.xml"
)

for (fx in valid_fixtures) {
  local({
    file <- fx
    test_that(sprintf("%s validates clean (no findings)", file), {
      skip_if(identical(schema_dir(), ""), "package not installed")
      out <- validate_fixture(file)
      expect_s3_class(out, "tbl_df")
      expect_identical(nrow(out), 0L)
    })
  })
}

test_that("the all-four mixed doc validates via a runtime-generated profile", {
  skip_if(identical(schema_dir(), ""), "package not installed")
  doc <- read_fixture_doc("ns-all-four.xml")
  prof <- schema_profile(
    "urlset",
    schema_document_namespaces(doc),
    cache = new.env(parent = emptyenv()),
    dir = withr::local_tempdir()
  )
  expect_identical(prof$kind, "runtime")
  expect_identical(nrow(validate_fixture("ns-all-four.xml")), 0L)
})

# --- Invalid documents map to SCHEMA_INVALID, scoped to the element --------

test_that("a misplaced core element yields a scoped SCHEMA_INVALID", {
  skip_if(identical(schema_dir(), ""), "package not installed")
  out <- validate_fixture("schema-invalid-urlset.xml")
  expect_identical(nrow(out), 1L)
  expect_identical(out$code, "SCHEMA_INVALID")
  expect_identical(out$layer, "schema")
  expect_identical(out$subject_type, "field")
  expect_identical(out$subject_ref, paste0(ref, "#field:priority"))
  expect_match(out$message, "core namespace")
  expect_match(out$evidence[[1]]$excerpt, "priority", fixed = TRUE)
})

test_that("an invalid extension element is scoped to that extension", {
  skip_if(identical(schema_dir(), ""), "package not installed")
  out <- validate_fixture("ns-video-invalid-in-mixed.xml")
  # The image/news/hreflang siblings are valid: only the video element fires.
  expect_identical(nrow(out), 1L)
  expect_identical(out$code, "SCHEMA_INVALID")
  expect_identical(out$subject_ref, paste0(ref, "#field:not_a_field"))
  expect_match(out$message, "video namespace", fixed = TRUE)
  expect_match(
    out$evidence[[1]]$excerpt,
    "sitemap-video/1.1}not_a_field",
    fixed = TRUE
  )
})

# --- Unknown namespace -----------------------------------------------------

test_that("an unrecognized namespace yields SCHEMA_UNKNOWN_NAMESPACE", {
  skip_if(identical(schema_dir(), ""), "package not installed")
  out <- validate_fixture("ns-unknown.xml")
  expect_identical(nrow(out), 1L)
  expect_identical(out$code, "SCHEMA_UNKNOWN_NAMESPACE")
  expect_identical(out$subject_type, "document")
  expect_identical(out$subject_ref, ref)
  expect_match(out$message, "https://example.com/ns/custom", fixed = TRUE)
  expect_identical(out$evidence[[1]]$excerpt, "https://example.com/ns/custom")
})

test_that("apostrophes in namespace URIs preserve element-only findings", {
  doc <- read_sitemap_xml(charToRaw(
    r"(
    <urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9"
            xmlns:x="https://example.com/it's-used"
            xmlns:unused="https://example.com/it's-unused">
      <url><loc>https://example.com/</loc><x:first/><x:second/></url>
    </urlset>
  )"
  ))

  expect_no_warning(out <- validate_schema(doc, subject_ref = ref))
  expect_identical(out$code, "SCHEMA_UNKNOWN_NAMESPACE")
  expect_identical(out$severity, "warning")
  expect_identical(out$subject_ref, ref)
  expect_identical(out$evidence[[1]]$excerpt, "https://example.com/it's-used")
})

# --- XXE safety ------------------------------------------------------------

test_that("the XXE external entity is not expanded (no file contents leak)", {
  doc <- read_fixture_doc("xxe-attempt.xml")
  loc <- xml2::xml_text(xml2::xml_find_first(doc, "//*[local-name()='loc']"))
  # &xxe; expands to nothing, leaving the bare prefix — never host file bytes.
  expect_identical(loc, "https://example.com/")
})

test_that("an entity-bearing tree yields one clean SCHEMA_INVALID", {
  skip_if(identical(schema_dir(), ""), "package not installed")
  out <- validate_fixture("xxe-attempt.xml")
  expect_identical(nrow(out), 1L)
  expect_identical(out$code, "SCHEMA_INVALID")
  expect_match(out$message, "entity references", fixed = TRUE)
  # The raw libxml2 internal-error text must never leak into the finding.
  expect_no_match(out$message, "xmlSchemaVDocWalk", fixed = TRUE)
})

# --- Scattered / defensive branches ----------------------------------------

test_that("a document with no declared namespaces yields an empty set", {
  doc <- read_sitemap_xml(
    charToRaw("<urlset><url><loc>https://a/</loc></url></urlset>")
  )
  expect_identical(schema_document_namespaces(doc), character())
})

test_that("many declared namespaces give the used ones, in order (#61)", {
  # Both routes, on each side of schema_max_ns_searches.
  for (n in c(3L, schema_max_ns_searches + 1L)) {
    uri <- c("urn:o'x", "urn:\u00e9", sprintf("urn:%d", seq_len(n)))
    # libxml2 warns that a non-ASCII URI is not valid.
    doc <- suppressWarnings(read_sitemap_xml(paste0(
      '<urlset xmlns:unused="urn:unused" xmlns:late="urn:1">',
      paste(sprintf('<url xmlns="%s"><loc/></url>', uri), collapse = ""),
      '<url xmlns="urn:deep"><loc xmlns=""><x xmlns="urn:deepest"/></loc>',
      "</url></urlset>"
    )))
    used <- c(uri, "urn:deep", "urn:deepest")
    expect_identical(schema_document_namespaces(doc), used)
  }
  # Past the limit no search runs once per URI, which would be quadratic.
  local_mocked_bindings(
    xml_find_first = function(...) stop("one search per namespace"),
    .package = "xml2"
  )
  expect_identical(schema_document_namespaces(doc), used)
})

test_that("a non-element libxml2 error maps to a document-scoped finding", {
  out <- schema_error_findings(
    "A structural failure that names no element",
    subject_ref = ref
  )
  expect_identical(nrow(out), 1L)
  expect_identical(out$code, "SCHEMA_INVALID")
  expect_identical(out$subject_type, "document")
  expect_identical(out$subject_ref, ref)
})

test_that("an error that libxml2 cut in a character becomes a finding", {
  start <- sprintf("Element '{%s}lastmod': ", schema_core_namespace)
  cut <- paste0(start, "'\xc5\x82\xc5")
  Encoding(cut) <- "UTF-8"
  out <- schema_error_findings(cut, "document")
  expect_identical(out$severity, "warning")
  expect_identical(out$subject_ref, "document#field:lastmod")
})

test_that("an invalid result with no usable error message still emits a row", {
  # xml_validate reported invalid but surfaced no message: the failure must not
  # be silently dropped.
  out <- schema_invalid_findings(c(NA_character_, ""), subject_ref = ref)
  expect_identical(nrow(out), 1L)
  expect_identical(out$code, "SCHEMA_INVALID")
  expect_identical(out$subject_type, "document")
})

test_that("an unsupported root element yields no schema findings", {
  doc <- read_sitemap_xml(charToRaw('<rss version="2.0"><channel/></rss>'))
  out <- validate_schema(doc, subject_ref = ref)
  expect_s3_class(out, "tbl_df")
  expect_identical(nrow(out), 0L)
})

# --- Contract shape --------------------------------------------------------

test_that("findings carry the contract columns and types, minus Layer F bits", {
  skip_if(identical(schema_dir(), ""), "package not installed")
  out <- validate_fixture("schema-invalid-urlset.xml")
  expect_named(
    out,
    c(
      "code",
      "severity",
      "layer",
      "subject_type",
      "subject_ref",
      "message",
      "evidence",
      "is_strict_only"
    )
  )
  expect_type(out$code, "character")
  expect_type(out$severity, "character")
  expect_type(out$subject_ref, "character")
  expect_type(out$evidence, "list")
  expect_type(out$is_strict_only, "logical")
  # mode + filtering/dedup/sort are Layer F's; they are absent here.
  expect_false("mode" %in% names(out))
  # Evidence is the contract's named list.
  expect_named(
    out$evidence[[1]],
    c("excerpt", "line", "column")
  )
  # Schema findings fire in both modes (not strict-only) as a warning.
  expect_false(out$is_strict_only)
  expect_identical(out$severity, "warning")
})

test_that("empty_findings has the full schema, zero rows", {
  out <- empty_findings()
  expect_identical(nrow(out), 0L)
  expect_true(all(
    c(
      "code",
      "severity",
      "layer",
      "subject_type",
      "subject_ref",
      "message",
      "evidence",
      "is_strict_only"
    ) %in%
      names(out)
  ))
})

test_that("an NA subject_ref produces fragment-only refs", {
  skip_if(identical(schema_dir(), ""), "package not installed")
  out <- validate_fixture(
    "schema-invalid-urlset.xml",
    subject_ref = NA_character_
  )
  expect_identical(out$subject_ref, "#field:priority")
})

# --- No Java / subprocess --------------------------------------------------

test_that("schema validation spawns no subprocess (pure libxml2)", {
  skip_if(identical(schema_dir(), ""), "package not installed")
  state <- new.env(parent = emptyenv())
  state$spawned <- 0L
  traced <- character()
  for (fn in c("system", "system2")) {
    ok <- tryCatch(
      {
        suppressMessages(trace(
          fn,
          tracer = function() {
            state$spawned <- state$spawned + 1L
          },
          print = FALSE,
          where = baseenv()
        ))
        TRUE
      },
      error = function(e) FALSE
    )
    if (ok) traced <- c(traced, fn)
  }
  skip_if(length(traced) == 0L, "unable to trace base process functions")
  on.exit(
    for (fn in traced) {
      suppressMessages(untrace(fn, where = baseenv()))
    },
    add = TRUE
  )
  validate_fixture("ns-all-four.xml")
  validate_fixture("schema-invalid-urlset.xml")
  expect_identical(state$spawned, 0L)
})

test_that("the package declares no system requirement beyond xml2's", {
  # No Java, no JAVA_HOME, no SystemRequirements (architecture.md §8). Read the
  # installed package metadata rather than the source DESCRIPTION by relative
  # path: under `R CMD check` the tests run from the `.Rcheck` tree where
  # `../../DESCRIPTION` does not exist, so the relative read errored there.
  sysreq <- packageDescription("sitemapr", fields = "SystemRequirements")
  expect_true(is.na(sysreq))
})

# The message of each schema finding on a <urlset> with one <url> that holds
# `entry`, after its last colon.
schema_reasons <- function(entry) {
  doc <- read_sitemap_xml(charToRaw(paste0(
    '<urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9"',
    ' xmlns:video="http://www.google.com/schemas/sitemap-video/1.1"',
    ' xmlns:image="http://www.google.com/schemas/sitemap-image/1.1">',
    entry,
    "</urlset>"
  )))
  sub("^.* schema validation: ", "", validate_schema(doc, ref)$message)
}

test_that("a schema finding says what is wrong with the tag (#139)", {
  entry <- function(...) {
    paste0("<url><loc>https://news.test/a</loc>", ..., "</url>")
  }
  place <- "^it is not allowed at this place"
  expect_match(
    schema_reasons(entry(
      "<changefreq>daily</changefreq><lastmod>2026-12-25</lastmod>"
    )),
    place
  )
  expect_match(schema_reasons(entry("<foo/>")), place)
  expect_match(
    schema_reasons("<url><lastmod>2026-12-25</lastmod></url>"),
    place
  )
  expect_identical(schema_reasons(""), "it has no <url>.")
  expect_identical(schema_reasons("<url/>"), "a required tag is missing in it.")
  expect_match(schema_reasons(entry("stray")), "text outside its tags")
  expect_match(
    schema_reasons("<url><loc>https://a.test/<b/></loc></url>"),
    "only text"
  )
  expect_match(
    schema_reasons('<url a="1"><loc>https://a.test/</loc></url>'),
    "attribute"
  )
  expect_match(schema_reasons(entry("<image:foo/>")), "knows no such tag")
  expect_match(schema_reasons("<url><loc>abc</loc></url>"), "shorter")
  expect_match(schema_reasons(entry("<changefreq>x</changefreq>")), "lists")
  expect_match(schema_reasons(entry("<priority>2</priority>")), "higher")
  expect_match(schema_reasons(entry("<priority>-1</priority>")), "lower")
  expect_match(schema_reasons(entry("<priority>high</priority>")), "this value")
  long <- entry(
    "<video:video><video:thumbnail_loc>https://a.test/t</video:thumbnail_loc>",
    "<video:title>",
    strrep("a", 101L),
    "</video:title><video:description>d</video:description>",
    "<video:content_loc>https://a.test/v</video:content_loc></video:video>"
  )
  expect_match(schema_reasons(long), "longer")
})

test_that("a date the W3C note allows is not called a bad value (#139)", {
  date <- function(x) {
    schema_reasons(paste0(
      "<url><loc>https://news.test/a</loc><lastmod>",
      x,
      "</lastmod></url>"
    ))
  }
  for (x in c(
    "2026",
    "2026-12",
    "2026-12-25T10:20Z",
    " 2026-12-25T10:20+01:00\n"
  )) {
    expect_match(date(x), "^the date is valid in the W3C format", info = x)
  }
  for (x in c("yesterday", "2026-02-31", "2026-12-25T10:20")) {
    expect_identical(date(x), "the schema does not allow this value.", info = x)
  }
  expect_identical(date("2026-12-25T10:20:30Z"), character(0))
  # Not refused for its form, so the form is not the reason.
  expect_no_match(date("2026-12-25T10:20:30+15:00"), "W3C")
})

test_that("a root without the sitemap namespace is named as the reason", {
  for (root in c("<urlset>", '<urlset xmlns="http://www.w3.org/1999/xhtml">')) {
    doc <- read_sitemap_xml(charToRaw(paste0(root, "<url/></urlset>")))
    out <- validate_schema(doc, ref)
    expect_match(out$message, "root element is not in the sitemap namespace")
  }
})

test_that("a value can't choose the reason, and never shows in it (#139)", {
  trick <- "x': This element is not expected. Missing child element(s)"
  out <- schema_reasons(paste0(
    "<url><loc>https://news.test/a</loc><changefreq>",
    trick,
    "</changefreq></url>"
  ))
  expect_identical(out, "the value is not one of those the schema lists.")
  out <- schema_reasons(paste0(
    "<url><loc>https://news.test/a</loc>",
    "<changefreq>entity reference</changefreq></url>"
  ))
  expect_identical(out, "the value is not one of those the schema lists.")
  out <- schema_reasons(paste0(
    "<url><loc>https://news.test/a</loc>",
    "<changefreq>' daily'</changefreq></url>"
  ))
  expect_identical(out, "the value is not one of those the schema lists.")
  # A quote in a namespace ends no name.
  out <- suppressWarnings(schema_reasons(paste0(
    '<url xmlns:q="it\'s entity reference" q:x="1">',
    "<loc>https://news.test/a</loc></url>"
  )))
  expect_match(out, "attribute")
})

test_that("unknown wording gives a finding without a reason", {
  core <- "Element '{http://www.sitemaps.org/schemas/sitemap/0.9}%s': %s"
  known <- schema_error_findings(sprintf(core, "loc", "New words."), ref)
  expect_identical(
    known$message,
    "Element <loc> in the core namespace scope failed XSD schema validation."
  )
})

test_that("two faults of one tag stay two, in either order (#139)", {
  bad <- c("<priority>2</priority>", "<priority>high</priority>")
  reasons <- function(values) {
    schema_reasons(paste0(
      "<url><loc>https://news.test/a</loc>",
      values,
      "</url>",
      collapse = ""
    ))
  }
  expect_length(unique(reasons(bad)), 2L)
  expect_setequal(reasons(bad), reasons(rev(bad)))
})

test_that("an empty value is called empty (#139)", {
  empty <- "the value is empty."
  expect_identical(schema_reasons("<url><loc> </loc></url>"), empty)
  for (tag in c("lastmod", "changefreq", "priority")) {
    out <- schema_reasons(sprintf(
      "<url><loc>https://news.test/a</loc><%s></%s></url>",
      tag,
      tag
    ))
    expect_identical(unique(out), empty, info = tag)
  }
  # libxml2 reports both, and both are true.
  out <- schema_reasons("<url><loc><b>https://a.test/x</b></loc></url>")
  expect_setequal(out, c("it holds tags where only text may be.", empty))
})

test_that("a tag that must be empty is called that (#139)", {
  link <- function(content) {
    doc <- read_sitemap_xml(charToRaw(paste0(
      '<urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9"',
      ' xmlns:xhtml="http://www.w3.org/1999/xhtml"><url>',
      '<loc>https://news.test/a</loc><xhtml:link rel="alternate"',
      ' hreflang="de" href="https://news.test/de">',
      content,
      "</xhtml:link></url></urlset>"
    )))
    validate_schema(doc, ref)$message
  }
  expect_match(link("\n"), "text or a line break, but must be empty")
  expect_match(link("<loc>a</loc>"), "holds tags, but must be empty")
})

test_that("a very long value that is not ASCII gives its finding (#144)", {
  # libxml2 cuts its message, for one of these inside a character.
  for (pad in c("", "a", "aa")) {
    out <- schema_reasons(paste0(
      "<url><loc>https://news.test/a</loc><changefreq>",
      pad,
      strrep("\u4e2d", 30000L),
      "</changefreq></url>"
    ))
    expect_identical(out, "the value is not one of those the schema lists.")
  }
})
