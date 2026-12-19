# Offline XML replay (SITE-qjjrtwbx).
#
# read_sitemap(), validate_sitemap() and audit_sitemap() each parse the XML on
# their own path, so a consolidation can move one path and leave the others,
# or move two of them onto the same wrong URL. This file replays fixed inputs
# through every public path and compares each path with its own recorded
# observation: the ordered occurrences, every field, the namespace-bearing
# extension columns, duplicate rows, and the findings with their subjects,
# evidence and run attributes. Validation returns findings, never rows.
#
# Replay command (offline; the epic's verification, mutation checks included):
#   Rscript -e 'devtools::test(filter = "xml-replay")'
# The large-urlset read-count, time and peak-memory run is a by-hand script,
# outside routine tests: Rscript tools/xml-replay-bench.R
#
# Fixed environment. Origin: inputs are fixtures or generated temp files, and
# the remote index answers from an httr2 mock, so nothing leaves the process.
# Clock: no public path reads it today (fetched_at is NA on every path), so a
# lastmod in 2999 draws no finding; the mock sends a fixed Date header. Parser:
# an UNSUPPORTED_FORMAT excerpt is libxml2's own message, which differs between
# libxml2 versions, so the replay records that one is there, not its wording.
#
# Sections:
#   - required behavior: must keep passing through any consolidation;
#   - mutation checks: the comparator catches a dropped repeat, a foreign loc
#     at the same count and a removed finding;
#   - known defect SITE-mhpogeou and known defect SITE-cdtaemxi: today's wrong
#     answer, asserted as observed, with the intended answer kept beside it as
#     a constant. Each owning fix flips its own section, and only that one.

# ---- helpers -----------------------------------------------------------------

rp_ns <- "http://www.sitemaps.org/schemas/sitemap/0.9"
rp_ext_ns <- paste0(
  " xmlns:image=\"http://www.google.com/schemas/sitemap-image/1.1\"",
  " xmlns:xhtml=\"http://www.w3.org/1999/xhtml\""
)

rp_urlset <- function(body, xmlns_extra = "") {
  paste0(
    "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n",
    "<urlset xmlns=\"",
    rp_ns,
    "\"",
    xmlns_extra,
    ">",
    body,
    "</urlset>\n"
  )
}

rp_index <- function(body) {
  paste0(
    "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n",
    "<sitemapindex xmlns=\"",
    rp_ns,
    "\">",
    body,
    "</sitemapindex>\n"
  )
}

rp_fixture <- function(...) test_path("fixtures", ...)

# Write a generated input to a fresh temp file; no replay input is committed.
rp_file <- function(content, ext = ".xml") {
  path <- tempfile("replay-", fileext = ext)
  if (!is.raw(content)) {
    content <- charToRaw(content)
  }
  writeBin(content, path)
  path
}

# Serve `map` (URL -> body) and record every requested URL, in order. Copied
# from local_index_server() in test-index-expansion.R, plus a fixed Date.
rp_local_server <- function(map, env = parent.frame()) {
  tracker <- new.env(parent = emptyenv())
  tracker$urls <- character(0)
  httr2::local_mocked_responses(
    function(req) {
      u <- req$url
      tracker$urls <- c(tracker$urls, u)
      body <- map[[u]]
      if (is.null(body)) {
        return(httr2::response(status_code = 404, url = u))
      }
      httr2::response(
        status_code = 200,
        url = u,
        headers = list(
          "Content-Type" = "application/xml; charset=UTF-8",
          "Date" = "Mon, 01 Jan 2024 00:00:00 GMT"
        ),
        body = charToRaw(body)
      )
    },
    env = env
  )
  tracker
}

# The source path differs by machine and run; the replay compares "<src>".
rp_token <- function(x, src) {
  if (is.null(src) || !length(x)) {
    return(x)
  }
  forms <- unique(c(normalizePath(src, mustWork = FALSE), src))
  forms <- forms[order(-nchar(forms))]
  for (f in forms) {
    x <- gsub(f, "<src>", x, fixed = TRUE)
  }
  x
}

# One string per row for a namespace-bearing extension column.
rp_flat <- function(col) {
  vapply(
    col,
    function(v) {
      u <- unlist(v)
      if (!length(u)) {
        return("")
      }
      paste(paste0(names(u), "=", u), collapse = " ")
    },
    character(1)
  )
}

rp_alternates <- function(col) {
  vapply(
    col,
    function(v) {
      if (!length(v)) {
        return("")
      }
      links <- vapply(
        v,
        function(l) paste0(attr(l, "hreflang"), "=", attr(l, "href")),
        character(1)
      )
      paste(links, collapse = " ")
    },
    character(1)
  )
}

# The ordered row observation: every occurrence, every field.
rp_rows <- function(rows, src) {
  list(
    loc = rows$loc,
    lastmod = format(rows$lastmod, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
    changefreq = rows$changefreq,
    priority = rows$priority,
    images = rp_flat(rows$images),
    video = rp_flat(rows$video),
    news = rp_flat(rows$news),
    alternates = rp_alternates(rows$alternates),
    source = rp_token(rows$source_sitemap, src)
  )
}

rp_problems <- function(p, src) {
  list(category = p$category, subject_ref = rp_token(p$subject_ref, src))
}

# The findings observation, with the run attributes that `[` would drop.
rp_findings <- function(f, src) {
  excerpt <- vapply(f$evidence, function(e) e$excerpt, character(1))
  line <- vapply(f$evidence, function(e) e$line, integer(1))
  parser <- f$code == "UNSUPPORTED_FORMAT" & !is.na(excerpt)
  excerpt[parser] <- "<parser message>"
  list(
    code = f$code,
    subject_ref = rp_token(f$subject_ref, src),
    excerpt = rp_token(excerpt, src),
    line = line,
    run = list(
      layers_run = attr(f, "layers_run"),
      page_coverage = attr(f, "page_coverage"),
      ruleset_run = attr(f, "ruleset_run")
    )
  )
}

# An error is an observation too: its class and its message's first line.
rp_try <- function(expr) {
  tryCatch(
    suppressWarnings(expr),
    error = function(e) {
      msg <- strsplit(conditionMessage(e), "\n", fixed = TRUE)[[1L]]
      structure(
        list(error_class = class(e)[[1L]], error = msg[[1L]]),
        class = "rp_error"
      )
    }
  )
}

rp_or_error <- function(x, observe) {
  if (inherits(x, "rp_error")) unclass(x) else observe(x)
}

# Replay one input through every public path. `src` is the string the source
# path is replaced by "<src>" for; NULL keeps URLs as they are.
rp_observe <- function(x, src = x) {
  rows <- rp_try(read_sitemap(x))
  found <- rp_try(validate_sitemap(x))
  audit <- rp_try(audit_sitemap(x))
  list(
    read = rp_or_error(rows, function(r) {
      c(rp_rows(r, src), list(problems = rp_problems(attr(r, "problems"), src)))
    }),
    validate = rp_or_error(found, function(f) rp_findings(f, src)),
    audit_urls = rp_or_error(audit, function(a) rp_rows(audit_urls(a), src)),
    audit_findings = rp_or_error(
      audit,
      function(a) rp_findings(audit_findings(a), src)
    )
  )
}

# The comparator. Every vector is compared in order and in full, so a dropped
# repeat, a substituted value and a missing finding each name their path.
rp_diff <- function(observed, expected, path = "") {
  if (is.list(expected)) {
    if (!is.list(observed)) {
      return(sprintf("%s: not a list", path))
    }
    out <- character(0)
    for (key in union(names(expected), names(observed))) {
      out <- c(
        out,
        rp_diff(observed[[key]], expected[[key]], paste0(path, "$", key))
      )
    }
    return(out)
  }
  if (identical(observed, expected)) {
    return(character(0))
  }
  if (length(observed) != length(expected)) {
    return(sprintf(
      "%s: %d values, expected %d",
      path,
      length(observed),
      length(expected)
    ))
  }
  same <- mapply(identical, as.list(observed), as.list(expected))
  if (all(same)) {
    return(sprintf("%s: type differs", path))
  }
  sprintf("%s[%s]: differs", path, toString(which(!same)))
}

rp_expect_replay <- function(observed, expected) {
  expect_identical(rp_diff(observed, expected), character(0))
}

# Expected-value builders: a scalar default is recycled over the rows.
rp_rows_of <- function(
  loc = character(0),
  lastmod = NA,
  changefreq = NA,
  priority = NA,
  images = "",
  alternates = "",
  source = "<src>"
) {
  n <- length(loc)
  list(
    loc = loc,
    lastmod = rep_len(as.character(lastmod), n),
    changefreq = rep_len(as.character(changefreq), n),
    priority = rep_len(as.numeric(priority), n),
    images = rep_len(images, n),
    video = rep_len("", n),
    news = rep_len("", n),
    alternates = rep_len(alternates, n),
    source = rep_len(source, n)
  )
}

rp_found <- function(
  code = character(0),
  subject_ref = "<src>",
  excerpt = NA,
  line = NA,
  layers_run = "schema"
) {
  n <- length(code)
  list(
    code = code,
    subject_ref = rep_len(subject_ref, n),
    excerpt = rep_len(as.character(excerpt), n),
    line = rep_len(as.integer(line), n),
    run = list(
      layers_run = layers_run,
      page_coverage = NULL,
      ruleset_run = NULL
    )
  )
}

rp_no_problems <- list(category = character(0), subject_ref = character(0))

rp_error_of <- function(error_class, error) {
  list(error_class = error_class, error = error)
}

# The four observations of one input whose read and audit agree on the rows.
rp_expected <- function(rows, found, read_error = NULL) {
  read <- read_error
  if (is.null(read)) {
    read <- c(rows, list(problems = rp_no_problems))
  }
  list(read = read, validate = found, audit_urls = rows, audit_findings = found)
}

rp_parse_error <- rp_error_of(
  "sitemapr_xml_parse_error",
  "The XML sitemap is not well-formed and could not be parsed."
)

rp_core_rows <- rp_rows_of(
  loc = c(
    "https://example.com/",
    "https://example.com/about",
    "https://example.com/blog",
    "https://example.com/contact"
  ),
  lastmod = c(
    "2024-01-15T10:00:00Z",
    "2024-01-10T08:30:00Z",
    "2024-01-14T15:45:00Z",
    "2024-01-05T12:00:00Z"
  ),
  changefreq = c("daily", "monthly", "weekly", "yearly"),
  priority = c(1, 0.8, 0.9, 0.5)
)

# A urlset with an image and an hreflang extension, a repeated loc, an
# out-of-range priority, an invalid changefreq and a lastmod in 2999.
rp_extensions_xml <- rp_urlset(
  paste0(
    "<url><loc>https://example.org/a</loc><lastmod>2024-01-02</lastmod>",
    "<image:image><image:loc>https://example.org/a.png</image:loc>",
    "</image:image>",
    "<xhtml:link rel=\"alternate\" hreflang=\"de\"",
    " href=\"https://example.org/de/a\"/></url>",
    "<url><loc>https://example.org/a</loc><priority>2.0</priority></url>",
    "<url><loc>https://example.org/b</loc>",
    "<lastmod>2999-12-31T23:59:59Z</lastmod>",
    "<changefreq>sometimes</changefreq></url>"
  ),
  rp_ext_ns
)

rp_extensions_expected <- rp_expected(
  rp_rows_of(
    loc = c(
      "https://example.org/a",
      "https://example.org/a",
      "https://example.org/b"
    ),
    lastmod = c("2024-01-02T00:00:00Z", NA, "2999-12-31T23:59:59Z"),
    changefreq = c(NA, NA, "sometimes"),
    priority = c(NA, 2, NA),
    images = c("loc=https://example.org/a.png", "", ""),
    alternates = c("de=https://example.org/de/a", "", "")
  ),
  rp_found(
    code = c(
      "SCHEMA_INVALID",
      "SCHEMA_INVALID",
      "PROTOCOL_PRIORITY_OUT_OF_RANGE",
      "PROTOCOL_CHANGEFREQ_INVALID",
      "HREFLANG_MISSING_SELF_REFERENCE",
      "PROTOCOL_DUPLICATE_LOC",
      "HREFLANG_XDEFAULT_MISSING",
      "PROTOCOL_LASTMOD_DATE_ONLY"
    ),
    subject_ref = c(
      "<src>#field:changefreq",
      "<src>#field:priority",
      "<src>#entry:2",
      "<src>#entry:3",
      "<src>",
      "<src>#entry:2",
      "<src>#entry:1",
      "<src>#entry:1"
    ),
    excerpt = c(
      paste0("{", rp_ns, "}changefreq"),
      paste0("{", rp_ns, "}priority"),
      "2.0",
      "sometimes",
      "https://example.org/a",
      "https://example.org/a",
      NA,
      "2024-01-02"
    )
  )
)

# A two-child index served by the mock: child 1 repeats a loc, child 2 has an
# out-of-range priority.
rp_index_root <- "https://example.org/sitemap_index.xml"
rp_index_map <- list(
  "https://example.org/sitemap_index.xml" = rp_index(paste0(
    "<sitemap><loc>https://example.org/c1.xml</loc></sitemap>",
    "<sitemap><loc>https://example.org/c2.xml</loc></sitemap>"
  )),
  "https://example.org/c1.xml" = rp_urlset(paste0(
    "<url><loc>https://example.org/a</loc></url>",
    "<url><loc>https://example.org/a</loc></url>"
  )),
  "https://example.org/c2.xml" = rp_urlset(
    "<url><loc>https://example.org/b</loc><priority>9</priority></url>"
  )
)

# Every input of the required-behavior section, built afresh per call.
rp_inputs <- function() {
  list(
    core = rp_fixture("corpus", "xml", "valid-core.xml"),
    duplicates = rp_fixture("corpus", "xml", "duplicate-locs.xml"),
    extensions = rp_file(rp_extensions_xml),
    gzip = rp_fixture("corpus", "compressed", "valid.xml.gz"),
    bom = rp_fixture("corpus", "encoding", "utf8-bom.xml"),
    utf16 = rp_fixture("corpus", "encoding", "utf16-le-bom.xml"),
    malformed = rp_fixture("corpus", "xml", "malformed.xml"),
    html = rp_fixture("corpus", "xml", "html-as-sitemap.html"),
    masquerade = rp_fixture("html-masquerade.html"),
    partial = rp_file(substr(rp_extensions_xml, 1L, 330L)),
    prefixes = rp_fixture("corpus", "xml", "namespace-prefix-variations.xml"),
    no_namespace = rp_fixture("corpus", "xml", "missing-namespace.xml"),
    empty = rp_fixture("corpus", "xml", "empty-urlset.xml"),
    local_index = rp_fixture("corpus", "xml", "valid-index.xml"),
    bad_utf8 = rp_file(
      c(
        charToRaw("https://example.org/a\nhttps://example.org/"),
        as.raw(0xffL),
        charToRaw("\nhttps://example.org/c\n")
      ),
      ".txt"
    ),
    nul = rp_file(
      c(
        charToRaw("https://example.org/a\n"),
        as.raw(0L),
        charToRaw("\nhttps://example.org/c\n")
      ),
      ".txt"
    )
  )
}

# ---- required behavior: urlset, compressed, encodings ------------------------

test_that("a core urlset replays every field in order on every path", {
  inputs <- rp_inputs()
  rp_expect_replay(
    rp_observe(inputs$core),
    rp_expected(rp_core_rows, rp_found())
  )
  # The gzip fixture holds the same document and replays identically.
  rp_expect_replay(
    rp_observe(inputs$gzip),
    rp_expected(rp_core_rows, rp_found())
  )
})

test_that("a repeated loc stays a repeated row and one duplicate finding", {
  rp_expect_replay(
    rp_observe(rp_inputs()$duplicates),
    rp_expected(
      rp_rows_of(
        loc = c(
          "https://example.com/page1",
          "https://example.com/page1",
          "https://example.com/page2"
        ),
        lastmod = c("2024-01-15T00:00:00Z", "2024-01-10T00:00:00Z", NA)
      ),
      rp_found(
        code = c(
          "PROTOCOL_DUPLICATE_LOC",
          "PROTOCOL_LASTMOD_DATE_ONLY",
          "PROTOCOL_LASTMOD_DATE_ONLY"
        ),
        subject_ref = c("<src>#entry:2", "<src>#entry:1", "<src>#entry:2"),
        excerpt = c("https://example.com/page1", "2024-01-15", "2024-01-10")
      )
    )
  )
})

test_that("extension columns, field findings and evidence replay in order", {
  path <- rp_inputs()$extensions
  rp_expect_replay(rp_observe(path), rp_extensions_expected)
  # Validation returns findings, never the accepted rows.
  expect_false("loc" %in% names(validate_sitemap(path)))
})

test_that("prefixed and unprefixed core namespaces replay the same fields", {
  inputs <- rp_inputs()
  rp_expect_replay(
    rp_observe(inputs$prefixes),
    rp_expected(
      rp_rows_of(
        loc = c("https://example.com/page1", "https://example.com/page2"),
        lastmod = c("2024-01-15T10:00:00Z", NA),
        changefreq = c("daily", NA),
        priority = c(0.8, NA)
      ),
      rp_found()
    )
  )
  rp_expect_replay(
    rp_observe(inputs$no_namespace),
    rp_expected(
      rp_rows_of(
        loc = c("https://example.com/page1", "https://example.com/page2"),
        lastmod = c("2024-01-15T00:00:00Z", NA)
      ),
      rp_found(
        code = c("SCHEMA_INVALID", "PROTOCOL_LASTMOD_DATE_ONLY"),
        subject_ref = c("<src>", "<src>#entry:1"),
        excerpt = c(NA, "2024-01-15")
      )
    )
  )
})

test_that("a BOM is reported and a UTF-16 document yields no rows", {
  inputs <- rp_inputs()
  rp_expect_replay(
    rp_observe(inputs$bom),
    rp_expected(
      rp_rows_of(loc = "https://example.com/page1"),
      rp_found(code = "ENCODING_BOM_DETECTED", excerpt = "UTF-8")
    )
  )
  rp_expect_replay(
    rp_observe(inputs$utf16),
    rp_expected(
      rp_rows_of(),
      rp_found(
        code = c(
          "ENCODING_NOT_UTF8",
          "UNSUPPORTED_FORMAT",
          "ENCODING_BOM_DECLARATION_CONFLICT",
          "ENCODING_BOM_DETECTED"
        ),
        excerpt = c("UTF-16LE", "<parser message>", NA, "UTF-16LE"),
        layers_run = NULL
      ),
      read_error = rp_parse_error
    )
  )
})

test_that("empty urlset and a local index file replay as zero rows", {
  inputs <- rp_inputs()
  rp_expect_replay(
    rp_observe(inputs$empty),
    rp_expected(
      rp_rows_of(),
      rp_found(
        code = "SCHEMA_INVALID",
        subject_ref = "<src>#field:urlset",
        excerpt = paste0("{", rp_ns, "}urlset")
      )
    )
  )
  rp_expect_replay(
    rp_observe(inputs$local_index),
    rp_expected(rp_rows_of(), rp_found())
  )
})

# ---- required behavior: malformed, HTML, partial, binary ---------------------

test_that("malformed and truncated XML read as errors, validate as findings", {
  inputs <- rp_inputs()
  expected <- rp_expected(
    rp_rows_of(),
    rp_found(
      code = "UNSUPPORTED_FORMAT",
      excerpt = "<parser message>",
      layers_run = NULL
    ),
    read_error = rp_parse_error
  )
  rp_expect_replay(rp_observe(inputs$malformed), expected)
  rp_expect_replay(rp_observe(inputs$partial), expected)
})

test_that("an HTML page is refused by read and flagged by validate", {
  inputs <- rp_inputs()
  expected <- rp_expected(
    rp_rows_of(),
    rp_found(code = "UNSUPPORTED_HTML_MASQUERADE", layers_run = NULL),
    read_error = rp_error_of(
      "sitemapr_unsupported_format",
      "Unsupported sitemap content (sniffed format: html)."
    )
  )
  rp_expect_replay(rp_observe(inputs$html), expected)
  rp_expect_replay(rp_observe(inputs$masquerade), expected)
})

test_that("invalid UTF-8 and NUL bytes in a text sitemap replay as today", {
  inputs <- rp_inputs()
  # Today an invalid byte turns the whole three-line file into one NA row.
  rp_expect_replay(
    rp_observe(inputs$bad_utf8),
    rp_expected(
      rp_rows_of(loc = NA_character_),
      rp_found(
        code = c("ENCODING_NOT_UTF8", "PROTOCOL_URL_NOT_ABSOLUTE"),
        subject_ref = c("<src>", "<src>#line:1"),
        excerpt = c("UTF-8", NA),
        line = c(NA, 1L),
        layers_run = NULL
      )
    )
  )
  rp_expect_replay(
    rp_observe(inputs$nul),
    rp_expected(
      rp_rows_of(),
      rp_found(
        code = "UNSUPPORTED_FORMAT",
        excerpt = "<parser message>",
        layers_run = NULL
      ),
      read_error = rp_error_of(
        "sitemapr_unsupported_format",
        "Unsupported sitemap content (sniffed format: binary)."
      )
    )
  )
})

# ---- required behavior: index over a mocked origin ---------------------------

test_that("a mocked index replays its children's rows, findings and fetches", {
  tracker <- rp_local_server(rp_index_map)
  c1 <- "https://example.org/c1.xml"
  c2 <- "https://example.org/c2.xml"
  rp_expect_replay(
    rp_observe(rp_index_root, src = NULL),
    rp_expected(
      rp_rows_of(
        loc = c(
          "https://example.org/a",
          "https://example.org/a",
          "https://example.org/b"
        ),
        priority = c(NA, NA, 9),
        source = c(c1, c1, c2)
      ),
      rp_found(
        code = c("PROTOCOL_PRIORITY_OUT_OF_RANGE", "PROTOCOL_DUPLICATE_LOC"),
        subject_ref = c(paste0(c2, "#entry:1"), paste0(c1, "#entry:2")),
        excerpt = c("9", "https://example.org/a")
      )
    )
  )
  # read, validate and audit each fetch the root and both children once.
  expect_identical(tracker$urls, rep(c(rp_index_root, c1, c2), 3L))

  sources <- attr(suppressWarnings(read_sitemap(rp_index_root)), "sources")
  expect_identical(sources$requested_url, c(rp_index_root, c1, c2))
  expect_identical(sources$status, c(200L, 200L, 200L))
  expect_identical(
    sources$format,
    c("xml-sitemapindex", "xml-urlset", "xml-urlset")
  )
})

# ---- required behavior: replay twice -----------------------------------------

test_that("two replays in one session give identical observations", {
  rp_local_server(rp_index_map)
  replay <- function() {
    c(
      lapply(rp_inputs(), rp_observe),
      list(index = rp_observe(rp_index_root, src = NULL))
    )
  }
  first <- replay()
  second <- replay()
  expect_identical(rp_diff(second, first), character(0))
  expect_identical(second, first)
})

# ---- mutation checks: the comparator must see each change --------------------

# Drop row or finding `i` from every vector of one observation part.
rp_drop <- function(part, i) {
  lapply(part, function(v) if (is.list(v)) v else v[-i])
}

test_that("the comparator detects a dropped repeated entry", {
  observed <- rp_observe(rp_inputs()$extensions)
  rp_expect_replay(observed, rp_extensions_expected)
  dropped <- observed
  dropped$read <- rp_drop(observed$read, 2L) # the second "/a" row
  diffs <- rp_diff(dropped, rp_extensions_expected)
  expect_true(any(startsWith(diffs, "$read$loc: 2 values, expected 3")))
  # A set comparison would call the copy equal.
  expect_setequal(dropped$read$loc, rp_extensions_expected$read$loc)
})

test_that("the comparator detects a foreign loc at the same count", {
  observed <- rp_observe(rp_inputs()$extensions)
  swapped <- observed
  swapped$audit_urls$loc[[2L]] <- "https://example.org/foreign"
  diffs <- rp_diff(swapped, rp_extensions_expected)
  expect_identical(diffs, "$audit_urls$loc[2]: differs")
  # A row count would call the copy equal.
  expect_length(swapped$audit_urls$loc, 3L)
})

test_that("the comparator detects a removed finding", {
  observed <- rp_observe(rp_inputs()$extensions)
  removed <- observed
  removed$validate <- rp_drop(observed$validate, 6L) # the duplicate finding
  diffs <- rp_diff(removed, rp_extensions_expected)
  expect_true(any(startsWith(diffs, "$validate$code: 7 values, expected 8")))
})

# ---- known defect SITE-mhpogeou: a foreign loc displaces the core loc --------

# Core elements are matched by local name only, so a foreign <x:loc> placed
# before <loc> is the one read. Intended once SITE-mhpogeou lands:
mhpogeou_intended_loc <- "https://example.org/real"
mhpogeou_intended_index_requests <- c(
  "https://example.org/d1-index.xml",
  "https://example.org/real.xml"
)

mhpogeou_urlset <- rp_urlset(paste0(
  "<url><x:loc xmlns:x=\"urn:other\">https://example.org/foreign</x:loc>",
  "<loc>https://example.org/real</loc></url>"
))

mhpogeou_index_map <- list(
  "https://example.org/d1-index.xml" = rp_index(paste0(
    "<sitemap><x:loc xmlns:x=\"urn:other\">https://example.org/foreign.xml",
    "</x:loc><loc>https://example.org/real.xml</loc></sitemap>"
  )),
  "https://example.org/real.xml" = rp_urlset(
    "<url><loc>https://example.org/r</loc></url>"
  ),
  "https://example.org/foreign.xml" = rp_urlset(
    "<url><loc>https://example.org/f</loc></url>"
  )
)

test_that("SITE-mhpogeou: a foreign x:loc placed first wins today", {
  observed <- rp_observe(rp_file(mhpogeou_urlset))
  rp_expect_replay(
    observed,
    rp_expected(
      rp_rows_of(loc = "https://example.org/foreign"),
      rp_found(code = "SCHEMA_UNKNOWN_NAMESPACE", excerpt = "urn:other")
    )
  )
  expect_false(identical(observed$read$loc, mhpogeou_intended_loc))
})

test_that("SITE-mhpogeou: an index fetches the foreign child today", {
  tracker <- rp_local_server(mhpogeou_index_map)
  root <- "https://example.org/d1-index.xml"
  foreign <- "https://example.org/foreign.xml"
  rp_expect_replay(
    rp_observe(root, src = NULL),
    rp_expected(
      rp_rows_of(loc = "https://example.org/f", source = foreign),
      rp_found(
        code = "SCHEMA_UNKNOWN_NAMESPACE",
        subject_ref = root,
        excerpt = "urn:other"
      )
    )
  )
  expect_identical(tracker$urls, rep(c(root, foreign), 3L))
  expect_false("https://example.org/real.xml" %in% tracker$urls)
})

# ---- known defect SITE-cdtaemxi: an oversize URL aborts validation -----------

# The duplicate-loc maps key an environment by URL, and an R symbol is capped
# at 10,000 bytes, so a 10,001-byte loc aborts validation before the entries
# after it are checked; audit reports the abort as FETCH_FAILED. Intended once
# SITE-cdtaemxi lands: the length finding, then the later entry's finding.
cdtaemxi_long <- paste0("https://example.org/", strrep("a", 9981L))
cdtaemxi_later <- "ftp://example.org/x"
cdtaemxi_abort <- rp_error_of(
  "simpleError",
  "variable names are limited to 10000 bytes"
)
cdtaemxi_intended_xml <- c(
  "PROTOCOL_URL_TOO_LONG" = "<src>#entry:1",
  "PROTOCOL_URL_NOT_ABSOLUTE" = "<src>#entry:2"
)
cdtaemxi_intended_text <- c(
  "PROTOCOL_URL_TOO_LONG" = "<src>#line:1",
  "PROTOCOL_URL_NOT_ABSOLUTE" = "<src>#line:2"
)

# Read keeps both rows; validate aborts; audit records one FETCH_FAILED.
cdtaemxi_expected <- function() {
  rows <- rp_rows_of(loc = c(cdtaemxi_long, cdtaemxi_later))
  list(
    read = c(rows, list(problems = rp_no_problems)),
    validate = cdtaemxi_abort,
    audit_urls = rows,
    audit_findings = rp_found(
      code = "FETCH_FAILED",
      excerpt = "<src>",
      layers_run = NULL
    )
  )
}

test_that("SITE-cdtaemxi: a 10,001-byte XML loc aborts validation today", {
  expect_identical(nchar(cdtaemxi_long, type = "bytes"), 10001L)
  path <- rp_file(rp_urlset(paste0(
    "<url><loc>",
    cdtaemxi_long,
    "</loc></url><url><loc>",
    cdtaemxi_later,
    "</loc></url>"
  )))
  rp_expect_replay(rp_observe(path), cdtaemxi_expected())
})

test_that("SITE-cdtaemxi: a 10,001-byte text URL aborts validation today", {
  path <- rp_file(paste0(cdtaemxi_long, "\n", cdtaemxi_later, "\n"), ".txt")
  rp_expect_replay(rp_observe(path), cdtaemxi_expected())
})

test_that("SITE-cdtaemxi: a 10,001-byte index child aborts read today", {
  root <- "https://example.org/d2-index.xml"
  tracker <- rp_local_server(stats::setNames(
    list(rp_index(paste0(
      "<sitemap><loc>",
      cdtaemxi_long,
      "</loc></sitemap><sitemap><loc>",
      cdtaemxi_later,
      "</loc></sitemap>"
    ))),
    root
  ))
  rp_expect_replay(
    rp_observe(root, src = NULL),
    list(
      read = cdtaemxi_abort,
      validate = cdtaemxi_abort,
      audit_urls = rp_rows_of(),
      audit_findings = rp_found(
        code = "FETCH_FAILED",
        subject_ref = root,
        excerpt = root,
        layers_run = NULL
      )
    )
  )
  # No child is fetched: every path stops at the root.
  expect_identical(tracker$urls, rep(root, 3L))
})
