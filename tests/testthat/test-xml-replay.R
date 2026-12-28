# Offline XML replay (SITE-qjjrtwbx).
#
# read_sitemap(), validate_sitemap() and audit_sitemap() each parse the XML on
# their own path, so a consolidation can move one path and leave the others,
# or move two of them onto the same wrong URL. This file replays fixed inputs
# through every public path and compares each path with its own recorded
# observation: the ordered occurrences, every field, the namespace-bearing
# extension columns, duplicate rows, and the findings with their subjects,
# evidence and run attributes. Validation returns findings, never rows. Each
# finding's grade, message and hint, and audit's sources, problems and tree,
# are compared through a digest (rp_digest()); a regrade or reword shows.
#
# Replay command (offline; the epic's verification, mutation checks included):
#   Rscript -e 'devtools::test(filter = "xml-replay")'
# The large-urlset read-count, time and peak-memory run is a by-hand script,
# outside routine tests: Rscript tools/xml-replay-bench.R
#
# Fixed environment. Origin: inputs are fixtures or generated temp files, and
# the remote index answers from an httr2 mock, so nothing leaves the process.
# Clock: no check reads it, so a lastmod in 2999 draws no finding; the mock
# sends a fixed Date header. Parser: an UNSUPPORTED_FORMAT excerpt is libxml2's
# own message, which differs between libxml2 versions, so the replay records
# that one is there, not its wording (the same for that finding's message and a
# problem's later lines).
#
# Sections:
#   - required behavior: must keep passing through any consolidation;
#   - mutation checks: the comparator catches a dropped repeat, a foreign loc
#     at the same count and a removed finding.

# ---- helpers -----------------------------------------------------------------

skip_on_cran()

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

# A short digest of text the replay compares but does not spell out: a
# polynomial hash over UTF-8 bytes. In a non-UTF-8 locale, paste() can
# convert Latin-1-marked text to the native encoding before enc2utf8().
rp_digest <- function(x) {
  x <- as.character(x)
  x[is.na(x)] <- "<NA>"
  bytes <- as.integer(charToRaw(enc2utf8(paste(x, collapse = "\x1f"))))
  h <- 0
  for (b in bytes) {
    h <- (h * 257 + b) %% 2147483647
  }
  sprintf("%08x", as.integer(h))
}

# A message's first line: a parse failure's later lines quote libxml2.
rp_first_line <- function(x) sub("\n.*$", "", x)

# The ordered row observation: every occurrence, every field. A lastmod keeps
# its fractional seconds, written only when there are some.
rp_rows <- function(rows, src) {
  lastmod <- format(rows$lastmod, "%Y-%m-%dT%H:%M:%OS3Z", tz = "UTC")
  list(
    loc = rows$loc,
    lastmod = sub(".000Z", "Z", lastmod, fixed = TRUE),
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
# `detail` digests, row by row, the severity, layer, subject type, mode,
# strict-only flag, evidence column, message and remediation hint, so a
# regrade or a reword on one path shows without spelling every message out.
rp_findings <- function(f, src) {
  excerpt <- vapply(f$evidence, function(e) e$excerpt, character(1))
  line <- vapply(f$evidence, function(e) e$line, integer(1))
  column <- vapply(f$evidence, function(e) e$column, integer(1))
  parser <- f$code == "UNSUPPORTED_FORMAT" & !is.na(excerpt)
  excerpt[parser] <- "<parser message>"
  message <- rp_token(f$message, src)
  message[parser] <- sub(":.*$", ": <parser message>", message[parser])
  detail <- paste(
    f$severity,
    f$layer,
    f$subject_type,
    f$mode,
    f$is_strict_only,
    column,
    message,
    f$remediation_hint,
    sep = "|"
  )
  list(
    code = f$code,
    subject_ref = rp_token(f$subject_ref, src),
    excerpt = rp_token(excerpt, src),
    line = line,
    detail = rp_digest(detail),
    run = list(
      layers_run = attr(f, "layers_run"),
      page_coverage = attr(f, "page_coverage"),
      ruleset_run = attr(f, "ruleset_run")
    )
  )
}

# Audit's own sources, problems and tree: the row counts, then a digest of
# every column but the fetch timing (a problem's message by its first line). A
# `reason_code` is left out where nothing was refused, as the pins are older.
rp_audit_state <- function(a, src) {
  flat <- function(col) {
    vapply(col, function(v) paste(unlist(v), collapse = ","), character(1))
  }
  cells <- function(tbl) {
    if (all(is.na(tbl[["reason_code"]]))) {
      tbl$reason_code <- NULL
    }
    cols <- lapply(tbl, function(col) {
      rp_token(if (is.list(col)) flat(col) else as.character(col), src)
    })
    do.call(paste, c(unname(cols), sep = "|"))
  }
  s <- a$sources
  s$timing <- NULL
  # Three columns that were always empty when the pins were made (#156).
  s[c("root", "namespaces", "profile_id")] <- list(NA, "", NA)
  p <- a$problems
  p$message <- rp_first_line(p$message)
  sprintf(
    "%d/%d/%d %s",
    nrow(s),
    nrow(p),
    nrow(a$tree),
    rp_digest(c(cells(s), "", cells(p), "", cells(a$tree)))
  )
}

# Check warnings in order, even before an error, independently of the result.
# An error is an observation too: its class and its message's first line.
rp_try <- function(expr, expected_warnings = list()) {
  seen <- new.env(parent = emptyenv())
  seen$warnings <- list()
  result <- tryCatch(
    withCallingHandlers(
      expr,
      warning = function(w) {
        seen$warnings[[length(seen$warnings) + 1L]] <- list(
          class = class(w)[[1L]],
          message = conditionMessage(w)
        )
        tryInvokeRestart("muffleWarning")
      }
    ),
    error = function(e) {
      msg <- strsplit(conditionMessage(e), "\n", fixed = TRUE)[[1L]]
      structure(
        list(error_class = class(e)[[1L]], error = msg[[1L]]),
        class = "rp_error"
      )
    }
  )
  expect_identical(
    seen$warnings,
    expected_warnings,
    label = paste("Warnings from", deparse1(substitute(expr)))
  )
  result
}

rp_or_error <- function(x, observe) {
  if (inherits(x, "rp_error")) unclass(x) else observe(x)
}

# Replay one input through every public path. `src` is the string the source
# path is replaced by "<src>" for; NULL keeps URLs as they are.
rp_observe <- function(
  x,
  src = x,
  read_warnings = list(),
  validate_warnings = list(),
  audit_warnings = list(),
  ...
) {
  rows <- rp_try(read_sitemap(x, ...), read_warnings)
  found <- rp_try(validate_sitemap(x, ...), validate_warnings)
  audit <- rp_try(audit_sitemap(x, ...), audit_warnings)
  list(
    read = rp_or_error(rows, function(r) {
      c(rp_rows(r, src), list(problems = rp_problems(attr(r, "problems"), src)))
    }),
    validate = rp_or_error(found, function(f) rp_findings(f, src)),
    audit_urls = rp_or_error(audit, function(a) rp_rows(audit_urls(a), src)),
    audit_findings = rp_or_error(
      audit,
      function(a) rp_findings(audit_findings(a), src)
    ),
    audit_state = rp_or_error(audit, function(a) rp_audit_state(a, src))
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
  video = "",
  news = "",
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
    video = rep_len(video, n),
    news = rep_len(news, n),
    alternates = rep_len(alternates, n),
    source = rep_len(source, n)
  )
}

rp_found <- function(
  code = character(0),
  subject_ref = "<src>",
  excerpt = NA,
  line = NA,
  detail = rp_digest(character(0)),
  layers_run = "schema"
) {
  n <- length(code)
  list(
    code = code,
    subject_ref = rep_len(subject_ref, n),
    excerpt = rep_len(as.character(excerpt), n),
    line = rep_len(as.integer(line), n),
    detail = detail,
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

# The observations of one input whose read and audit agree on the rows.
# `state` is audit's sources/problems/tree observation (rp_audit_state()).
rp_expected <- function(rows, found, state, read_error = NULL) {
  read <- read_error
  if (is.null(read)) {
    read <- c(rows, list(problems = rp_no_problems))
  }
  list(
    read = read,
    validate = found,
    audit_urls = rows,
    audit_findings = found,
    audit_state = state
  )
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
      "HREFLANG_MISSING_SELF_REFERENCE",
      "HREFLANG_XDEFAULT_MISSING",
      "PROTOCOL_LASTMOD_DATE_ONLY",
      "PROTOCOL_DUPLICATE_LOC",
      "PROTOCOL_PRIORITY_OUT_OF_RANGE",
      "PROTOCOL_CHANGEFREQ_INVALID"
    ),
    subject_ref = c(
      "<src>#field:changefreq",
      "<src>#field:priority",
      "<src>",
      "<src>#entry:1",
      "<src>#entry:1",
      "<src>#entry:2",
      "<src>#entry:2",
      "<src>#entry:3"
    ),
    excerpt = c(
      paste0("{", rp_ns, "}changefreq"),
      paste0("{", rp_ns, "}priority"),
      "https://example.org/a",
      NA,
      "2024-01-02",
      "https://example.org/a",
      "2.0",
      "sometimes"
    ),
    detail = "5fe4bba8"
  ),
  state = "1/0/0 189d6bb2"
)

# A video and a news extension, each in the namespace the spec gives it, and
# lastmods with a +02:00 offset and with fractional seconds.
rp_media_xml <- rp_urlset(
  paste0(
    "<url><loc>https://example.org/v</loc>",
    "<lastmod>2024-03-01T12:30:15.5+02:00</lastmod>",
    "<video:video><video:thumbnail_loc>https://example.org/v.jpg",
    "</video:thumbnail_loc><video:title>V</video:title>",
    "<video:description>A clip</video:description>",
    "<video:content_loc>https://example.org/v.mp4</video:content_loc>",
    "</video:video></url>",
    "<url><loc>https://example.org/n</loc>",
    "<lastmod>2024-03-02T08:00:00.25Z</lastmod>",
    "<news:news><news:publication><news:name>Example</news:name>",
    "<news:language>en</news:language></news:publication>",
    "<news:publication_date>2024-03-02T08:00:00-05:00",
    "</news:publication_date><news:title>N</news:title></news:news></url>"
  ),
  paste0(
    " xmlns:video=\"http://www.google.com/schemas/sitemap-video/1.1\"",
    " xmlns:news=\"http://www.google.com/schemas/sitemap-news/0.9\""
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
    media = rp_file(rp_media_xml),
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
    rp_expected(rp_core_rows, rp_found(), state = "1/0/0 4aa18a8b")
  )
  # The gzip fixture holds the same document; only audit's source differs.
  rp_expect_replay(
    rp_observe(inputs$gzip),
    rp_expected(rp_core_rows, rp_found(), state = "1/0/0 17ca5dd6")
  )
})

test_that("video and news extensions and offset lastmods replay in order", {
  rp_expect_replay(
    rp_observe(rp_inputs()$media),
    rp_expected(
      rp_rows_of(
        loc = c("https://example.org/v", "https://example.org/n"),
        lastmod = c("2024-03-01T10:30:15.500Z", "2024-03-02T08:00:00.250Z"),
        video = c(
          paste(
            "thumbnail_loc=https://example.org/v.jpg title=V",
            "description=A clip content_loc=https://example.org/v.mp4"
          ),
          ""
        ),
        news = c(
          "",
          paste(
            "publication.name=Example publication.language=en",
            "publication_date=2024-03-02T08:00:00-05:00 title=N"
          )
        )
      ),
      rp_found(),
      state = "1/0/0 01fe69be"
    )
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
          "PROTOCOL_LASTMOD_DATE_ONLY",
          "PROTOCOL_DUPLICATE_LOC",
          "PROTOCOL_LASTMOD_DATE_ONLY"
        ),
        subject_ref = c("<src>#entry:1", "<src>#entry:2", "<src>#entry:2"),
        excerpt = c("2024-01-15", "https://example.com/page1", "2024-01-10"),
        detail = "54a277a9"
      ),
      state = "1/0/0 4fb6a2e3"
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
      rp_found(),
      state = "1/0/0 6e452a02"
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
        excerpt = c(NA, "2024-01-15"),
        detail = "2a25eca5"
      ),
      state = "1/0/0 528cb114"
    )
  )
})

test_that("a BOM is reported and a UTF-16 document yields no rows", {
  inputs <- rp_inputs()
  rp_expect_replay(
    rp_observe(inputs$bom),
    rp_expected(
      rp_rows_of(loc = "https://example.com/page1"),
      rp_found(
        code = "ENCODING_BOM_DETECTED",
        excerpt = "UTF-8",
        detail = "5043fa1d"
      ),
      state = "1/0/0 526deb3d"
    )
  )
  rp_expect_replay(
    rp_observe(inputs$utf16),
    rp_expected(
      rp_rows_of(),
      rp_found(
        code = c(
          "UNSUPPORTED_FORMAT",
          "ENCODING_BOM_DECLARATION_CONFLICT",
          "ENCODING_NOT_UTF8",
          "ENCODING_BOM_DETECTED"
        ),
        excerpt = c("<parser message>", NA, "UTF-16LE", "UTF-16LE"),
        detail = "50e21c23",
        layers_run = NULL
      ),
      state = "0/1/0 0f2c8a9c",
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
        excerpt = paste0("{", rp_ns, "}urlset"),
        detail = "3b69e10c"
      ),
      state = "1/0/0 47f3d9e6"
    )
  )
  expected <- rp_expected(
    rp_rows_of(),
    rp_found(
      code = "INDEX_CHILDREN_NOT_READ",
      subject_ref = "<src>#report:offline",
      detail = "0d2baac7"
    ),
    state = "1/1/0 0b45ce14"
  )
  expected$read$problems <- list(
    category = "index-expansion",
    subject_ref = "<src>"
  )
  rp_expect_replay(rp_observe(inputs$local_index, offline = TRUE), expected)
})

test_that("hreflang links and graph findings track rows across a gap", {
  # Only the last link targets another submitted URL. Moving it up one
  # row changes the source of the one-way edge without changing the counts.
  replay <- function(links) {
    body <- paste0(
      "<url><loc>https://example.org/",
      c("a", "b", "c"),
      "</loc>",
      links,
      "</url>",
      collapse = ""
    )
    rp_observe(rp_file(rp_urlset(body, rp_ext_ns)))
  }
  links <- c(
    '<xhtml:link rel="alternate" hreflang="de" href="https://example.org/de"/>',
    "",
    '<xhtml:link rel="alternate" hreflang="en" href="https://example.org/a"/>'
  )
  expected <- rp_expected(
    rp_rows_of(
      loc = c(
        "https://example.org/a",
        "https://example.org/b",
        "https://example.org/c"
      ),
      alternates = c(
        "de=https://example.org/de",
        "",
        "en=https://example.org/a"
      )
    ),
    rp_found(
      code = c(
        "HREFLANG_NON_RECIPROCAL",
        "HREFLANG_MISSING_SELF_REFERENCE",
        "HREFLANG_MISSING_SELF_REFERENCE",
        "HREFLANG_XDEFAULT_MISSING",
        "HREFLANG_XDEFAULT_MISSING"
      ),
      subject_ref = c(
        "<src>",
        "<src>",
        "<src>",
        "<src>#entry:1",
        "<src>#entry:3"
      ),
      excerpt = c(
        "https://example.org/c -> https://example.org/a",
        "https://example.org/a",
        "https://example.org/c",
        NA,
        NA
      ),
      detail = "7dcb7315"
    ),
    state = "1/0/0 70f49858"
  )
  rp_expect_replay(replay(links), expected)

  shifted <- replay(links[c(1, 3, 2)])
  expect_identical(
    rp_diff(shifted, expected),
    c(
      "$read$alternates[2, 3]: differs",
      "$validate$subject_ref[5]: differs",
      "$validate$excerpt[1, 3]: differs",
      "$validate$detail[1]: differs",
      "$audit_urls$alternates[2, 3]: differs",
      "$audit_findings$subject_ref[5]: differs",
      "$audit_findings$excerpt[1, 3]: differs",
      "$audit_findings$detail[1]: differs"
    )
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
      detail = "17c6c3fd",
      layers_run = NULL
    ),
    state = "0/1/0 0f2c8a9c",
    read_error = rp_parse_error
  )
  rp_expect_replay(rp_observe(inputs$malformed), expected)
  rp_expect_replay(rp_observe(inputs$partial), expected)
})

test_that("an HTML page is refused by read and flagged by validate", {
  inputs <- rp_inputs()
  expected <- rp_expected(
    rp_rows_of(),
    rp_found(
      code = "UNSUPPORTED_HTML_MASQUERADE",
      detail = "6a75cf47",
      layers_run = NULL
    ),
    state = "0/1/0 0e28bd0d",
    read_error = rp_error_of(
      "sitemapr_unsupported_format",
      "Unsupported sitemap content (sniffed format: html)."
    )
  )
  rp_expect_replay(rp_observe(inputs$html), expected)
  rp_expect_replay(rp_observe(inputs$masquerade), expected)
})

test_that("a NUL byte in a text sitemap is refused as binary content", {
  rp_expect_replay(
    rp_observe(rp_inputs()$nul),
    rp_expected(
      rp_rows_of(),
      rp_found(
        code = "UNSUPPORTED_FORMAT",
        excerpt = "<parser message>",
        detail = "17c6c3fd",
        layers_run = NULL
      ),
      state = "0/1/0 69780f42",
      read_error = rp_error_of(
        "sitemapr_unsupported_format",
        "Unsupported sitemap content (sniffed format: binary)."
      )
    )
  )
})

# ---- required behavior: index over a mocked origin ---------------------------

test_that("a missing index child warns once on each public path", {
  tracker <- rp_local_server(rp_index_map[1:2])
  expected <- list(list(
    class = "sitemapr_http_warning",
    message = "HTTP 404 while fetching https://example.org/c2.xml."
  ))
  rp_observe(
    rp_index_root,
    src = NULL,
    read_warnings = expected,
    validate_warnings = expected,
    audit_warnings = expected
  )
  expect_identical(tracker$urls, rep(names(rp_index_map), 3L))
})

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
        code = c(
          "SCHEMA_INVALID",
          "PROTOCOL_DUPLICATE_LOC",
          "PROTOCOL_PRIORITY_OUT_OF_RANGE"
        ),
        subject_ref = c(
          paste0(c2, "#field:priority"),
          paste0(c1, "#entry:2"),
          paste0(c2, "#entry:1")
        ),
        excerpt = c(
          paste0("{", rp_ns, "}priority"),
          "https://example.org/a",
          "9"
        ),
        detail = "2d154e96"
      ),
      state = "3/0/2 3e1c7c74"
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
      lapply(rp_inputs(), rp_observe, offline = TRUE),
      list(index = rp_observe(rp_index_root, src = NULL))
    )
  }
  first <- replay()
  second <- replay()
  expect_identical(rp_diff(second, first), character(0))
  expect_identical(second, first)
})

# ---- required behavior: an oversize URL (SITE-cdtaemxi) ----------------------

# An R symbol is capped at 10,000 bytes. The duplicate-loc passes and the index
# fetch cache once named bindings after the URL, so a 10,001-byte loc aborted
# validation before the entries after it were checked, and an index with such a
# child aborted the read. Now each path reports the length finding and goes on.
# The intended constants were derived before the fix by simulating it.
cdtaemxi_long <- paste0("https://example.org/", strrep("a", 9981L))
cdtaemxi_later <- "ftp://example.org/x"
cdtaemxi_intended_xml <- rp_found(
  code = c(
    "SCHEMA_INVALID",
    "PROTOCOL_URL_NOT_ABSOLUTE",
    "PROTOCOL_URL_TOO_LONG"
  ),
  subject_ref = c("<src>#field:loc", "<src>#entry:2", "<src>#entry:1"),
  excerpt = c(
    paste0("{", rp_ns, "}loc"),
    cdtaemxi_later,
    substr(cdtaemxi_long, 1L, 500L)
  ),
  detail = "1c6214e3"
)
cdtaemxi_intended_text <- rp_found(
  code = c("PROTOCOL_URL_NOT_ABSOLUTE", "PROTOCOL_TEXT_URL_TOO_LONG"),
  subject_ref = c("<src>#line:2", "<src>#line:1"),
  excerpt = c(cdtaemxi_later, substr(cdtaemxi_long, 1L, 200L)),
  line = c(2L, 1L),
  detail = "1701d47b",
  layers_run = NULL
)

test_that("SITE-cdtaemxi: a 10,001-byte XML loc is reported, then the rest", {
  expect_identical(nchar(cdtaemxi_long, type = "bytes"), 10001L)
  path <- rp_file(rp_urlset(paste0(
    "<url><loc>",
    cdtaemxi_long,
    "</loc></url><url><loc>",
    cdtaemxi_later,
    "</loc></url>"
  )))
  rp_expect_replay(
    rp_observe(path),
    rp_expected(
      rp_rows_of(loc = c(cdtaemxi_long, cdtaemxi_later)),
      cdtaemxi_intended_xml,
      state = "1/0/0 7df7f35b"
    )
  )
})

test_that("SITE-cdtaemxi: a 10,001-byte text URL is reported, then the rest", {
  path <- rp_file(paste0(cdtaemxi_long, "\n", cdtaemxi_later, "\n"), ".txt")
  rp_expect_replay(
    rp_observe(path),
    rp_expected(
      rp_rows_of(loc = c(cdtaemxi_long, cdtaemxi_later)),
      cdtaemxi_intended_text,
      state = "1/0/0 10aea0a1"
    )
  )
})

# The index case: both children are reported (the long one as unfetchable, the
# ftp one as refused, neither requested), and validation reaches the index
# entries.
cdtaemxi_index_root <- "https://example.org/d2-index.xml"
cdtaemxi_intended_index <- rp_found(
  code = c(
    "FETCH_SSRF_BLOCKED",
    "FETCH_FAILED",
    "SCHEMA_INVALID",
    "PROTOCOL_URL_NOT_ABSOLUTE",
    "PROTOCOL_URL_TOO_LONG"
  ),
  subject_ref = c(
    cdtaemxi_later,
    cdtaemxi_long,
    paste0(cdtaemxi_index_root, "#field:loc"),
    paste0(cdtaemxi_index_root, "#index-child:2:ftp%3A%2F%2Fexample.org%2Fx"),
    paste0(
      cdtaemxi_index_root,
      "#index-child:1:",
      utils::URLencode(cdtaemxi_long, reserved = TRUE)
    )
  ),
  excerpt = c(
    cdtaemxi_later,
    substr(cdtaemxi_long, 1L, 500L),
    paste0("{", rp_ns, "}loc"),
    cdtaemxi_later,
    substr(cdtaemxi_long, 1L, 500L)
  ),
  detail = "1a9fb32e"
)

test_that("SITE-cdtaemxi: a 10,001-byte index child is reported on read", {
  root <- cdtaemxi_index_root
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
  observed <- rp_observe(root, src = NULL)
  rp_expect_replay(
    observed,
    list(
      read = c(
        rp_rows_of(),
        list(
          problems = list(
            category = c("fetch", "fetch"),
            subject_ref = c(cdtaemxi_long, cdtaemxi_later)
          )
        )
      ),
      validate = cdtaemxi_intended_index,
      audit_urls = rp_rows_of(),
      audit_findings = cdtaemxi_intended_index,
      audit_state = "1/2/2 70440b7e"
    )
  )
  expect_identical(tracker$urls, rep(root, 3L))
  # The warmed (max_active > 1) path looks the child up in the fetch cache too.
  warmed <- suppressWarnings(read_sitemap(root, max_active = 3L))
  expect_identical(rp_rows(warmed, NULL), rp_rows_of())
  expect_identical(
    rp_problems(attr(warmed, "problems"), NULL),
    observed$read$problems
  )
})

# The fetch cache must keep its fetch order, dedup and results for ordinary
# URLs, with and without the warmed (max_active > 1) path and a permuted
# completion order.
cdtaemxi_dedup_root <- "https://example.org/d2-dedup.xml"
cdtaemxi_c1 <- "https://example.org/c1.xml"
cdtaemxi_c2 <- "https://example.org/c2.xml"
cdtaemxi_dedup_map <- stats::setNames(
  list(
    rp_index(paste0(
      "<sitemap><loc>",
      c(cdtaemxi_c1, cdtaemxi_c2, cdtaemxi_c1, "https://EXAMPLE.org/c1.xml"),
      "</loc></sitemap>",
      collapse = ""
    )),
    rp_urlset("<url><loc>https://example.org/a</loc></url>"),
    rp_urlset("<url><loc>https://example.org/b</loc></url>")
  ),
  c(cdtaemxi_dedup_root, cdtaemxi_c1, cdtaemxi_c2)
)

cdtaemxi_read_index <- function(tracker, max_active, order = NULL) {
  tracker$urls <- character(0)
  withr::local_options(sitemapr.completion_order = order)
  r <- suppressWarnings(
    read_sitemap(cdtaemxi_dedup_root, max_active = max_active)
  )
  list(
    requests = tracker$urls,
    rows = rp_rows(r, NULL),
    sources = attr(r, "sources")$requested_url,
    problems = rp_problems(attr(r, "problems"), NULL)
  )
}

test_that("SITE-cdtaemxi: the index fetch cache keeps order and dedup", {
  tracker <- rp_local_server(cdtaemxi_dedup_map)
  serial <- cdtaemxi_read_index(tracker, 1L)
  fetched <- c(cdtaemxi_dedup_root, cdtaemxi_c1, cdtaemxi_c2)
  # The repeated and the host-case children are deduped: each URL is fetched
  # once, and a warmed body is consumed rather than fetched again.
  expect_identical(serial$requests, fetched)
  expect_identical(serial$sources, fetched)
  expect_identical(
    serial$rows,
    rp_rows_of(
      loc = c("https://example.org/a", "https://example.org/b"),
      source = c(cdtaemxi_c1, cdtaemxi_c2)
    )
  )
  expect_identical(serial$problems, rp_no_problems)
  expect_identical(cdtaemxi_read_index(tracker, 3L), serial)
  # A permuted completion order requests the children in that order, and
  # commits the same rows, sources and problems.
  permuted <- cdtaemxi_read_index(tracker, 3L, c(2L, 1L))
  expect_identical(permuted$requests, fetched[c(1L, 3L, 2L)])
  permuted$requests <- serial$requests
  expect_identical(permuted, serial)
})

# A child URL past 4,096 bytes is cached under a hashed name. The warmed path
# must find its body there, not fetch it again inline, and consume the entry.
cdtaemxi_hashed_root <- "https://example.org/d2-hashed.xml"
cdtaemxi_mid <- paste0("https://example.org/", strrep("m", 5000L), ".xml")
cdtaemxi_hashed_map <- stats::setNames(
  list(
    rp_index(paste0(
      "<sitemap><loc>",
      c(cdtaemxi_mid, cdtaemxi_c2),
      "</loc></sitemap>",
      collapse = ""
    )),
    rp_urlset("<url><loc>https://example.org/a</loc></url>"),
    rp_urlset("<url><loc>https://example.org/b</loc></url>")
  ),
  c(cdtaemxi_hashed_root, cdtaemxi_mid, cdtaemxi_c2)
)

test_that("SITE-cdtaemxi: a hashed fetch-cache entry is hit and consumed", {
  expect_gt(nchar(cdtaemxi_mid, type = "bytes"), 4096L)
  tracker <- rp_local_server(cdtaemxi_hashed_map)
  r <- suppressWarnings(read_sitemap(cdtaemxi_hashed_root, max_active = 3L))
  expect_identical(
    tracker$urls,
    c(cdtaemxi_hashed_root, cdtaemxi_mid, cdtaemxi_c2)
  )
  expect_identical(
    rp_rows(r, NULL),
    rp_rows_of(
      loc = c("https://example.org/a", "https://example.org/b"),
      source = c(cdtaemxi_mid, cdtaemxi_c2)
    )
  )
  # The cache itself: each warmed entry is read once and then removed.
  tracker$urls <- character(0)
  acc <- new.env(parent = emptyenv())
  acc$fetch_cache <- new.env(parent = emptyenv())
  children <- c(cdtaemxi_mid, cdtaemxi_c2)
  sitemapr_test_call(
    "fetch_batch_into_cache",
    children,
    3L,
    "sitemapr-test",
    fetch_limits(),
    request_policy(),
    acc
  )
  expect_length(ls(acc$fetch_cache, all.names = TRUE), 2L)
  for (u in children) {
    sitemapr_test_call(
      "child_fetch_cached",
      u,
      "sitemapr-test",
      fetch_limits(),
      request_policy(),
      acc
    )
  }
  expect_identical(tracker$urls, children)
  expect_length(ls(acc$fetch_cache, all.names = TRUE), 0L)
})

# ---- required behavior: a foreign loc never displaces the core loc -----------

# Core elements are read in their parent's namespace or the sitemaps.org one
# (SITE-mhpogeou), so under a sitemaps.org root a foreign <x:loc> placed before
# <loc> is not read, and an index never fetches the child it names.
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

test_that("SITE-mhpogeou: a foreign x:loc placed first does not win", {
  observed <- rp_observe(rp_file(mhpogeou_urlset))
  rp_expect_replay(
    observed,
    rp_expected(
      rp_rows_of(loc = mhpogeou_intended_loc),
      rp_found(
        code = "SCHEMA_UNKNOWN_NAMESPACE",
        excerpt = "urn:other",
        detail = "321daabd"
      ),
      state = "1/0/0 7325ac28"
    )
  )
  expect_identical(observed$read$loc, mhpogeou_intended_loc)
})

test_that("SITE-mhpogeou: a gzipped or BOM urlset reads the core loc too", {
  gz <- tempfile("replay-", fileext = ".xml.gz")
  con <- gzfile(gz, "wb")
  writeBin(charToRaw(mhpogeou_urlset), con)
  close(con)
  bom <- rp_file(c(as.raw(c(0xef, 0xbb, 0xbf)), charToRaw(mhpogeou_urlset)))
  for (path in c(gz, bom)) {
    observed <- rp_observe(path)
    expect_identical(observed$read$loc, mhpogeou_intended_loc)
    expect_identical(observed$audit_urls$loc, mhpogeou_intended_loc)
    expect_false(any(grepl("foreign", observed$validate$excerpt, fixed = TRUE)))
  }
})

test_that("SITE-mhpogeou: an index never fetches the foreign child", {
  tracker <- rp_local_server(mhpogeou_index_map)
  root <- "https://example.org/d1-index.xml"
  real <- "https://example.org/real.xml"
  rp_expect_replay(
    rp_observe(root, src = NULL),
    rp_expected(
      rp_rows_of(loc = "https://example.org/r", source = real),
      rp_found(
        code = "SCHEMA_UNKNOWN_NAMESPACE",
        subject_ref = root,
        excerpt = "urn:other",
        detail = "321daabd"
      ),
      state = "2/0/1 34a18fdb"
    )
  )
  expect_identical(tracker$urls, rep(mhpogeou_intended_index_requests, 3L))
  expect_false("https://example.org/foreign.xml" %in% tracker$urls)
})

# ---- mutation checks: the comparator must see each change --------------------

test_that("replay detects added, lost and reordered warnings before errors", {
  first <- list(class = "simpleWarning", message = "first")
  second <- list(class = "simpleWarning", message = "second")
  expected <- list(first, second, second)
  warn_then_fail <- function() {
    warning("first")
    warning("second")
    warning("second")
    stop("failed")
  }
  result <- rp_try(warn_then_fail(), expected)
  expect_identical(unclass(result), rp_error_of("simpleError", "failed"))
  expect_failure(rp_try(warn_then_fail()))
  expect_failure(rp_try(stop("failed"), expected))
  expect_failure(rp_try(warn_then_fail(), list(first, second)))
  expect_failure(rp_try(warn_then_fail(), rev(expected)))
})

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

# ---- required behavior: invalid UTF-8 in a text sitemap (#40) ----------------

test_that("a bad byte costs one line and leaves a problem at that line", {
  expected <- rp_expected(
    rp_rows_of(loc = c("https://example.org/a", "https://example.org/c")),
    rp_found(
      code = "ENCODING_NOT_UTF8",
      excerpt = "UTF-8",
      detail = "69fa64f4",
      layers_run = NULL
    ),
    state = "1/1/0 7ffd0cef"
  )
  expected$read$problems <- list(
    category = "classification",
    subject_ref = "<src>#line:2"
  )
  rp_expect_replay(rp_observe(rp_inputs()$bad_utf8), expected)
})
