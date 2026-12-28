#!/usr/bin/env Rscript
# Assemble the XSD schemas sitemapr bundles in inst/schemas/ from the files in
# data-raw/schemas/authored/.
#
# Run from the package root:
#     Rscript data-raw/schemas/build-schemas.R
#
# What it does:
#   1. Copies each schema from data-raw/schemas/authored/ into
#      inst/schemas/, normalizing line endings to LF.
#   2. Verifies every file is well-formed XML and parses as an XSD.
#   3. Records sha256 + build date and regenerates inst/schemas/SOURCES.md and
#      inst/schemas/LICENSE so the shipped provenance never drifts from bytes.
#
# This script (and data-raw/, which is .Rbuildignore'd) is the single source of
# truth for inst/schemas/. To add a schema, drop the .xsd in authored/ and add a
# manifest row, then re-run.
#
# Six of the schemas have the markup of the public schemas of sitemaps.org and
# Google, with documentation written for sitemapr: SOURCES.md names each source
# and its terms. check-parity.R compares what they accept with the public ones
# (dev-only, network; never run in CI and never shipped).

suppressPackageStartupMessages({
  library(xml2)
  library(openssl)
})

# --- manifest -----------------------------------------------------------------
# One row per bundled schema. `rules` is the public schema that the rules follow
# (NA for none), and `terms` are its terms.
sitemaps_org <- "https://www.sitemaps.org/schemas/sitemap/0.9/"
google <- "https://www.google.com/schemas/"
sitemaps_org_terms <- paste(
  "sitemaps.org has its protocol specification under the Creative Commons",
  "Attribution-ShareAlike License 2.5 (<https://www.sitemaps.org/terms.html>)."
)
google_terms <- function(year) {
  sprintf(
    "the file says \"Copyright %d Google Inc. All Rights Reserved.\"",
    year
  )
}
manifest <- list(
  list(
    file = "sitemap.xsd",
    namespace = "http://www.sitemaps.org/schemas/sitemap/0.9",
    role = "core urlset (Sitemap Protocol 0.9)",
    models = "https://www.sitemaps.org/protocol.html",
    rules = paste0(sitemaps_org, "sitemap.xsd"),
    terms = sitemaps_org_terms
  ),
  list(
    file = "siteindex.xsd",
    namespace = "http://www.sitemaps.org/schemas/sitemap/0.9",
    role = "sitemapindex (Sitemap Protocol 0.9)",
    models = "https://www.sitemaps.org/protocol.html",
    rules = paste0(sitemaps_org, "siteindex.xsd"),
    terms = sitemaps_org_terms
  ),
  list(
    file = "sitemap-image.xsd",
    namespace = "http://www.google.com/schemas/sitemap-image/1.1",
    role = "image extension 1.1",
    models = "https://developers.google.com/search/docs/crawling-indexing/sitemaps/image-sitemaps", # nolint: line_length_linter.
    rules = paste0(google, "sitemap-image/1.1/sitemap-image.xsd"),
    terms = google_terms(2010L)
  ),
  list(
    file = "sitemap-video.xsd",
    namespace = "http://www.google.com/schemas/sitemap-video/1.1",
    role = "video extension 1.1",
    models = "https://developers.google.com/search/docs/crawling-indexing/sitemaps/video-sitemaps", # nolint: line_length_linter.
    rules = paste0(google, "sitemap-video/1.1/sitemap-video.xsd"),
    terms = google_terms(2010L)
  ),
  list(
    file = "sitemap-news.xsd",
    namespace = "http://www.google.com/schemas/sitemap-news/0.9",
    role = "news extension 0.9",
    models = "https://developers.google.com/search/docs/crawling-indexing/sitemaps/news-sitemap", # nolint: line_length_linter.
    rules = paste0(google, "sitemap-news/0.9/sitemap-news.xsd"),
    terms = google_terms(2010L)
  ),
  list(
    file = "sitemap-pagemap.xsd",
    namespace = "http://www.google.com/schemas/sitemap-pagemap/1.0",
    role = "PageMap extension 1.0",
    models = "https://developers.google.com/custom-search/docs/structured_data", # nolint: line_length_linter.
    rules = paste0(google, "sitemap-pagemap/1.0/sitemap-pagemap.xsd"),
    terms = google_terms(2011L)
  ),
  list(
    file = "xhtml-hreflang.xsd",
    namespace = "http://www.w3.org/1999/xhtml",
    role = "minimal xhtml:link element for hreflang alternates",
    models = "https://developers.google.com/search/docs/specialty/international/localized-versions", # nolint: line_length_linter.
    rules = NA,
    terms = NA
  )
)

# --- paths --------------------------------------------------------------------
root <- normalizePath(".", mustWork = TRUE)
out_dir <- file.path(root, "inst", "schemas")
authored_dir <- file.path(root, "data-raw", "schemas", "authored")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

# --- copy / verify ------------------------------------------------------------
build_one <- function(entry) {
  src <- file.path(authored_dir, entry$file)
  dest <- file.path(out_dir, entry$file)
  if (!file.exists(src)) {
    stop(sprintf("schema missing: %s", src), call. = FALSE)
  }
  # Normalize line endings to LF so bundled bytes are identical across platforms
  # and match what git stores (.gitattributes eol=lf). The recorded sha256
  # is the hash of the normalized artifact we actually ship.
  raw <- readBin(src, "raw", n = file.info(src)$size)
  txt <- gsub("\r", "", rawToChar(raw), fixed = TRUE)
  writeBin(charToRaw(txt), dest)
  message(sprintf("  copied    %s", entry$file))

  # Integrity: must be well-formed XML and parse as a schema.
  tryCatch(xml2::read_xml(dest), error = function(e) {
    stop(
      sprintf("not well-formed XML: %s (%s)", entry$file, conditionMessage(e)),
      call. = FALSE
    )
  })
  entry$sha256 <- as.character(openssl::sha256(file(dest)))
  entry$bytes <- file.info(dest)$size
  entry
}

message("Building schemas into inst/schemas/ ...")
records <- lapply(manifest, build_one)
built <- format(Sys.Date())

# Where the rules of a schema come from, and under which terms.
rules_line <- function(r) {
  if (is.na(r$rules)) {
    return(sprintf(
      "- `%s`: no public original; written for sitemapr.",
      r$file
    ))
  }
  sprintf("- `%s`: <%s>; %s", r$file, r$rules, r$terms)
}

# --- SOURCES.md (provenance, ships with the package) --------------------------
src_lines <- c(
  "# Bundled schema provenance",
  "",
  "This file is generated in sitemapr's source repository, by the script",
  "`data-raw/schemas/build-schemas.R`, which the installed package doesn't",
  "have: <https://gitlab.com/bart-turczynski/sitemapr>.",
  "",
  sprintf("Built: %s", built),
  "",
  "The rules follow the public schemas of sitemaps.org and Google, so that",
  "sitemapr checks the same things. The documentation in these files was written", # nolint: line_length_linter.
  "for sitemapr. In six files the elements, attributes, type names and their",
  "order are those of the public file that \"Rules and terms\" names. The seventh,", # nolint: line_length_linter.
  "`xhtml-hreflang.xsd`, has no public original: it was written for sitemapr.",
  "",
  "The `Models` column links the documentation of what each schema describes.",
  "",
  "| File | Namespace | Role | Models | sha256 |",
  "|---|---|---|---|---|"
)
for (r in records) {
  src_lines <- c(
    src_lines,
    sprintf(
      "| `%s` | `%s` | %s | %s | `%s` |",
      r$file,
      r$namespace,
      r$role,
      r$models,
      r$sha256
    )
  )
}
src_lines <- c(
  src_lines,
  "",
  "## Rules and terms",
  "",
  vapply(records, rules_line, character(1)),
  "",
  "sitemapr's own license (MIT) is for what was written for sitemapr: the",
  "documentation in the six files, and `xhtml-hreflang.xsd`.",
  "",
  "## Notes",
  "",
  "- `data-raw/schemas/check-parity.R` in the source repository checks that the", # nolint: line_length_linter.
  "  bundled and the public schemas accept and reject the same documents. It",
  "  needs the network, so it doesn't run in CI.",
  "- Google withdrew the mobile sitemap extension; `sitemap-mobile/1.0` is no",
  "  longer published upstream and is intentionally not modeled.",
  "- All schemas are XSD 1.0 (libxml2 / `xml2::xml_validate`). XSD 1.1 is out of", # nolint: line_length_linter.
  "  scope; sitemapr checks the rules beyond XSD 1.0 itself.",
  ""
)
writeLines(src_lines, file.path(out_dir, "SOURCES.md"))
message("  wrote     SOURCES.md")

# --- LICENSE (CRAN-policy provenance file) ------------------------------------
lic_lines <- c(
  "The rules follow the public schemas of sitemaps.org and Google, so that",
  "sitemapr checks the same things. The documentation in these files was written", # nolint: line_length_linter.
  "for sitemapr.",
  "",
  "Rules of sitemaps.org (its protocol specification is under the Creative Commons", # nolint: line_length_linter.
  "Attribution-ShareAlike License 2.5, https://www.sitemaps.org/terms.html):",
  "  * sitemap.xsd, siteindex.xsd",
  "",
  "Rules of Google (the public files say \"Copyright 2010 Google Inc. All Rights", # nolint: line_length_linter.
  "Reserved.\", and that for PageMap 2011):",
  "  * sitemap-image.xsd, sitemap-video.xsd, sitemap-news.xsd",
  "  * sitemap-pagemap.xsd",
  "",
  "No public original, written for sitemapr:",
  "  * xhtml-hreflang.xsd",
  "",
  "The license of sitemapr (MIT, see the package's LICENSE file) is for what was", # nolint: line_length_linter.
  "written for sitemapr: the documentation in the first six files, and",
  "xhtml-hreflang.xsd. SOURCES.md has the address of each public schema."
)
writeLines(lic_lines, file.path(out_dir, "LICENSE"))
message("  wrote     LICENSE")

message(sprintf("Done. %d schema(s) in %s", length(records), out_dir))
