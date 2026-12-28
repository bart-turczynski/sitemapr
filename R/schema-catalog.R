# Schema profile catalog (Layer C; architecture.md §6).
#
# Pure logic and lookups only — NO XML parsing or validation happens here.
# This file answers one question: given a document's root kind (urlset vs
# sitemapindex) and the set of XML namespaces it uses, which XSD profile should
# Layer C validate it against?
#
# The bundled schemas live in `inst/schemas/` (read-only after install). The
# core Sitemap Protocol 0.9 namespace is special: it maps to `sitemap.xsd` for a
# `urlset` root and `siteindex.xsd` for a `sitemapindex` root. Every other
# (extension) namespace maps 1:1 to a bundled schema file.
#
# Resolution is canonical-schemas-plus-runtime-composition:
#   1. core-only docs validate directly against the bundled core schema;
#   2. mixed-namespace docs return a "runtime" decision, leaving wrapper
#      generation to R/schema-profile.R;
#   3. a namespace the catalog does not recognize yields an
#      "unknown-namespace" decision (mapped to SCHEMA_UNKNOWN_NAMESPACE in
#      Layer C, never a generated import).
#
# We deliberately do NOT pre-compute every namespace combination: the extension
# set yields 2^5 subsets per root kind, almost all unseen in the wild, each of
# which would need its own bundled artifact, provenance, and license review.
# Composing the handful of combinations a document actually uses at runtime is
# trivially cheap and keeps the shipped schema surface to one canonical file per
# namespace.

# The core Sitemap Protocol 0.9 namespace, shared by `urlset` and
# `sitemapindex` roots. Always implied by a sitemap document's root element.
schema_core_namespace <- "http://www.sitemaps.org/schemas/sitemap/0.9"

# Extension namespace URI -> bundled schema file. The core namespace is handled
# separately (it maps to one of two files depending on the root kind).
schema_extension_catalog <- function() {
  c(
    "http://www.google.com/schemas/sitemap-image/1.1" = "sitemap-image.xsd",
    "http://www.google.com/schemas/sitemap-video/1.1" = "sitemap-video.xsd",
    "http://www.google.com/schemas/sitemap-news/0.9" = "sitemap-news.xsd",
    "http://www.google.com/schemas/sitemap-pagemap/1.0" = "sitemap-pagemap.xsd",
    "http://www.w3.org/1999/xhtml" = "xhtml-hreflang.xsd"
  )
}

# Absolute path to the installed (or, under devtools, the source) schema dir.
# "" when the package is not installed and not loaded from source.
schema_dir <- function() {
  system.file("schemas", package = "sitemapr")
}

# Short human label for a namespace URI ("core", "image", ...), used to name the
# scope of a schema finding (e.g. an invalid element in the video extension).
# Falls back to the raw URI for a namespace with no registered label.
schema_namespace_label <- function(ns) {
  labels <- c(
    "http://www.sitemaps.org/schemas/sitemap/0.9" = "core",
    "http://www.google.com/schemas/sitemap-image/1.1" = "image",
    "http://www.google.com/schemas/sitemap-video/1.1" = "video",
    "http://www.google.com/schemas/sitemap-news/0.9" = "news",
    "http://www.google.com/schemas/sitemap-pagemap/1.0" = "pagemap",
    "http://www.w3.org/1999/xhtml" = "hreflang"
  )
  out <- unname(labels[ns])
  ifelse(is.na(out), ns, out)
}

# The bundled core schema file for a root kind: sitemap.xsd for urlset,
# siteindex.xsd for sitemapindex, NA for any other (unsupported) root.
schema_core_file <- function(root_kind) {
  switch(
    root_kind,
    urlset = "sitemap.xsd",
    sitemapindex = "siteindex.xsd",
    NA_character_
  )
}

# Map a root element's local name to a supported root kind, or NA for any other
# element. Pure name lookup; the caller supplies the local name (a urlset/
# sitemapindex with any namespace prefix resolves to the same local name).
schema_root_kind <- function(root_local_name) {
  if (identical(root_local_name, "urlset")) {
    "urlset"
  } else if (identical(root_local_name, "sitemapindex")) {
    "sitemapindex"
  } else {
    NA_character_
  }
}

# Normalize a namespace set: drop empty/NA, de-duplicate, sort.
schema_sorted_namespace_set <- function(namespaces) {
  ns <- namespaces[!is.na(namespaces) & nzchar(namespaces)]
  sort(unique(ns))
}

#' Resolve the Layer C schema profile for a document
#'
#' Pure decision logic: given the document's root kind and the set of XML
#' namespaces it uses, decide which XSD profile validates it. No XML is parsed
#' or validated here; the returned `kind` tells Layer C how to obtain the schema
#' document.
#'
#' @param root_kind `"urlset"` or `"sitemapindex"` (see `schema_root_kind()`).
#' @param namespaces Character vector of namespace URIs present in the document
#'   (may include the core namespace; order and duplicates do not matter).
#' @param schemas_dir Directory holding the bundled schemas. Defaults to the
#'   installed `inst/schemas`.
#' @return A list describing the resolution:
#'   * `kind` — one of `"bundled"` (validate against the single bundled core
#'     schema), `"runtime"` (a wrapper must be generated), or
#'     `"unknown-namespace"` (an unrecognized namespace is present).
#'   * `root_kind`, `namespaces` — the (sorted) inputs echoed back.
#'   * `schema_path` — absolute path to the validating schema for `"bundled"`;
#'     `NA` for `"runtime"`/`"unknown-namespace"`.
#'   * `imports` — named character vector (namespace -> file name in
#'     `schemas_dir`) of every schema a runtime wrapper must `xsd:import`; empty
#'     for core-only.
#'   * `unknown_namespaces` — namespaces not in the catalog (only for
#'     `"unknown-namespace"`).
#' @keywords internal
#' @noRd
schema_base_profile <- function(root_kind, namespaces) {
  list(
    root_kind = root_kind,
    namespaces = namespaces,
    schema_path = NA_character_,
    imports = character(),
    unknown_namespaces = character()
  )
}

schema_runtime_profile <- function(base, catalog, extension_ns) {
  imports <- c(schema_core_file(base$root_kind), catalog[extension_ns])
  names(imports) <- c(schema_core_namespace, extension_ns)
  utils::modifyList(
    base,
    list(
      kind = "runtime",
      imports = imports
    )
  )
}

schema_resolve_profile <- function(
  root_kind,
  namespaces,
  schemas_dir = schema_dir()
) {
  ns <- schema_sorted_namespace_set(namespaces)
  base <- schema_base_profile(root_kind, ns)

  extension_ns <- setdiff(ns, schema_core_namespace)
  catalog <- schema_extension_catalog()
  unknown <- setdiff(extension_ns, names(catalog))
  if (length(unknown) > 0L) {
    return(utils::modifyList(
      base,
      list(
        kind = "unknown-namespace",
        unknown_namespaces = unknown
      )
    ))
  }

  core_path <- file.path(schemas_dir, schema_core_file(root_kind))

  # Core-only: the bundled core schema validates the document directly.
  if (length(extension_ns) == 0L) {
    return(utils::modifyList(
      base,
      list(
        kind = "bundled",
        schema_path = core_path
      )
    ))
  }

  # Mixed namespaces: a wrapper must import the core schema and each extension
  # schema, generated at runtime (R/schema-profile.R).
  schema_runtime_profile(base, catalog, extension_ns)
}
