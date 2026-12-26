# XSD schema validation, Layer C finding-producer (architecture.md §3, §6).
#
# Internal only. `validate_schema()` takes a parsed sitemap document and returns
# schema findings (`layer = "schema"`) in the docs/findings-contract.md shape.
# It is the C-layer half of the findings pipeline: it produces stable, scoped
# rows but does NOT assemble the final tibble. Specifically, the `mode` column,
# strict-only filtering, per-ruleset levels, de-duplication, and the
# final sort are all Layer F's job (SITE-ymzvnlpr); they are deliberately not
# done here. The rows emitted here carry: code, severity, layer, subject_type,
# subject_ref, message, evidence, and is_strict_only.
#
# Resolution and runtime profile generation live in R/schema-catalog.R and
# R/schema-profile.R. This module wires those to xml2::xml_validate() and maps
# the outcome to two stable codes:
#   * SCHEMA_INVALID — the document fails XSD validation; one finding per
#     libxml2 error, scoped (where possible) to the offending element and its
#     namespace, so a broken extension element in a mixed document is reported
#     against that extension rather than the whole document.
#   * SCHEMA_UNKNOWN_NAMESPACE — the document uses a namespace the catalog does
#     not recognize; one finding per unknown namespace and no validation against
#     it (architecture.md §6).
#
# XXE safety (architecture.md §6): the caller parses with `read_sitemap_xml()`,
# which uses xml2's default libxml2 options — `NOENT`/`DTDLOAD` are never set,
# so external entities are not expanded. libxml2 cannot XSD-validate a tree that
# still contains entity-reference nodes; that case is reported as a single clean
# SCHEMA_INVALID finding (never the raw internal parser message). No Java, no
# subprocess, no network: validation is pure libxml2 via xml2.

# Append a fragment to a subject_ref base, tolerating an absent base.
schema_ref_fragment <- function(base, fragment) {
  if (is.na(base) || !nzchar(base)) {
    return(fragment)
  }
  paste0(base, fragment)
}

# The distinct namespace URIs actually used by elements in `doc`. Declared
# namespaces are the candidate set (normally a handful); each is kept only if
# some element is in it, so an over-declared but unused namespace does not
# trigger a spurious SCHEMA_UNKNOWN_NAMESPACE. Bind each URI to a local XPath
# prefix so quotes in the URI never become part of the expression.
#
# One search per URI is fastest for a handful, but quadratic when every entry
# declares its own (#61). Past schema_max_ns_searches, one pass lists the
# namespace of every element whose parent is in another one: the topmost element
# of each used namespace is among those.
schema_max_ns_searches <- 20L

schema_document_namespaces <- function(doc) {
  declared <- unique(unname(xml2::xml_ns(doc)))
  declared <- declared[nzchar(declared)]
  # xml2 leaves out the mark, and unmarked text equals no other in a C session.
  Encoding(declared) <- "UTF-8"
  if (length(declared) == 0L) {
    return(character())
  }
  if (length(declared) > schema_max_ns_searches) {
    nodes <- xml2::xml_find_all(
      doc,
      "//*[namespace-uri()!=namespace-uri(..)]",
      ns = character()
    )
    used <- xml2::xml_find_chr(nodes, "namespace-uri(.)", ns = character())
    return(declared[declared %in% used])
  }
  used <- vapply(
    declared,
    function(uri) {
      node <- xml2::xml_find_first(doc, "//probe:*", ns = c(probe = uri))
      !inherits(node, "xml_missing")
    },
    logical(1L)
  )
  declared[used]
}

# One SCHEMA_UNKNOWN_NAMESPACE finding per unrecognized namespace. Severity is
# `warning`, not `error`: the sitemaps protocol is extensible, so a namespace
# absent from the catalog is content sitemapr could not validate (and that a
# search engine may simply ignore), not a conformance failure of the document.
# Matches sitemap-validator's PROTO_UNSUPPORTED_NAMESPACE
# (findings-contract.md).
schema_unknown_ns_findings <- function(namespaces, subject_ref) {
  build_findings(
    layer = "schema",
    code = "SCHEMA_UNKNOWN_NAMESPACE",
    severity = "warning",
    subject_type = "document",
    subject_ref = subject_ref,
    message = sprintf(
      paste0(
        "Namespace '%s' is not recognized by the schema catalog; the ",
        "document was not validated against it."
      ),
      namespaces
    ),
    excerpt = namespaces
  )
}

# The level of a schema error about the VALUE of a core tag that is only a hint:
# the general level of that tag's own protocol code (findings-contract.md
# "Severity levels", rule 4). A ruleset with another level for the tag also has
# one for its schema finding, in findings_severity_overrides(). Any other schema
# error, a tag in the wrong order or given twice included, is a "warning".
schema_value_severity <- c(
  lastmod = "warning",
  changefreq = "info",
  priority = "info"
)

# Map libxml2 validation error strings to SCHEMA_INVALID findings, each scoped
# to the offending element and its namespace when the message names one (libxml2
# prefixes structural and datatype errors with `Element '{ns}local'`).
#
# xml2 passes on only the text of an error, so that is what tells a bad value
# from bad structure. Only the first character after the prefix is read: a
# datatype error goes on with the quoted value or a `[facet ...]`, a structural
# one with a sentence. Nothing the document contains comes before it.
schema_error_findings <- function(errors, subject_ref) {
  pattern <- "^Element '\\{([^}]*)\\}([^']*)'"
  # libxml2 cuts a long value where a character may not end.
  errors <- escape_invalid(errors)
  match <- regmatches(errors, regexec(pattern, errors))
  named <- lengths(match) == 3L
  field <- function(i) {
    vapply(match, function(m) if (length(m) == 3L) m[[i]] else "", "")
  }
  el_ns <- field(2L)
  el_local <- field(3L)
  namespaces <- unique(el_ns)
  labels <- vapply(namespaces, schema_namespace_label, character(1L))
  value <- el_ns == schema_core_namespace &
    el_local %in% names(schema_value_severity) &
    grepl(paste0(pattern, ": ['[]"), errors)
  severity <- rep("warning", length(errors))
  severity[value] <- schema_value_severity[el_local[value]]
  build_findings(
    layer = "schema",
    code = "SCHEMA_INVALID",
    severity = severity,
    subject_type = ifelse(named, "field", "document"),
    subject_ref = ifelse(
      named,
      schema_ref_fragment(
        subject_ref,
        paste0("#field:", ref_encode_payload(el_local))
      ),
      subject_ref
    ),
    message = ifelse(
      named,
      sprintf(
        "%s <%s> in the %s namespace scope failed XSD schema validation.",
        ifelse(value, "The value of element", "Element"),
        el_local,
        labels[match(el_ns, namespaces)]
      ),
      "The document failed XSD schema validation."
    ),
    excerpt = ifelse(named, sprintf("{%s}%s", el_ns, el_local), NA_character_)
  )
}

# Map a non-empty libxml2 error set to SCHEMA_INVALID findings. A tree that
# still holds entity-reference nodes (XXE-safe, never expanded) cannot be walked
# by the XSD validator; report that as one clean finding rather than leaking the
# internal parser message.
schema_invalid_findings <- function(errors, subject_ref) {
  errors <- errors[!is.na(errors) & nzchar(errors)]
  if (any(grepl("entity reference", errors, fixed = TRUE))) {
    return(build_findings(
      layer = "schema",
      code = "SCHEMA_INVALID",
      severity = "warning",
      subject_type = "document",
      subject_ref = subject_ref,
      message = paste0(
        "The document contains XML entity references, which are not expanded ",
        "for safety (XXE protection), so it cannot be schema-validated as-is."
      )
    ))
  }
  if (length(errors) == 0L) {
    # xml_validate reported invalid but surfaced no message; emit one row so the
    # failure is never silently dropped.
    errors <- ""
  }
  schema_error_findings(errors, subject_ref)
}

#' Validate a parsed sitemap document against its XSD profile
#'
#' Layer C finding-producer: resolves the document's schema profile (generating
#' a runtime mixed-namespace wrapper when needed), runs `xml2::xml_validate()`,
#' and maps the outcome to schema findings. Produces no rows for a valid
#' document. Does not assemble the final findings contract (no `mode`, no
#' filtering/dedup/sort — those are Layer F).
#'
#' @param doc A parsed `xml2` document (parse it with the XXE-safe
#'   `read_sitemap_xml()`; external entities are never expanded).
#' @param subject_ref Stable reference for the document (its URL), used as
#'   the base of each finding's `subject_ref`. `NA` yields fragment-only refs.
#' @param schemas_dir,cache,dir Forwarded to `schema_profile()` (bundled-schema
#'   directory, the runtime-wrapper cache, and the wrapper output directory).
#' @return A schema-findings tibble (zero rows when the document is valid).
#' @keywords internal
#' @noRd
validate_schema <- function(
  doc,
  subject_ref = NA_character_,
  schemas_dir = schema_dir(),
  cache = schema_profile_cache,
  dir = tempdir()
) {
  root_kind <- schema_root_kind(xml2::xml_name(xml2::xml_root(doc)))
  if (is.na(root_kind)) {
    # An unsupported root is rejected by the parse layer as a classed condition;
    # it is not a schema finding.
    return(empty_findings())
  }

  namespaces <- schema_document_namespaces(doc)
  profile <- schema_profile(
    root_kind,
    namespaces,
    schemas_dir = schemas_dir,
    cache = cache,
    dir = dir
  )

  if (identical(profile$kind, "unknown-namespace")) {
    return(schema_unknown_ns_findings(
      profile$unknown_namespaces,
      subject_ref
    ))
  }

  schema <- xml2::read_xml(profile$schema_path)
  result <- xml2::xml_validate(doc, schema)
  if (isTRUE(as.logical(result))) {
    return(empty_findings())
  }

  schema_invalid_findings(attr(result, "errors"), subject_ref)
}
