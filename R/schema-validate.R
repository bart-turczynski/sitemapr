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
        "Namespace '%s' is not recognized by the schema catalog, so the ",
        "document was not validated against any schema."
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

# How libxml2 begins the sentence that says what is wrong, and what a finding
# says for it, in words of our own. The words quote nothing: libxml2's sentence
# can hold a value of the document. The first start that fits counts, so
# a longer one goes before a shorter one.
schema_error_words <- c(
  "This element is not expected" = paste(
    "it is not allowed at this place. Check the order of the tags, whether",
    "this one is repeated or unknown, and whether a required one is missing",
    "before it."
  ),
  "Missing child element(s)" = "a required tag is missing in it.",
  "No matching global declaration" = paste(
    "the root element is not in the sitemap namespace (xmlns)."
  ),
  "No matching global element declaration" = "the schema knows no such tag.",
  "Character content is not allowed, because the content type is empty" = paste(
    "it holds text or a line break, but must be empty."
  ),
  "Element content is not allowed, because the content type is empty" = paste(
    "it holds tags, but must be empty."
  ),
  "Character content" = "it holds text outside its tags.",
  "Element content is not allowed" = "it holds tags where only text may be.",
  "[facet 'maxLength']" = "the value is longer than the schema allows.",
  "[facet 'minLength']" = "the value is shorter than the schema allows.",
  "[facet 'enumeration']" = "the value is not one of those the schema lists.",
  "[facet 'pattern']" = "the value does not have the form the schema wants.",
  "[facet 'maxInclusive']" = "the value is higher than the schema allows.",
  "[facet 'minInclusive']" = "the value is lower than the schema allows.",
  "'" = "the schema does not allow this value."
)

# The two containers hold one kind of tag, so what is missing has a name.
schema_error_empty <- c(
  urlset = "it has no <url>.",
  sitemapindex = "it has no <sitemap>."
)

# What libxml2 writes before that sentence. No tag name can hold a quote.
# The namespace of an attribute can, and then the words after it are unknown.
schema_error_prefix <- "^Element '([{][^}]*[}])?[^']*'(, attribute '[^']*')?: "

# How libxml2 begins the sentence about a value that is empty.
schema_error_no_text <- paste0(
  "^('' is not a valid value of |\\[facet '[A-Za-z]+'\\] The value ",
  "('' is not (an element of the set|accepted by the pattern)|",
  "has a length of '0'))"
)

# The reason of each libxml2 error, for the element `el_local` in the namespace
# `el_ns` ("" where the error names none); "" for wording that is not known.
# Only the start of the sentence counts, since a value further on can hold any
# of these phrases.
schema_error_reasons <- function(errors, el_ns, el_local) {
  prefixed <- grepl(schema_error_prefix, errors)
  said <- ifelse(prefixed, sub(schema_error_prefix, "", errors), "")
  out <- rep("", length(errors))
  for (start in names(schema_error_words)) {
    out[!nzchar(out) & startsWith(said, start)] <- schema_error_words[[start]]
  }
  core <- el_ns == schema_core_namespace
  empty <- core &
    startsWith(said, "Missing child") &
    el_local %in% names(schema_error_empty)
  out[empty] <- schema_error_empty[el_local[empty]]
  bare <- prefixed & !nzchar(el_ns) & startsWith(said, "This element")
  out[bare] <- "it has a tag without a namespace."
  out[core & el_local == "lastmod" & schema_value_is_date(said)] <- paste(
    "the date is valid in the W3C format, but the official schema wants a full",
    "date, and seconds with a time."
  )
  out[grepl(schema_error_no_text, said)] <- "the value is empty."
  attribute <- grepl("^Element '[^']*', attribute '", errors) |
    startsWith(said, "The attribute ")
  out[
    attribute
  ] <- "an attribute of it is missing, not allowed or has a bad value."
  out
}

# Whether libxml2 refuses a value for being a date in one of the W3C forms that
# the schema does not take: without a day, or a time without seconds. libxml2
# words every refusal alike.
schema_value_is_date <- function(said) {
  pattern <- paste0(
    "(?s)^'\\s*([0-9]{4}(-[0-9]{2})?|",
    "[0-9-]{10}T[0-9]{2}:[0-9]{2}(Z|[+-][0-9:]+))",
    "\\s*' is not a valid value of .*$"
  )
  hit <- grepl(pattern, said, perl = TRUE)
  hit[hit] <- !is.na(parse_lastmod(sub(pattern, "\\1", said[hit], perl = TRUE)))
  hit
}

# Map libxml2 validation error strings to SCHEMA_INVALID findings, each scoped
# to the offending element and its namespace when the message names one (libxml2
# prefixes structural and datatype errors with `Element '{ns}local'`).
#
# xml2 passes on only the text of an error, so that is what gives the reason
# (schema_error_reasons()) and tells a bad value from bad structure. For the
# latter only the first character after the prefix is read: a datatype error
# goes on with the quoted value or a `[facet ...]`, a structural one with a
# sentence. Nothing the document contains comes before it.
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
  reasons <- schema_error_reasons(errors, el_ns, el_local)
  reasons <- ifelse(nzchar(reasons), paste0(": ", reasons), ".")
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
        "%s <%s> in the %s namespace scope failed XSD schema validation%s",
        ifelse(value, "The value of element", "Element"),
        el_local,
        labels[match(el_ns, namespaces)],
        reasons
      ),
      paste0("The document failed XSD schema validation", reasons)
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
  # An error about a tag can quote these words from the document.
  about_document <- !startsWith(errors, "Element '")
  if (any(grepl("entity reference", errors[about_document], fixed = TRUE))) {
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

# What the schema check did with a document, from its `findings`: "checked",
# or the code of the one that kept it from any schema. NULL without a check.
schema_outcome <- function(findings) {
  if (is.null(findings)) {
    return(NULL)
  }
  unknown <- "SCHEMA_UNKNOWN_NAMESPACE"
  if (unknown %in% findings$code) unknown else "checked"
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
#' @param schemas_dir The folder with the bundled schemas.
#' @return A schema-findings tibble (zero rows when the document is valid).
#' @keywords internal
#' @noRd
validate_schema <- function(
  doc,
  subject_ref = NA_character_,
  schemas_dir = schema_dir()
) {
  root_kind <- schema_root_kind(xml2::xml_name(xml2::xml_root(doc)))
  if (is.na(root_kind)) {
    # An unsupported root is rejected by the parse layer as a classed condition;
    # it is not a schema finding.
    return(empty_findings())
  }

  namespaces <- schema_document_namespaces(doc)
  profile <- schema_resolve_profile(root_kind, namespaces, schemas_dir)

  if (identical(profile$kind, "unknown-namespace")) {
    return(schema_unknown_ns_findings(
      profile$unknown_namespaces,
      subject_ref
    ))
  }

  errors <- schema_errors(doc, profile, schemas_dir)
  if (is.null(errors)) {
    return(empty_findings())
  }
  schema_invalid_findings(errors, subject_ref)
}
