# Runtime mixed-namespace profile generation (Layer C; architecture.md §6).
#
# Builds on the pure-logic resolver in R/schema-catalog.R. When a document mixes
# the core namespace with one or more extension namespaces and no pre-composed
# profile is bundled, Layer C cannot validate it against a single bundled file:
# the core schema admits foreign elements only through a strict `##other`
# wildcard, which libxml2 can resolve only if the extension schemas are loaded
# alongside it.
#
# So a small wrapper XSD `xsd:import`s the core schema and each required
# extension schema. It names them by their FILE NAMES alone, and libxml2 loads
# them with the schema folder as the working directory. A location with the
# path of the library in it would have to be a URI, and which form of one opens
# a folder with a space, an accent or a "%" differs from one libxml2 to the
# next (#157).

# The wrapper: a schema without a target namespace that imports each
# (namespace -> file name) pair in `imports`. Both come from the catalog, so
# there is nothing to escape.
schema_wrapper_xsd <- function(imports) {
  paste(
    c(
      "<xsd:schema xmlns:xsd=\"http://www.w3.org/2001/XMLSchema\">",
      sprintf(
        "  <xsd:import namespace=\"%s\" schemaLocation=\"%s\"/>",
        names(imports),
        imports
      ),
      "</xsd:schema>"
    ),
    collapse = "\n"
  )
}

# The errors of `doc` against `profile` (schema_resolve_profile()), or NULL for
# a valid document.
schema_errors <- function(doc, profile, schemas_dir) {
  if (identical(profile$kind, "bundled")) {
    schema <- xml2::read_xml(profile$schema_path)
    result <- xml2::xml_validate(doc, schema)
  } else {
    schema <- xml2::read_xml(schema_wrapper_xsd(profile$imports))
    result <- validate_with_imports(doc, schema, schemas_dir)
  }
  if (isTRUE(as.logical(result))) {
    return(NULL)
  }
  errors <- as.character(attr(result, "errors"))
  check_schemas_loaded(errors, schemas_dir)
  errors
}

# libxml2 reads the files that a wrapper imports when it validates. For one that
# is missing or damaged, its versions differ: they warn, stop, or put an error
# into the result, which check_schemas_loaded() finds. A fault of the document
# is in the result alone.
validate_with_imports <- function(doc, schema, schemas_dir) {
  catch_error(
    suppressWarnings(in_folder(schemas_dir, xml2::xml_validate(doc, schema))),
    function(cnd) abort_unloaded_schemas(schemas_dir, cnd)
  )
}

# The value of `expr`, worked out with `dir` as the working directory. A session
# whose own folder was deleted has none to go back to.
in_folder <- function(dir, expr) {
  old <- setwd(dir) # nolint: setwd_linter.
  on.exit(setwd(if (is.null(old)) tempdir() else old)) # nolint: setwd_linter.
  expr
}

# An error about an element of the schema language is about our files, never
# about the sitemap: a sitemap with such an element has a namespace that the
# catalog doesn't know, and isn't validated. The imports are skipped then, and
# each error about the sitemap that follows would be false.
check_schemas_loaded <- function(errors, schemas_dir) {
  ours <- startsWith(errors, "Element '{http://www.w3.org/2001/XMLSchema}")
  if (any(ours)) {
    abort_unloaded_schemas(schemas_dir)
  }
}

abort_unloaded_schemas <- function(schemas_dir, cnd = NULL) {
  abort(
    c(
      sprintf("The schema files in '%s' could not be loaded.", schemas_dir),
      i = "Installing sitemapr again may help."
    ),
    parent = cnd
  )
}
