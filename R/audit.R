# sitemap_audit: a first-class result container (SITE-dfwrwbeg).
#
# A `sitemap_audit` bundles the tidy shapes the package already produces into
# one object with stable, named components:
#   - urls     : the `read_sitemap()` tidy row tibble (architecture.md §7).
#   - findings : the `validate_sitemap()` findings contract (Layer F).
#   - sources  : the per-source fetch-metadata records (`read_sitemap()`'s
#                `sources` attribute).
#   - problems : the non-fatal parse `problems` companion table
#                (`read_sitemap()`'s `problems` attribute).
#   - tree     : the `discover_sitemaps()` discovery/index structure.
#
# The container does NOT redefine any of those shapes: component VALUES are the
# existing tibbles/frames, and the column contract is derived from the same
# empty-shape constructors the producers use, so the container can never drift.
# This slice only ADDS the container plus accessors; it does not change the
# return contract of read_sitemap()/validate_sitemap()/report_sitemap(), and it
# does not itself run the pipeline that produces the pieces (SITE-zkjoglmx).
#
# Empty vs partial behavior. Every component always exists. `sitemap_audit()`
# with no arguments yields a fully EMPTY-but-valid audit (five zero-row
# schema tibbles). A PARTIAL audit is one where some components are supplied and
# the rest fall back to their empty schema — e.g. urls read but not yet
# validated (findings empty), or findings computed without a discovery tree
# (tree empty). Validation checks column contracts, never row counts, so a
# partial audit is a first-class valid object.

# The five component names, in their canonical display/storage order.
audit_component_names <- function() {
  c("urls", "findings", "sources", "problems", "tree")
}

# The expected column contract for each component, taken from the existing
# empty-shape constructors so the container is defined in terms of — never a
# copy of — the shapes the package already produces.
audit_component_columns <- function(name) {
  switch(
    name,
    urls = names(empty_sitemap_rows()),
    findings = names(empty_findings_contract()),
    sources = names(empty_source_metadata()),
    problems = names(empty_problems()),
    tree = names(empty_sitemap_tree())
  )
}

# The zero-row schema for a missing component (the empty/partial fallback).
audit_empty_component <- function(name) {
  switch(
    name,
    urls = project_typed_rows(empty_sitemap_rows()),
    findings = empty_findings_contract(),
    sources = empty_source_metadata(),
    problems = empty_problems(),
    tree = empty_sitemap_tree()
  )
}

# Guard: every public accessor / method takes a `sitemap_audit`.
audit_check_class <- function(x) {
  if (!inherits(x, "sitemap_audit")) {
    abort(
      "`x` must be a `sitemap_audit` object.",
      class = "sitemapr_bad_input"
    )
  }
  invisible(x)
}

#' Low-level `sitemap_audit` constructor
#'
#' Assembles the five already-built components into the classed list without
#' validation. Callers should use [sitemap_audit()], which fills empty
#' components and validates the shapes.
#'
#' @param urls,findings,sources,problems,tree The component tibbles/frames.
#' @return A bare `sitemap_audit` object.
#' @keywords internal
#' @noRd
new_sitemap_audit <- function(urls, findings, sources, problems, tree) {
  structure(
    list(
      urls = urls,
      findings = findings,
      sources = sources,
      problems = problems,
      tree = tree
    ),
    class = "sitemap_audit"
  )
}

# Validate one component: present, a data frame, and carrying (at least) the
# contract columns. Row count is never checked (empty is valid).
audit_validate_component <- function(comp, name) {
  if (!is.data.frame(comp)) {
    abort(
      sprintf("audit component `%s` must be a data frame.", name),
      class = "sitemapr_bad_input"
    )
  }
  missing <- setdiff(audit_component_columns(name), names(comp))
  if (length(missing) > 0L) {
    abort(
      sprintf(
        "audit component `%s` is missing columns: %s.",
        name,
        toString(missing)
      ),
      class = "sitemapr_bad_input"
    )
  }
  invisible(comp)
}

#' Validate a `sitemap_audit` object
#'
#' Checks that every component is present and carries its documented column
#' contract. Empty (zero-row) and partial audits are valid; only shape
#' violations abort.
#'
#' @param x A `sitemap_audit` object.
#' @return `x`, invisibly, if valid; otherwise a classed error is raised.
#' @keywords internal
#' @noRd
validate_sitemap_audit <- function(x) {
  audit_check_class(x)
  for (name in audit_component_names()) {
    audit_validate_component(x[[name]], name)
  }
  invisible(x)
}

# Resolve a supplied-or-NULL component to a validated component tibble.
audit_resolve_component <- function(value, name) {
  if (is.null(value)) {
    return(audit_empty_component(name))
  }
  value
}

#' Assemble a sitemap audit result container
#'
#' Bundles precomputed sitemapr outputs into a single validated `sitemap_audit`
#' object with stable, named components. It performs no fetching, parsing, or
#' validation of its own: it *assembles* shapes the package already produces
#' (see [read_sitemap()], [validate_sitemap()], and [discover_sitemaps()]) into
#' one first-class result and validates their column contracts.
#'
#' Because a [read_sitemap()] result already carries its per-source metadata and
#' non-fatal parse problems as the `sources` and `problems` attributes, those
#' two components are pulled from `urls` when not passed explicitly, and then
#' promoted to first-class components (the stored `urls` component is the plain
#' tidy tibble, without those attributes). Any component left `NULL` defaults to
#' its empty (zero-row) schema, so `sitemap_audit()` with no arguments is a
#' valid empty audit and any subset of components yields a valid partial audit.
#'
#' `print()` and `summary()` give the number of URLs of a streamed audit too,
#' and count the findings that the limit per code left out of the table. A zero
#' that nothing proves is not known, `NA` in `summary()`: that of findings when
#' no check is on record, and that of URLs when no sitemap was read, or not all.
#' Only the checks of the same run prove it, so `urls` without the `findings` of
#' its run give no zero.
#'
#' @param urls A [read_sitemap()] tidy row tibble (optionally carrying the
#'   `sources`/`problems` attributes). Defaults to the empty row schema.
#' @param findings A [validate_sitemap()] findings tibble. Defaults to the empty
#'   findings contract.
#' @param sources The per-source fetch-metadata records. Defaults to the
#'   `sources` attribute of `urls` when present, otherwise the empty schema.
#' @param problems The non-fatal parse `problems` companion table. Defaults to
#'   the `problems` attribute of `urls` when present, else the empty schema.
#' @param tree A [discover_sitemaps()] discovery/index structure. Defaults to
#'   the empty tree schema.
#' @return A validated `sitemap_audit` object: a classed list with the
#'   components `urls`, `findings`, `sources`, `problems`, and `tree`. Access
#'   them with [audit_urls()], [audit_findings()], [audit_sources()],
#'   [audit_problems()], and [audit_tree()].
#' @seealso [read_sitemap()], [validate_sitemap()], and [discover_sitemaps()]
#'   for the component producers.
#' @export
#' @examples
#' xml <- paste0(
#'   '<urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">',
#'   '<url><loc>https://example.com/</loc>',
#'   '<lastmod>2024-01-01</lastmod></url>',
#'   '<url><loc>https://example.com/about</loc></url>',
#'   '</urlset>'
#' )
#' path <- tempfile(fileext = ".xml")
#' writeLines(xml, path)
#'
#' # Assemble precomputed read + validate results into one container.
#' audit <- sitemap_audit(
#'   urls = read_sitemap(path),
#'   findings = validate_sitemap(path, mode = "non-strict")
#' )
#' audit
#' summary(audit)
#'
#' # An empty audit is valid (all components are zero-row schemas).
#' sitemap_audit()
sitemap_audit <- function(
  urls = NULL,
  findings = NULL,
  sources = NULL,
  problems = NULL,
  tree = NULL
) {
  if (is.null(sources) && !is.null(urls)) {
    sources <- attr(urls, "sources")
  }
  if (is.null(problems) && !is.null(urls)) {
    problems <- attr(urls, "problems")
  }

  urls <- audit_resolve_component(urls, "urls")
  # The promoted attributes now live in first-class components; drop them from
  # the stored `urls` so each component is the canonical single source of truth.
  attr(urls, "sources") <- NULL
  attr(urls, "problems") <- NULL

  audit <- new_sitemap_audit(
    urls = urls,
    findings = audit_resolve_component(findings, "findings"),
    sources = audit_resolve_component(sources, "sources"),
    problems = audit_resolve_component(problems, "problems"),
    tree = audit_resolve_component(tree, "tree")
  )
  validate_sitemap_audit(audit)
  audit
}

#' Access the components of a sitemap audit
#'
#' Component accessors for a [sitemap_audit()] object. Each returns the stable
#' tidy shape the package already produces: `audit_urls()` the [read_sitemap()]
#' row tibble, `audit_findings()` the [validate_sitemap()] findings contract,
#' `audit_sources()` the per-source fetch-metadata records, `audit_problems()`
#' the non-fatal parse `problems` table, and `audit_tree()` the
#' [discover_sitemaps()] discovery/index structure.
#'
#' An audit made with engine rules ([audit_sitemap()] with `checks`) has one row
#' per problem, and names the rules in the column `rulesets`.
#' `audit_findings(x, ruleset = "google")` returns all that one engine makes of
#' the sitemap, as [validate_sitemap_ruleset()] does, with the source of each
#' rule (`provenance`).
#'
#' @param x A `sitemap_audit` object, as from [sitemap_audit()].
#' @param ruleset `NULL` (the default) for the findings of the whole audit, or
#'   one of [sitemap_rulesets()] for those under its rules. Rules that the audit
#'   did not check are an error.
#' @return The requested component: a tibble or data frame with the documented
#'   columns (zero rows for an empty component).
#' @name audit_accessors
#' @examples
#' xml <- paste0(
#'   '<urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">',
#'   '<url><loc>https://example.com/</loc></url></urlset>'
#' )
#' path <- tempfile(fileext = ".xml")
#' writeLines(xml, path)
#' audit <- sitemap_audit(urls = read_sitemap(path))
#'
#' audit_urls(audit)
#' audit_findings(audit)
#' audit_sources(audit)
#' audit_problems(audit)
#' audit_tree(audit)
#'
#' # What Yandex makes of the sitemap.
#' audit <- audit_sitemap(path, checks = "yandex")
#' audit_findings(audit, ruleset = "yandex")
NULL

#' @rdname audit_accessors
#' @export
audit_urls <- function(x) {
  audit_check_class(x)
  x$urls
}

#' @rdname audit_accessors
#' @export
audit_findings <- function(x, ruleset = NULL) {
  audit_check_class(x)
  if (is.null(ruleset)) {
    return(x$findings)
  }
  audit_check_ruleset(x, ruleset)
  audit_view(x, ruleset)
}

#' @rdname audit_accessors
#' @export
audit_sources <- function(x) {
  audit_check_class(x)
  x$sources
}

#' @rdname audit_accessors
#' @export
audit_problems <- function(x) {
  audit_check_class(x)
  x$problems
}

#' @rdname audit_accessors
#' @export
audit_tree <- function(x) {
  audit_check_class(x)
  x$tree
}

#' The sources and the problems of a sitemap result
#'
#' `sitemap_problems()` returns what went wrong on the way without ending the
#' call: a sitemap of an index that could not be read, or a line of a text that
#' is no address. `sitemap_sources()` returns one row for each sitemap that was
#' read, with what its request gave.
#'
#' @param x The result of [read_sitemap()] or [read_sitemaps()], or an audit
#'   ([audit_sitemap()], [sitemap_audit()]). `sitemap_problems()` also takes the
#'   result of [discover_sitemaps()] and of [probe_url()].
#' @return A tibble, with no rows where there is nothing to say.
#'
#'   `sitemap_problems()` has the text columns `severity`, `category`,
#'   `subject_ref` (what it is about), `message`, and `reason_code` (why a
#'   request was refused, `NA` for any other problem).
#'
#'   `sitemap_sources()` has the columns `requested_url`, `final_url` (where the
#'   redirects led), `status` (the HTTP status), `redirect_chain` (a list of the
#'   addresses on the way), `content_type`, `charset`, `bytes`, `timing` (in
#'   seconds), `error_class` and `format`.
#'
#'   Any other `x` is an error of class `sitemapr_bad_input`. The findings of a
#'   check and the result of [audit_urls()] have neither table.
#' @seealso [audit_sources()] and [audit_problems()], which give the same tables
#'   of an audit.
#' @name sitemap_problems
#' @examples
#' xml <- paste0(
#'   '<urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">',
#'   '<url><loc>https://example.com/</loc></url><url/></urlset>'
#' )
#' path <- tempfile(fileext = ".xml")
#' writeLines(xml, path)
#' urls <- read_sitemap(path)
#'
#' sitemap_problems(urls)
#' sitemap_sources(urls)
#'
#' # The same for an audit.
#' sitemap_problems(audit_sitemap(path))
NULL

#' @rdname sitemap_problems
#' @export
sitemap_problems <- function(x) {
  if (inherits(x, c("sitemap_audit", "sitemapr_probe"))) {
    return(as_companion(x$problems))
  }
  companion_table(x, "problems", empty_problems())
}

#' @rdname sitemap_problems
#' @export
sitemap_sources <- function(x) {
  if (inherits(x, "sitemap_audit")) {
    return(as_companion(x$sources))
  }
  companion_table(x, "sources", empty_source_metadata())
}

# As a tibble. sitemap_audit() takes a table with other columns too, whatever
# their names.
as_companion <- function(table) {
  tibble::as_tibble(table, .name_repair = "minimal")
}

# The table that a read or a tree has as the attribute `name`. `empty` has its
# columns: other packages use the names of these attributes too, such as readr.
companion_table <- function(x, name, empty) {
  table <- if (is.data.frame(x)) attr(x, name, exact = TRUE)
  if (!is.data.frame(table) || !identical(names(table), names(empty))) {
    makers <- if (name == "problems") {
      "read_sitemap(), audit_sitemap(), discover_sitemaps() or probe_url()"
    } else {
      "read_sitemap() or audit_sitemap()"
    }
    abort(
      sprintf("`x` has no %s. It must be the result of %s.", name, makers),
      class = "sitemapr_bad_input"
    )
  }
  as_companion(table)
}

#' @export
print.sitemap_audit <- function(x, ...) {
  unread <- sitemaps_unread(x$findings, x$sources, x$problems)
  cat("<sitemap_audit>\n")
  cat(sprintf("  urls:     %s\n", audit_urls_text(x)))
  cat(sprintf("  findings: %s\n", audit_findings_text(x$findings)))
  cat(sprintf("  sources:  %d\n", nrow(x$sources)))
  if (nrow(unread) > 0L) {
    cat(sprintf(
      "  not read: %d %s\n",
      nrow(unread),
      if (nrow(unread) == 1L) "sitemap" else "sitemaps"
    ))
  }
  cat(sprintf("  problems: %d\n", nrow(x$problems)))
  cat(sprintf("  tree:     %d nodes\n", nrow(x$tree)))
  audit_print_checks(x$findings)
  invisible(x)
}

audit_urls_text <- function(x) {
  n <- urls_known_total(x$urls, x$findings)
  if (is.na(n)) {
    return("not known")
  }
  streamed <- urls_streamed(x$urls) && n > 0L
  paste0(number_text(n), if (streamed) " (streamed, not kept)")
}

audit_findings_text <- function(findings) {
  counts <- findings_known_counts(findings)
  if (anyNA(counts)) {
    return(sprintf("not known: %s", findings_gap(findings)))
  }
  total <- sum(counts)
  sprintf(
    "%d (%s)%s",
    total,
    toString(sprintf("%s %d", names(counts), counts)),
    if (any(is_cut_note(findings$code)) && total > nrow(findings)) {
      sprintf(", of which the table has %d", nrow(findings))
    } else {
      ""
    }
  )
}

# The checks an audit left out because nobody asked for them, each with the call
# that adds it. A table built by hand does not know.
audit_print_checks <- function(findings) {
  verdicts <- verdicts_keep_engines(check_verdicts(findings), findings)
  requests <- check_requests(verdicts)
  if (nrow(requests) > 0L) {
    cat("  not requested, by layer:\n")
    cat(
      sprintf("    %s: %s\n", requests$layer, requests$request),
      sep = ""
    )
  }
  skipped <- evidence_no_robotstxtr()
  if (skipped %in% unlist(verdicts$request)) {
    cat(sprintf("  robots check not run. %s\n", skipped))
  }
  if (is.null(findings_manifest(findings))) {
    return(invisible())
  }
  cat(sprintf("  rules: %s\n", toString(findings_rulesets(findings))))
  request <- engines_request(findings)
  if (!is.null(request)) {
    cat(sprintf("    for every engine: %s\n", request))
  }
}

#' @export
summary.sitemap_audit <- function(object, ...) {
  list(
    n_urls = urls_known_total(object$urls, object$findings),
    findings = findings_known_counts(object$findings),
    n_sources = nrow(object$sources),
    n_problems = nrow(object$problems),
    n_tree = nrow(object$tree)
  )
}
