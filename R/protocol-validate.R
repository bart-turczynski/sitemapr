# Protocol/semantic validation, Layer D finding-producer (architecture.md §3,
# §7; docs/sitemap-spec.md §4). Internal only.
#
# `validate_protocol()` takes the parsed row tibble (R/parse-rows.R) plus the
# sitemap's own URL and returns protocol findings (`layer = "protocol"`) in the
# docs/findings-contract.md shape. Like the schema layer it produces stable,
# scoped rows but does NOT assemble the final tibble: the `mode` column,
# strict/non-strict severity adjustment + filtering, de-duplication, and the
# final sort are all Layer F's job (SITE-ymzvnlpr); they are deliberately not
# done here. The rows emitted here carry: code, severity, layer, subject_type,
# subject_ref, message, evidence, and is_strict_only.

# Each rule family has its own file (docs/architecture.md §4). This entry
# point orders findings, including the source diagnostics produced by
# R/classification-validate.R. Text sitemaps use validate_text_protocol().

# Layer D limit thresholds. Each resolves from its argument, then the matching
# `getOption("sitemapr.*")`, then the sitemaps.org protocol default. All limits
# are configurable; none is hardcoded (sitemap-spec.md §2, ADR-003 §3).
protocol_limits <- function(
  max_url_count = getOption("sitemapr.max_url_count", 50000L),
  max_uncompressed_bytes = getOption(
    "sitemapr.max_uncompressed_bytes",
    52428800L
  ),
  lastmod_identical_ratio = getOption(
    "sitemapr.lastmod_identical_ratio",
    1
  ),
  lastmod_generated_tolerance = getOption(
    "sitemapr.lastmod_generated_tolerance",
    86400
  ),
  max_images_per_url = getOption("sitemapr.max_images_per_url", 1000L),
  max_news_per_file = getOption("sitemapr.max_news_per_file", 1000L),
  max_video_tags = getOption("sitemapr.max_video_tags", 32L)
) {
  list(
    max_url_count = as.integer(max_url_count),
    max_uncompressed_bytes = as.numeric(max_uncompressed_bytes),
    lastmod_identical_ratio = as.numeric(lastmod_identical_ratio),
    lastmod_generated_tolerance = as.numeric(lastmod_generated_tolerance),
    max_images_per_url = as.integer(max_images_per_url),
    max_news_per_file = as.integer(max_news_per_file),
    max_video_tags = as.integer(max_video_tags)
  )
}

#' Validate parsed sitemap rows against protocol/semantic rules (Layer D)
#'
#' Layer D finding-producer: runs the protocol checks XSD cannot express over
#' the parsed row tibble and returns findings in the contract shape. Produces no
#' rows for a conformant document. Does not assemble the final contract (no
#' `mode`, no filtering/dedup/sort across sources — those are Layer F).
#'
#' Covers the per-`<loc>` URL rules, count/field-value rules, the hreflang
#' token policy over the `alternates` list-column, and the image/video/news
#' extension field rules. With a `source_meta` argument it also surfaces the D.6
#' classification diagnostics (`UNSUPPORTED_*` / `ENCODING_*`); text sitemaps
#' take the dedicated `validate_text_protocol()` path.
#'
#' @param rows A faithful parsed row tibble from `sitemap_rows()` / the format
#'   parsers — `lastmod` and `priority` are the raw `<lastmod>`/`<priority>`
#'   strings (ADR-004), so format rules read the original text directly.
#' @param sitemap_url The sitemap's own absolute URL, used for same-origin scope
#'   comparison. `NA` skips the scope check.
#' @param subject_ref The document-level sitemap-URL base for each finding's
#'   `subject_ref`; defaults to the authority form derived from `sitemap_url`.
#'   `NA` yields fragment-only refs.
#' @param byte_size The uncompressed byte count of the source document, for the
#'   `PROTOCOL_SIZE_EXCEEDED` rule. `NA` skips the size check.
#' @param fetched_at The sitemap's fetch/generation time (`POSIXct`), for the
#'   `PROTOCOL_LASTMOD_LOOKS_GENERATED` corpus heuristic. `NA` skips it.
#' @param source_meta A `source_meta()` object carrying the source's
#'   classification + encoding signals, for the D.6 unsupported-input and
#'   encoding-conflict diagnostics (`UNSUPPORTED_*` / `ENCODING_*`, all
#'   `layer = "classification"`). `NULL` emits none. These run from the metadata
#'   alone, so they are produced even when `rows` is empty (e.g. an
#'   `UNSUPPORTED_ROOT` document yields no rows). Acting as the interim
#'   cross-layer assembler, this function surfaces them alongside the protocol
#'   findings until Layer F owns assembly.
#' @param ruleset The engine ruleset spec (`list(ruleset, ruleset_revision,
#'   context)`) or `NULL` for the baseline, used only by the per-engine
#'   page-scope evaluator (sitemap-spec §12.2a).
#' @param limits Layer D limit thresholds; see `protocol_limits()`.
#' @return A findings tibble (zero rows when the document conforms and no
#'   diagnostics apply). Protocol rows carry `layer = "protocol"`; the D.6
#'   source diagnostics carry `layer = "classification"`.
#' @keywords internal
#' @noRd
validate_protocol <- function(
  rows,
  sitemap_url = NA_character_,
  subject_ref = sitemap_subject_ref(sitemap_url),
  byte_size = NA_real_,
  fetched_at = NA,
  source_meta = NULL,
  ruleset = NULL,
  limits = protocol_limits(),
  layer_sink = NULL
) {
  scope <- new.env(parent = emptyenv())
  parts <- list(
    validate_classification(source_meta, subject_ref),
    validate_encoding(source_meta, subject_ref)
  )

  if (!is.null(rows) && nrow(rows) > 0L) {
    parts <- c(
      parts,
      list(
        validate_loc_urls(rows, sitemap_url, subject_ref, ruleset, scope),
        validate_url_count(nrow(rows), subject_ref, limits$max_url_count),
        validate_doc_size(
          byte_size,
          subject_ref,
          limits$max_uncompressed_bytes
        ),
        validate_field_values(rows, subject_ref),
        validate_tag_data_limits(rows, subject_ref, ruleset),
        validate_lastmod_corpus(rows, subject_ref, fetched_at, limits),
        validate_hreflang(rows, subject_ref),
        validate_hreflang_graph(rows, subject_ref),
        validate_extensions(rows, subject_ref, limits)
      )
    )
  }

  parts <- parts[vapply(parts, nrow, integer(1)) > 0L]
  out <- if (length(parts)) do.call(rbind, parts) else empty_protocol_findings()
  record_source_checks(
    layer_sink,
    subject_ref,
    rows,
    out$code,
    scope,
    fetched_at
  )
  out
}
