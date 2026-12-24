# audit_sitemap(): the single-pass audit pipeline (SITE-zkjoglmx).
#
# read_sitemap() and validate_sitemap() each fetch and parse a source
# INDEPENDENTLY, so producing both a URL table and a findings contract for the
# same source (as report_sitemap() does) fetches every remote root — and every
# index child — TWICE. audit_sitemap() resolves each source ONCE into a shared
# "resolved-source artifact" and projects BOTH the typed URL rows (read_sitemap
# semantics) AND the findings (validate_sitemap semantics) from it.
#
# It does NOT modify or call read_sitemap()/validate_sitemap(); it builds a
# PARALLEL single-pass path that reuses their low-level machinery
# (fetch_source(), sniff_format(), gzip_decompress(), read_sitemap_xml(),
# parse_sitemap_xml(), parse_dispatch(), expand_index(), and validate's
# projection layers). The output is the existing `sitemap_audit` container,
# assembled with `sitemap_audit()`.
#
# Equivalence is the acceptance bar: on any source where read_sitemap()
# succeeds, audit_urls() matches its rows; on any source where
# validate_sitemap() succeeds, audit_findings() matches its findings. This holds
# because the artifact shares the fetch, XML document and index expansion.

# The single fetch/read of one source, decompressed and sniffed once. For a URL
# `sitemapindex` the bounded `expand_index()` is run ONCE here and its result is
# stashed on `ex`, so both projections consume the same expansion (children are
# fetched once, not twice). `kind` routes the two projections:
#   "malformed-gzip" a corrupt outer gzip stream (records a decompression
#                    problem for the read side, UNSUPPORTED_MALFORMED_GZIP for
#                    the findings side)
#   "archive"        a local `.tar.gz` (extracted per projection, local-only)
#   "document"       decompressed bytes + sniffed `format`; `xml` holds the
#                    parsed document and `ex` any URL-index expansion.
audit_resolve_source <- function(
  source,
  user_agent,
  limits,
  index_limits,
  policy,
  strm = NULL,
  rec = NULL,
  evidence = NULL
) {
  policy <- request_policy_pin(policy, source)
  is_local <- isTRUE(source$is_local_file[[1L]])
  target <- source$normalized_url[[1L]]

  read_bytes <- audit_fetch_bytes(
    source,
    is_local,
    user_agent,
    limits,
    policy,
    rec = rec
  )
  bytes_raw <- read_bytes$bytes
  final_url <- read_bytes$final_url
  root_meta <- read_bytes$root_meta

  raw_fmt <- sniff_format(bytes_raw)
  base <- sitemap_subject_ref(if (is.na(final_url)) target else final_url)

  # Inflate a gzip stream ONCE (catching a corrupt outer stream), so both the
  # local-`.tar.gz` check and the document parse reuse the same decompression.
  doc <- audit_decompress_document(bytes_raw, raw_fmt)
  if (identical(doc$kind, "malformed-gzip")) {
    return(audit_artifact_malformed_gzip(source, base, doc$cnd))
  }

  # A local `.tar.gz` (gzip whose inner stream is tar) is handed to the bounded
  # archive extractor by path (tar.gz is local-only, PRD SS1).
  if (
    is_local &&
      identical(raw_fmt, "gzip") &&
      local_archive_payload(doc$bytes, doc$format)
  ) {
    return(audit_artifact_archive(source, target, bytes_raw, base))
  }

  audit_artifact_document(
    source = source,
    is_local = is_local,
    target = target,
    final_url = final_url,
    base = base,
    root_meta = root_meta,
    raw_fmt = raw_fmt,
    doc_bytes = doc$bytes,
    doc_fmt = doc$format,
    user_agent = user_agent,
    limits = limits,
    index_limits = index_limits,
    policy = policy,
    strm = strm,
    evidence = evidence
  )
}

# Fetch (URL) or read (local) the source bytes ONCE, returning the bytes, the
# validate-side `final_url` (NA for a local file, so the protocol scope check is
# skipped), and the read-side root source-metadata record. A non-2xx terminal
# status raises `sitemapr_entrypoint_error`, mirroring read_sitemap()/
# validate_sitemap(); the pipeline catches it per source so the failure is
# attributable rather than fatal to the whole audit. `rec`, a 2xx fetch record
# root discovery already made (R/audit-root.R), stands in for the fetch.
audit_fetch_bytes <- function(
  source,
  is_local,
  user_agent,
  limits,
  policy,
  rec = NULL
) {
  if (is_local) {
    target <- source$normalized_url[[1L]]
    assert_local_readable(target)
    size <- file.info(target)$size
    bytes <- readBin(target, what = "raw", n = size)
    # The read-side `sources` format for the document path is the raw sniff,
    # exactly as read_sitemap_local() records it. The archive and malformed-gzip
    # branches build/skip their own metadata, so no tar-aware sniff is needed
    # here (and eagerly decompressing would crash on a corrupt `.gz`).
    meta <- source_metadata(
      requested_url = target,
      final_url = target,
      bytes = as.integer(size),
      format = sniff_format(bytes)
    )
    return(list(bytes = bytes, final_url = NA_character_, root_meta = meta))
  }

  if (is.null(rec)) {
    rec <- fetch_source(
      source,
      user_agent = user_agent,
      limits = limits,
      policy = policy
    )
  }
  if (!is.na(rec$error_class)) {
    rlang::abort(
      sprintf(
        "Entry-point fetch of %s failed with HTTP %s.",
        rec$final_url,
        rec$status
      ),
      class = "sitemapr_entrypoint_error",
      url = rec$final_url,
      status = rec$status
    )
  }
  list(bytes = attr(rec, "body"), final_url = rec$final_url, root_meta = rec)
}

# Transparently inflate a gzip stream and re-sniff, mirroring parse_dispatch()
# and resolve_validation_source(). A corrupt outer gzip raises
# `sitemapr_decompression_error`; it is caught and reported as a malformed-gzip
# artifact so both projections can attribute it.
audit_decompress_document <- function(bytes, raw_fmt) {
  if (!identical(raw_fmt, "gzip")) {
    return(list(kind = "document", bytes = bytes, format = raw_fmt))
  }
  tryCatch(
    {
      inflated <- gzip_decompress(bytes)
      list(kind = "document", bytes = inflated, format = sniff_format(inflated))
    },
    sitemapr_decompression_error = function(cnd) {
      list(kind = "malformed-gzip", cnd = cnd)
    }
  )
}

audit_artifact_malformed_gzip <- function(source, base, cnd) {
  list(kind = "malformed-gzip", source = source, base = base, cnd = cnd)
}

audit_artifact_archive <- function(source, target, bytes_raw, base) {
  list(
    kind = "archive",
    source = source,
    path = target,
    base = base,
    final_url = NA_character_,
    byte_size = as.numeric(length(bytes_raw))
  )
}

# Assemble a "document" artifact. For an XML root the element name is recorded;
# for a URL `sitemapindex` the bounded expansion is run ONCE here so both
# projections share it (children fetched once).
audit_artifact_document <- function(
  source,
  is_local,
  target,
  final_url,
  base,
  root_meta,
  raw_fmt,
  doc_bytes,
  doc_fmt,
  user_agent,
  limits,
  index_limits,
  policy,
  strm = NULL,
  evidence = NULL
) {
  art <- list(
    kind = "document",
    source = source,
    is_local = is_local,
    target = target,
    final_url = final_url,
    base = base,
    root_meta = root_meta,
    raw_fmt = raw_fmt,
    bytes = doc_bytes,
    format = doc_fmt,
    byte_size = as.numeric(length(doc_bytes)),
    xml = NULL,
    ex = NULL,
    stream = NULL
  )

  if (!(doc_fmt %in% xml_sitemap_formats)) {
    return(art)
  }

  # With no usable tree, leave each projection to classify the parse failure
  # as before (a read problem and an UNSUPPORTED_FORMAT finding).
  art$xml <- tryCatch(
    sitemap_xml_document(doc_bytes, final_url),
    sitemapr_xml_parse_error = function(cnd) NULL
  )
  audit_record_locations(evidence, art$xml, base)

  # A URL sitemapindex is expanded ONCE; both projections read `ex`. A local
  # index has no origin to fetch children from (read does not expand it and
  # validate returns schema only), so expansion is skipped.
  if (identical(art$xml$kind, "sitemapindex") && !is.na(final_url)) {
    # Streaming: install a per-source sink so leaf rows are consumed as they
    # land (never accumulated into one combined tibble) while still deriving
    # each leaf's protocol findings incrementally.
    sink <- NULL
    if (!is.null(strm)) {
      art$stream <- audit_index_sink(strm)
      sink <- art$stream$sink
    }
    art$ex <- expand_index(
      final_url,
      art$xml$children,
      depth = 0L,
      user_agent = user_agent,
      limits = index_limits,
      net_limits = limits,
      policy = policy,
      sink = sink,
      evidence = evidence
    )
  }
  art
}

# Streaming state shared across every source of one audit: the user callback (or
# NULL) and the running count of rows streamed out (reported on the empty `urls`
# component as the `streamed_row_count` attribute).
audit_stream_context <- function(on_urls) {
  strm <- new.env(parent = emptyenv())
  strm$on_urls <- on_urls
  strm$n_rows <- 0
  strm
}

# Build a per-source index row sink. On each completed leaf it (1) streams the
# rows to the user callback, (2) counts them, and (3) derives that leaf's
# `validate_protocol` finding parts INCREMENTALLY. Because index protocol
# findings are already per-child-sitemap groups and the assembler sorts
# deterministically, the streamed parts reassemble to the SAME findings the
# whole-`ex$rows` derivation produces — streaming loses no findings.
audit_index_sink <- function(strm) {
  sst <- new.env(parent = emptyenv())
  sst$parts <- list()
  sst$layer_sink <- layer_sink_new()
  sst$sink <- function(rows, source, feeds) {
    if (!is.null(strm$on_urls)) {
      stream_emit_leaf(strm$on_urls, rows, source)
    }
    strm$n_rows <- strm$n_rows + nrow(rows)
    base <- sitemap_subject_ref(stream_leaf_ref(source))
    sst$parts <- c(
      sst$parts,
      index_protocol_parts(
        rows,
        source,
        base,
        layer_sink = sst$layer_sink,
        feeds = feeds
      )
    )
  }
  sst
}

# ---- read-side projection (read_sitemap() semantics) -------------------------

# Project the read_sitemap() outputs from the artifact: the FAITHFUL rows (not
# yet typed), the per-source metadata, the non-fatal problems, and the discovery
# tree. Mirrors read_sitemap_source()/read_sitemap_url()/read_sitemap_local(),
# reusing the shared bytes and the single expand_index() result.
audit_read_projection <- function(artifact, strm = NULL) {
  res <- switch(
    artifact$kind,
    "malformed-gzip" = audit_read_failed(artifact),
    "archive" = audit_read_archive(artifact),
    "document" = audit_read_document(artifact),
    audit_read_failed(artifact)
  )
  if (is.null(strm)) {
    return(res)
  }
  audit_stream_read(res, artifact, strm)
}

# Apply streaming to a source's read projection: return the empty row schema so
# the combined `urls` tibble never retains rows. Index leaves were already
# streamed to the callback during expansion (the artifact carries a `stream`
# sink), so only their rows are dropped here. A non-index single-document leaf
# has no expansion sink, so it is streamed here: its one row batch is handed to
# the callback and counted before being dropped.
audit_stream_read <- function(res, artifact, strm) {
  already_streamed <- !is.null(artifact$stream)
  if (!already_streamed && nrow(res$rows) > 0L) {
    if (!is.null(strm$on_urls)) {
      stream_emit_leaf(strm$on_urls, res$rows, res$sources)
    }
    strm$n_rows <- strm$n_rows + nrow(res$rows)
  }
  res$rows <- empty_sitemap_rows()
  res
}

audit_read_empty <- function(problems = empty_problems()) {
  list(
    rows = empty_sitemap_rows(),
    sources = NULL,
    problems = problems,
    tree = empty_sitemap_tree()
  )
}

audit_read_failed <- function(artifact) {
  audit_read_empty(
    read_source_failure_problem(artifact$source, artifact$cnd)
  )
}

audit_read_archive <- function(artifact) {
  meta <- source_metadata(
    requested_url = artifact$path,
    final_url = artifact$path,
    bytes = as.integer(file.info(artifact$path)$size),
    format = "tar"
  )
  res <- parse_sitemap_archive(artifact$path, source_ref = artifact$path)
  list(
    rows = res$rows,
    sources = meta,
    problems = res$problems,
    tree = empty_sitemap_tree()
  )
}

audit_read_document <- function(artifact) {
  source_sitemap <- if (artifact$is_local) {
    artifact$target
  } else {
    artifact$final_url
  }

  if (!is.null(artifact$ex)) {
    ex <- artifact$ex
    sources <- if (is.null(ex$sources)) {
      artifact$root_meta
    } else {
      rbind(artifact$root_meta, ex$sources)
    }
    return(list(
      rows = ex$rows,
      sources = sources,
      problems = rbind(
        ex$problems,
        expanded_missing_loc_problems(
          artifact$xml$missing_locs,
          source_sitemap,
          ex$no_loc_indexes
        )
      ),
      tree = ex$tree
    ))
  }

  if (is.null(artifact$xml)) {
    parsed <- parse_dispatch(artifact$bytes, source_sitemap = source_sitemap)
  } else {
    replay_xml_warnings(artifact$xml)
    parsed <- xml_read_result(artifact$xml)
    # Local validation has no origin URL. Only the read projection puts the
    # file path in row provenance.
    if (artifact$is_local && nrow(parsed$rows) > 0L) {
      parsed$rows$source_sitemap <- source_sitemap
    }
  }
  list(
    rows = parsed$rows,
    sources = artifact$root_meta,
    problems = document_problems(parsed, source_sitemap),
    tree = empty_sitemap_tree()
  )
}

# ---- findings-side projection (validate_sitemap() semantics) -----------------

# Project the validate_sitemap() findings contract from the artifact. Mirrors
# validate_sitemap_source(), reusing the shared bytes and the single
# expand_index() result instead of re-fetching/re-parsing.
audit_findings_projection <- function(artifact, mode) {
  # The run manifest rides the artifact here exactly as it rides `src` on the
  # validate path (R/run-manifest.R). audit_sitemap() has no `check_robots` and
  # no `inspect_pages`, so `schema` is the only layer this branch can record.
  layer_sink <- layer_sink_new()
  artifact$layer_sink <- layer_sink
  if (identical(artifact$kind, "malformed-gzip")) {
    record_unread_archive(layer_sink, artifact$source, artifact$cnd)
    record_end(layer_sink, "UNSUPPORTED_MALFORMED_GZIP")
  }
  parts <- switch(
    artifact$kind,
    "malformed-gzip" = list(decompression_source_finding(
      "UNSUPPORTED_MALFORMED_GZIP",
      artifact$base,
      conditionMessage(artifact$cnd)
    )),
    "archive" = validate_archive_parts(artifact),
    "document" = audit_findings_document(artifact),
    list(validate_failure_finding(artifact$source, artifact$cnd))
  )
  # Mirrors append_encoding_part() on the validate path: the encoding signals
  # come from the bytes, so they are appended once per document artifact rather
  # than inside the per-format branches. The HTTP charset rides on the shared
  # root_meta record (NA for a local file, which has no response).
  if (identical(artifact$kind, "document")) {
    parts[[length(parts) + 1L]] <- encoding_findings(
      artifact$bytes,
      charset_for_document(
        artifact$root_meta$charset[[1L]],
        artifact$root_meta$content_type[[1L]],
        identical(artifact$raw_fmt, "gzip")
      ),
      artifact$base
    )
  }
  artifact$gzip <- identical(artifact$raw_fmt, "gzip")
  record_opening(artifact, isTRUE(artifact$source$is_local_file[[1L]]))
  stamp_source_manifest(assemble_findings(parts, mode), artifact, mode)
}

audit_findings_document <- function(artifact) {
  fmt <- artifact$format
  if (identical(fmt, "html")) {
    record_end(artifact$layer_sink, "UNSUPPORTED_HTML_MASQUERADE")
    return(list(validate_classification(
      source_meta(html_masquerade = TRUE),
      artifact$base
    )))
  }
  if (identical(fmt, "text")) {
    return(list(validate_text_protocol(
      artifact$bytes,
      artifact$base,
      layer_sink = artifact$layer_sink
    )))
  }
  if (identical(fmt, "feed")) {
    return(xml_parts_or_format_finding(
      audit_validate_feed_parts(artifact),
      artifact$base,
      artifact$layer_sink
    ))
  }
  xml_parts_or_format_finding(
    if (fmt %in% xml_sitemap_formats) {
      audit_validate_xml_parts(artifact)
    } else {
      refuse_format(artifact$bytes, fmt)
    },
    artifact$base,
    artifact$layer_sink
  )
}

# Mirror validate_feed_parts() off the shared artifact bytes: a supported feed
# is parsed and protocol-validated; an unsupported dialect falls through to the
# XML path (UNSUPPORTED_ROOT).
audit_validate_feed_parts <- function(artifact) {
  parsed <- tryCatch(
    parse_feed(artifact$bytes, source_sitemap = artifact$final_url),
    sitemapr_unsupported_feed = function(cnd) NULL
  )
  if (is.null(parsed)) {
    return(audit_validate_xml_parts(artifact))
  }
  record_loc_check(artifact$layer_sink, NA)
  record_evidence(artifact$layer_sink, artifact$base, document_evidence("feed"))
  list(validate_protocol(
    parsed$rows,
    sitemap_url = artifact$final_url,
    feed = parsed$variant,
    layer_sink = artifact$layer_sink,
    subject_ref = artifact$base,
    byte_size = artifact$byte_size,
    source_meta = NULL
  ))
}

# Reuse the resolved XML and the single expand_index() result. Other formats
# (including unsupported feed dialects) can still fall through to XML here.
audit_validate_xml_parts <- function(artifact) {
  xml <- artifact$xml
  if (is.null(xml)) {
    xml <- sitemap_xml_document(artifact$bytes, artifact$final_url)
  } else {
    replay_xml_warnings(xml)
  }
  parts <- validate_xml_document(xml, artifact)
  if (!identical(xml$kind, "sitemapindex")) {
    return(parts)
  }

  # sitemapindex. A local index has no origin URL, so children are never
  # fetched — but its own <lastmod> and <loc> values are document-local and
  # stay reportable either way (matching validate_index_parts()). The <loc>
  # pass reads the PRE-dedup child table, as it does there.
  children <- xml$children
  parts <- c(
    parts,
    list(
      checked_index_lastmod(children, artifact),
      validate_index_locs(children, artifact$base, sink = artifact$layer_sink)
    )
  )
  if (is.null(artifact$ex)) {
    record_local_index_loc_check(artifact$layer_sink, children)
    record_index_evidence(artifact$layer_sink, artifact$base, children)
    return(parts)
  }

  ex <- artifact$ex
  parts[[length(parts) + 1L]] <- index_outcome_findings(
    ex$outcomes,
    artifact$base
  )
  parts[[length(parts) + 1L]] <- index_missing_loc_findings(ex$missing_locs)
  record_index_loc_check(artifact$layer_sink, ex)
  record_index_evidence(artifact$layer_sink, artifact$base, children, ex)
  # Streaming derived each leaf's protocol parts incrementally (rows were not
  # retained); the default path derives them from the full `ex$rows`. Both yield
  # the same assembled findings.
  if (!is.null(artifact$stream)) {
    parts <- c(parts, artifact$stream$parts)
    layer_sink_join(artifact$layer_sink, artifact$stream$layer_sink)
  } else if (nrow(ex$rows) > 0L) {
    parts <- c(
      parts,
      index_protocol_parts(
        ex$rows,
        ex$sources,
        artifact$base,
        layer_sink = artifact$layer_sink,
        feeds = ex$feeds
      )
    )
  }
  record_index_checks(artifact$layer_sink, ex, artifact$base)
  parts
}

# ---- orchestration -----------------------------------------------------------

# Resolve one source ONCE, then project the read and findings sides
# INDEPENDENTLY from the shared artifact. Independence matters because the two
# public functions disagree on what is fatal: read_sitemap() raises on an
# unsupported root/format, whereas validate_sitemap() turns the same case into a
# classification finding. A shared-fetch failure (transport/SSRF/timeout) fails
# both sides identically; a read-only or findings-only failure is confined to
# that side and recorded as a per-source problem / fetch finding, so the source
# stays attributable and each side still matches its standalone function.
audit_one_source <- function(
  source,
  mode,
  user_agent,
  limits,
  index_limits,
  policy,
  strm = NULL,
  rec = NULL,
  evidence = NULL
) {
  # A streaming-callback failure is a caller error, not a source failure: let it
  # abort cleanly (with its source context) rather than being demoted to a
  # per-source problem/finding by the projection catches below.
  artifact <- tryCatch(
    audit_resolve_source(
      source,
      user_agent = user_agent,
      limits = limits,
      index_limits = index_limits,
      policy = policy,
      strm = strm,
      rec = rec,
      evidence = evidence
    ),
    error = function(cnd) {
      if (inherits(cnd, "sitemapr_stream_callback_error")) {
        stop(cnd)
      }
      list(kind = "resolve-error", cnd = cnd)
    }
  )

  if (identical(artifact$kind, "resolve-error")) {
    return(list(
      rows = empty_sitemap_rows(),
      sources = NULL,
      problems = read_source_failure_problem(source, artifact$cnd),
      tree = empty_sitemap_tree(),
      findings = failed_source_findings(source, artifact$cnd, mode)
    ))
  }

  read <- tryCatch(
    audit_read_projection(artifact, strm),
    error = function(cnd) {
      if (inherits(cnd, "sitemapr_stream_callback_error")) {
        stop(cnd)
      }
      audit_read_empty(read_source_failure_problem(source, cnd))
    }
  )
  findings <- tryCatch(
    audit_findings_projection(artifact, mode),
    error = function(cnd) {
      failed_source_findings(source, cnd, mode)
    }
  )

  list(
    rows = read$rows,
    sources = read$sources,
    problems = read$problems,
    tree = read$tree,
    findings = findings
  )
}

# Combine already-assembled discovery trees, preserving the empty schema.
audit_combine_trees <- function(parts) {
  parts <- parts[vapply(parts, nrow, integer(1L)) > 0L]
  if (length(parts) == 0L) {
    return(empty_sitemap_tree())
  }
  do.call(rbind, parts)
}

#' Audit a sitemap in a single pass
#'
#' Resolves each sitemap source — a sitemap URL or a local sitemap file — just
#' ONCE and derives both the tidy URL table and the validation findings from
#' that single resolved artifact, returning them together as a [sitemap_audit()]
#' object. It is the single-pass equivalent of calling [read_sitemap()] and
#' [validate_sitemap()] separately: it fetches every remote root (and every
#' sitemap-index child) once instead of twice, and the two projections are
#' guaranteed to describe the same snapshot of the source.
#'
#' `audit_urls()` on the result equals [read_sitemap()] on the same source, and
#' `audit_findings()` equals [validate_sitemap()] on the same source and `mode`.
#' The audit also carries the per-source fetch metadata, the non-fatal parse
#' problems, and — for an expanded sitemap index — the discovery tree.
#' A source failure produces a problem and a finding without stopping the
#' audit. The finding identifies the layer that failed. For example, an
#' unreachable source fails at fetch, an empty archive at decompression,
#' and a text sitemap that cannot be decoded at classification.
#'
#' With `from = "root"`, `x` is a site root instead, and the audit starts with
#' the discovery [sitemap_tree()] runs: robots.txt `Sitemap:` directives (or the
#' text you pass as `robots_txt`) and the guessed-path catalog. Each candidate
#' discovery accepted is then audited from the response discovery already
#' fetched, and the result also carries discovery's own findings (ADR-012):
#'
#' \itemize{
#'   \item a robots-declared sitemap is always audited. One that fails to fetch
#'     is the fetch finding a submitted sitemap would get (`FETCH_TIMEOUT`,
#'     `FETCH_SSRF_BLOCKED` for a fetch the policy refused, or `FETCH_FAILED`
#'     for a non-2xx status or an unreachable host), and its source-level
#'     findings (those, and `UNSUPPORTED_HTML_MASQUERADE`, `UNSUPPORTED_ROOT`,
#'     `UNSUPPORTED_FORMAT`, `UNSUPPORTED_MALFORMED_GZIP`) name the robots.txt
#'     that declared it;
#'   \item a robots-declared sitemap on another host than the robots.txt that
#'     declares it yields the info finding
#'     `DISCOVERY_ROBOTS_SITEMAP_CROSS_HOST`, whether or not it works;
#'   \item a guessed path is audited only when its body is a recognized sitemap
#'     format (gzip, a `urlset` or `sitemapindex`, a feed, or text holding a
#'     URL). A guess that 404s, or answers with an HTML page or another XML
#'     root, stays a row of `audit_tree()` (`rejected`, or `accepted` with no
#'     page count) and is never a finding.
#' }
#'
#' `audit_tree()` then holds the discovery tree, with every candidate and any
#' expanded index children, as [sitemap_tree()] would return it.
#'
#' @param mode `"strict"` (the default) or `"non-strict"`, passed through to the
#'   findings projection exactly as [validate_sitemap()] uses it.
#' @param collect When `TRUE` (the default) the tidy URL rows from every source
#'   are collected into the returned `urls` component, exactly as before. When
#'   `FALSE` the audit runs in STREAMING mode: each completed leaf sitemap's
#'   rows are handed to `on_urls` (if supplied) and then discarded, so peak
#'   retained-row memory is bounded to a single leaf rather than the whole
#'   hierarchy. This lets a valid protocol-scale sitemap index be processed
#'   without materializing one combined in-memory table.
#' @param on_urls Optional streaming callback `function(rows, source)` invoked
#'   ONCE per completed leaf sitemap with that leaf's tidy rows and its
#'   per-source fetch-metadata record. Supplying it activates streaming mode
#'   (as if `collect = FALSE`). An error thrown by the callback aborts the audit
#'   cleanly with a classed `sitemapr_stream_callback_error` condition naming
#'   the leaf; the accumulator is not left half-updated.
#' @param from `"sitemap"` (the default): `x` is one or more sitemap URLs or
#'   local files. `"root"`: `x` is a single site-root URL, discovered first.
#' @param use_robots,use_known_paths,robots_txt With `from = "root"`, the
#'   discovery sources, as in [sitemap_tree()]. `robots_txt` supplies the
#'   robots.txt text instead of fetching it, so the findings name
#'   `"supplied robots_txt"` as the declaring source.
#' @param coverage Set to `TRUE` on both captures to retain XML location and
#'   discovery evidence for [compare_sitemap_audits()]. Defaults to `FALSE`.
#'   The optional `url_coverage` attribute adds no requests or component rows.
#' @inheritParams read_sitemap
#' @return A [sitemap_audit()] object: a classed list with the components
#'   `urls`, `findings`, `sources`, `problems`, and `tree`. Access them with
#'   [audit_urls()], [audit_findings()], [audit_sources()], [audit_problems()],
#'   and [audit_tree()]. In streaming mode (`collect = FALSE` or a supplied
#'   `on_urls`) the `urls` component is the empty row schema — the rows were
#'   streamed out per leaf — and carries the total number of streamed rows as
#'   its `"streamed_row_count"` attribute; `findings`, `sources`, `problems`,
#'   and `tree` are UNCHANGED from a collected audit, so index-protocol findings
#'   stay complete because they are derived incrementally per leaf.
#' @seealso [read_sitemap()] and [validate_sitemap()] for the equivalent
#'   two-call path, and [report_sitemap()], which accepts the returned object.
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
#' # One pass yields both the URL table and the findings.
#' audit <- audit_sitemap(path)
#' audit_urls(audit)
#' audit_findings(audit)
#'
#' # Streaming: consume each leaf's rows via a callback instead of collecting
#' # them. `urls` comes back empty, with the streamed row count as an attribute.
#' seen <- 0L
#' streamed <- audit_sitemap(
#'   path,
#'   collect = FALSE,
#'   on_urls = function(rows, source) seen <<- seen + nrow(rows)
#' )
#' seen
#' attr(audit_urls(streamed), "streamed_row_count")
#'
#' # Audit a site from its root: discovery, then every declared sitemap.
#' # audit_findings(audit_sitemap("https://example.com", from = "root"))
#'
#' # Check what a draft robots.txt declares before deploying it.
#' # audit_sitemap(
#' #   "https://example.com",
#' #   from = "root",
#' #   robots_txt = "Sitemap: https://example.com/news.xml",
#' #   use_known_paths = FALSE
#' # )
audit_sitemap <- function(
  x,
  mode = c("strict", "non-strict"),
  user_agent = default_user_agent(),
  limits = fetch_limits(),
  index_limits = NULL,
  policy = request_policy(),
  collect = TRUE,
  on_urls = NULL,
  max_active = NULL,
  from = c("sitemap", "root"),
  use_robots = TRUE,
  use_known_paths = TRUE,
  robots_txt = NULL,
  coverage = FALSE
) {
  audit_check_coverage_flag(coverage)
  # Refuse a bad cap before any fetch.
  findings_per_code_cap()
  evidence <- if (coverage) {
    list2env(list(documents = list()), parent = emptyenv())
  }
  check_user_agent_arg(user_agent, "user_agent")
  mode <- match.arg(mode)
  from <- match.arg(from)
  policy <- policy_set_max_active(policy, max_active)
  if (!is.null(on_urls) && !is.function(on_urls)) {
    rlang::abort(
      "`on_urls` must be a function of (rows, source) or NULL.",
      class = "sitemapr_bad_input"
    )
  }
  robots_txt <- check_robots_txt_call(robots_txt, from, use_robots)
  if (is.null(index_limits)) {
    index_limits <- index_limits()
  }
  # Streaming mode: bound retained row memory to a single leaf. Active when the
  # caller opts out of collection or supplies a per-leaf callback.
  strm <- if (!isTRUE(collect) || !is.null(on_urls)) {
    audit_stream_context(on_urls)
  } else {
    NULL
  }

  # Mirror read_sitemap()/validate_sitemap(): a scalar source is projected
  # directly (so the outputs are byte-for-byte the scalar read/validate output),
  # while a submitted vector is combined the same way the batch paths combine.
  combined <- if (identical(from, "root")) {
    audit_sitemap_root(
      x,
      mode = mode,
      user_agent = user_agent,
      limits = limits,
      index_limits = index_limits,
      policy = policy,
      strm = strm,
      use_robots = use_robots,
      use_known_paths = use_known_paths,
      robots_txt = robots_txt,
      evidence = evidence
    )
  } else if (length(x) == 1L) {
    sources <- sitemap_public_source_records(x)
    out <- audit_one_source(
      sources[1L, , drop = FALSE],
      mode = mode,
      user_agent = user_agent,
      limits = limits,
      index_limits = index_limits,
      policy = policy,
      strm = strm,
      evidence = evidence
    )
    list(
      rows = out$rows,
      findings = out$findings,
      sources = out$sources,
      problems = out$problems,
      tree = out$tree
    )
  } else {
    audit_sitemap_batch(
      sitemap_public_source_records(x),
      mode = mode,
      user_agent = user_agent,
      limits = limits,
      index_limits = index_limits,
      policy = policy,
      strm = strm,
      evidence = evidence
    )
  }

  # In streaming mode the rows were consumed per leaf, so `urls` is the empty
  # schema; the count of rows streamed out is recorded as an attribute.
  urls <- project_typed_rows(combined$rows)
  if (!is.null(strm)) {
    attr(urls, "streamed_row_count") <- strm$n_rows
  }

  audit <- sitemap_audit(
    urls = urls,
    findings = add_call_evidence(
      findings_cap_per_code(combined$findings),
      call_evidence(option_evidence(
        robots = FALSE,
        pages = FALSE,
        root = identical(from, "root")
      ))
    ),
    sources = combined$sources,
    problems = combined$problems,
    tree = combined$tree
  )
  if (coverage) {
    attr(audit, "url_coverage") <- list(
      discovery = evidence$discovery,
      documents = do.call(rbind, evidence$documents)
    )
  }
  audit
}

# Resolve every source once and combine the per-source projections the same way
# read_sitemap_batch()/validate_sitemap_batch() combine theirs.
audit_sitemap_batch <- function(
  sources,
  mode,
  user_agent,
  limits,
  index_limits,
  policy,
  strm = NULL,
  evidence = NULL
) {
  outs <- lapply(seq_len(nrow(sources)), function(i) {
    suppressWarnings(audit_one_source(
      sources[i, , drop = FALSE],
      mode = mode,
      user_agent = user_agent,
      limits = limits,
      index_limits = index_limits,
      policy = policy,
      strm = strm,
      evidence = evidence
    ))
  })
  audit_combine_outputs(outs)
}

# Combine per-source audit outputs the way read_sitemap_batch() and
# validate_sitemap_batch() combine theirs. Shared by the batch path and root
# discovery (R/audit-root.R); an empty list yields every empty schema.
audit_combine_outputs <- function(outs) {
  rows <- if (length(outs) == 0L) {
    empty_sitemap_rows()
  } else {
    do.call(rbind, lapply(outs, `[[`, "rows"))
  }
  list(
    rows = rows,
    findings = combine_findings_contracts(lapply(outs, `[[`, "findings")),
    sources = combine_source_metadata(lapply(outs, `[[`, "sources")),
    problems = combine_problems(lapply(outs, `[[`, "problems")),
    tree = audit_combine_trees(lapply(outs, `[[`, "tree"))
  )
}
