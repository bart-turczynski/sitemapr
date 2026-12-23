# validate_sitemap() entry point (Layer F; architecture.md §3, PRD §1).
#
# The public validation entry point and the Layer F integration site. It reads a
# single source (a sitemap URL or a local file), runs every finding-producer
# over it (Layer C schema, Layer D protocol, classification, index-expansion),
# and hands the producer parts to the F.1 assembler core
# `assemble_findings(parts, mode)`, which row-binds them, stamps `mode`, applies
# the strict/non-strict severity model, de-duplicates, and sorts into the
# stable contract order.
#
# This is the ONLY place that holds the raw bytes, the sniffed format, and the
# xml2 document, so it owns the parse->validate data flow. It does NOT reuse
# `read_sitemap()` wholesale: that projects rows to the typed tibble and hides
# the bytes/doc/format, whereas validation needs (a) the raw bytes + sniffed
# format (for classification), (b) the xml2 document (for the schema layer), and
# (c) the FAITHFUL un-projected rows (for the protocol layer, which reads the
# raw <lastmod>/<priority> per ADR-004). It reuses only the LOW-LEVEL machinery
# (`fetch_source()` for the SSRF-guarded fetch, `sniff_format()`,
# `gzip_decompress()`, `read_sitemap_xml()`, `parse_sitemap_xml()`,
# `expand_index()`), never duplicating the network/SSRF code.
#
# Errors-vs-findings (architecture.md §3). Conditions the parse API would RAISE
# become FINDINGS here where the contract says so: an unsupported XML root, a
# non-XML/non-text source (HTML masquerade), and UNSUPPORTED (non-Atom-dialect)
# RSS/Atom feed children of an index are classification findings, not thrown
# errors. Supported feeds (RSS 2.0 / Atom 0.3/1.0) parse into rows and are
# protocol-validated like a urlset. A genuine transport /
# SSRF / timeout / non-2xx failure still propagates as the existing classed
# condition from `fetch_source()` (v1 minimal; no activated feature requires
# otherwise).

# A resolved source: the (possibly decompressed) bytes, the sniffed format of
# those bytes, the uncompressed byte count, the document-level subject_ref base,
# and the final URL (NA for a local file, so the protocol scope check is
# skipped). `fetched_at` is NA: source_metadata() carries no fetch timestamp, so
# the PROTOCOL_LASTMOD_LOOKS_GENERATED corpus heuristic is skipped (the protocol
# producer treats NA `fetched_at` as "skip").
validation_target <- function(x) {
  if (is.data.frame(x) || is.list(x)) {
    return(list(
      target = as.character(x$normalized_url)[[1L]],
      is_local = isTRUE(as.logical(x$is_local_file)[[1L]]),
      source = x
    ))
  }
  target <- as.character(x)[[1L]]
  list(target = target, is_local = file.exists(target), source = target)
}

validation_source_bytes <- function(
  target,
  source,
  is_local,
  user_agent,
  limits,
  policy
) {
  if (is_local) {
    assert_local_readable(target)
    # A local file has no response, so it carries no HTTP charset signal.
    return(list(
      bytes = readBin(target, what = "raw", n = file.info(target)$size),
      final_url = NA_character_,
      charset = NA_character_,
      content_type = NA_character_
    ))
  }

  rec <- fetch_source(
    source,
    user_agent = user_agent,
    limits = limits,
    policy = policy
  )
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
  list(
    bytes = attr(rec, "body"),
    final_url = rec$final_url,
    charset = rec$charset[[1L]],
    content_type = rec$content_type[[1L]]
  )
}

validation_archive_source <- function(target, bytes, final_url, base) {
  list(
    kind = "archive",
    path = target,
    byte_size = as.numeric(length(bytes)),
    final_url = final_url,
    base = base,
    fetched_at = NA
  )
}

validation_document_source <- function(
  bytes,
  fmt,
  final_url,
  base,
  charset = NA_character_
) {
  list(
    kind = "document",
    bytes = bytes,
    format = fmt,
    byte_size = as.numeric(length(bytes)),
    final_url = final_url,
    base = base,
    charset = charset,
    fetched_at = NA # source_metadata() carries no fetch timestamp
  )
}

resolve_validation_source <- function(x, user_agent, limits, policy) {
  target <- validation_target(x)
  source <- validation_source_bytes(
    target$target,
    target$source,
    target$is_local,
    user_agent,
    limits,
    policy
  )
  bytes <- source$bytes
  final_url <- source$final_url

  base <- sitemap_subject_ref(
    if (is.na(final_url)) target$target else final_url
  )
  fmt <- sniff_format(bytes)

  # A local `.tar.gz` (gzip whose inner stream is tar; tar.gz is local-only,
  # PRD §1) is handed to the bounded archive extractor by path — its
  # decompression conditions (malformed tar, the ADR-003 file-count cap,
  # per-member non-sitemap skips) become findings in validate_archive_parts().
  # A corrupt outer gzip makes this guard's decompress raise
  # `sitemapr_decompression_error`, caught by validate_sitemap() as
  # UNSUPPORTED_MALFORMED_GZIP.
  if (
    target$is_local &&
      identical(fmt, "gzip") &&
      local_archive_payload(gzip_decompress(bytes))
  ) {
    return(validation_archive_source(target$target, bytes, final_url, base))
  }

  was_gzip <- identical(fmt, "gzip")
  if (was_gzip) {
    bytes <- gzip_decompress(bytes)
    fmt <- sniff_format(bytes)
  }

  # Decided here, where both the compression fact and the declared Content-Type
  # are in hand, so the downstream encoding producer sees one already-resolved
  # charset rather than re-deriving the rule.
  validation_document_source(
    bytes,
    fmt,
    final_url,
    base,
    charset_for_document(source$charset, source$content_type, was_gzip)
  )
}

archive_gzip_error_part <- function(cnd, src) {
  list(
    finding = decompression_source_finding(
      "UNSUPPORTED_MALFORMED_GZIP",
      src$base,
      conditionMessage(cnd)
    )
  )
}

archive_malformed_part <- function(cnd, src) {
  list(
    finding = decompression_member_finding(
      "UNSUPPORTED_MALFORMED_ARCHIVE",
      src$base,
      conditionMessage(cnd),
      severity = "error"
    )
  )
}

archive_limit_part <- function(cnd, src) {
  if (!identical(cnd$limit, "file_count")) {
    stop(cnd) # byte-ceiling guards are out of this mapping; re-propagate
  }
  list(
    finding = decompression_source_finding(
      "DECOMPRESS_TOO_MANY_FILES",
      src$base,
      conditionMessage(cnd)
    )
  )
}

# Assemble the producer parts for a local `.tar.gz` archive. The bounded
# extractor (`parse_sitemap_archive()`) signals its failure modes as classed
# conditions; each is caught and turned into a decompression finding per the
# findings-contract mapping. On success the member-skip `problems` become
# DECOMPRESS_NOT_SITEMAP findings and the extracted rows feed the protocol
# producer (mirroring how index expansion routes its rows). Non-file_count
# archive-byte limits (the 200 MB decompressed / 50 MB on-disk guards) are NOT
# in this mapping and re-propagate as the existing condition, preserving the
# guard behavior.
validate_archive_parts <- function(src, ruleset = NULL) {
  # Holds for every early return below: no member was read.
  record_archive_encoding(src$layer_sink, FALSE)
  result <- tryCatch(
    list(ok = parse_sitemap_archive(src$path, source_ref = src$base)),
    sitemapr_decompression_error = function(cnd) {
      archive_gzip_error_part(cnd, src)
    },
    sitemapr_malformed_archive = function(cnd) {
      archive_malformed_part(cnd, src)
    },
    sitemapr_archive_limit = function(cnd) {
      archive_limit_part(cnd, src)
    }
  )

  if (!is.null(result$finding)) {
    return(list(result$finding))
  }

  res <- result$ok
  for (name in res$unsafe_names) {
    record_blocked_checks(
      src$layer_sink,
      paste0(src$base, "#archive-member:", name),
      "Unsafe archive member path"
    )
  }
  parts <- list(
    decompression_findings_from_problems(res$problems),
    archive_member_format_findings(res$not_well_formed, src$base),
    archive_member_name_findings(res$undecodable_names, src$base)
  )
  for (failures in parts[2:3]) {
    for (i in seq_len(nrow(failures))) {
      record_blocked_checks(
        src$layer_sink,
        failures$subject_ref[i],
        failures$code[i]
      )
    }
  }
  parts[[length(parts) + 1L]] <- archive_member_encoding_findings(
    res$encodings,
    src$base
  )
  record_archive_encoding(src$layer_sink, archive_encoding_covered(res))
  parts <- c(parts, archive_missing_loc_parts(res$missing_locs, src$base))
  record_loc_check(src$layer_sink, archive_loc_covered(res))
  if (nrow(res$rows) > 0L) {
    parts[[length(parts) + 1L]] <- validate_protocol(
      res$rows,
      sitemap_url = src$final_url,
      layer_sink = src$layer_sink,
      subject_ref = src$base,
      byte_size = src$byte_size,
      fetched_at = src$fetched_at,
      source_meta = NULL,
      ruleset = ruleset
    )
    parts <- append_robots_part(
      parts,
      res$rows$loc,
      src$robots_ctx,
      src$base,
      src$page_sink,
      res$rows$alternates
    )
  }
  parts
}

# UNSUPPORTED_FORMAT for each XML or text parse failure in the extractor's
# `not_well_formed` table. The other members are still validated.
# The ref is `<base>#archive-member:<path>` with the path
# percent-encoded, as for UNSUPPORTED_MALFORMED_ARCHIVE (findings-contract.md
# rule 2); the parser's diagnostic is the excerpt. Returns a (possibly empty)
# findings tibble.
archive_member_format_findings <- function(nwf, base) {
  if (is.null(nwf) || nrow(nwf) == 0L) {
    return(empty_classification_findings())
  }
  refs <- protocol_ref_fragment(
    base,
    paste0("#archive-member:", ref_encode_payload(nwf$member))
  )
  rows <- lapply(seq_len(nrow(nwf)), function(i) {
    classification_source_finding(
      "UNSUPPORTED_FORMAT",
      refs[i],
      nwf$message[i],
      excerpt = nwf$detail[i]
    )
  })
  do.call(rbind, rows)
}

# The ENCODING_* findings for each sitemap member, with the message and excerpt
# the same file gets outside an archive. `encodings` is the extractor's list of
# per-member facts. This blocks no source check itself: a text line has no
# dates, and an archive has no origin to check page scope against. An archive
# with no rows at all still gets the blocked fallback of
# `stamp_source_checks()`. Returns a (possibly empty) findings tibble.
archive_member_encoding_findings <- function(encodings, base) {
  rows <- lapply(encodings, function(x) {
    ref <- paste0("#archive-member:", ref_encode_payload(x$member))
    validate_encoding(x$meta, protocol_ref_fragment(base, ref))
  })
  do.call(rbind, c(list(empty_classification_findings()), rows))
}

# UNSUPPORTED_MALFORMED_ARCHIVE (error, archive-member) for each archive member
# whose tar name is not valid UTF-8: a header field the reader cannot decode,
# reported on that member alone so the other members are still validated.
# `names` are the extractor's `undecodable_names`, already percent-encoded, so
# they go into the ref and the excerpt as they are. Returns a (possibly empty)
# decompression-findings tibble.
archive_member_name_findings <- function(names, base) {
  if (length(names) == 0L) {
    return(empty_decompression_findings())
  }
  n <- length(names)
  decompression_findings(
    code = rep("UNSUPPORTED_MALFORMED_ARCHIVE", n),
    severity = rep("error", n),
    subject_type = rep("archive-member", n),
    subject_ref = protocol_ref_fragment(
      base,
      paste0("#archive-member:", names)
    ),
    message = sprintf(
      "Rejected archive member %s: its name is not valid UTF-8.",
      names
    ),
    evidence = lapply(names, function(p) finding_evidence(excerpt = p)),
    is_strict_only = rep(FALSE, n)
  )
}

# Map one `expand_index()` problem row to its stable INDEX_* finding code from
# the message wording set in `expand_index_node()`. Returns NA for a problem
# that is not an index-expansion traversal event (a fetch or classification
# problem on a child); index_findings_from_problems() maps the fetch ones.
index_problem_code <- function(category, message) {
  if (!identical(category, "index-expansion")) {
    return(NA_character_)
  }
  if (grepl("cycle", message, fixed = TRUE)) {
    return("INDEX_CYCLE_DETECTED")
  }
  if (grepl("depth limit", message, fixed = TRUE)) {
    return("INDEX_DEPTH_EXCEEDED")
  }
  if (grepl("Nested sitemap index", message, fixed = TRUE)) {
    return("SITEMAP_INDEX_NESTED")
  }
  if (grepl("Aggregate sitemap budget", message, fixed = TRUE)) {
    return("INDEX_TOTAL_SITEMAPS_EXCEEDED")
  }
  if (grepl("Aggregate URL budget", message, fixed = TRUE)) {
    return("INDEX_TOTAL_URLS_EXCEEDED")
  }
  if (grepl("children", message, fixed = TRUE)) {
    return("INDEX_CHILD_COUNT_EXCEEDED")
  }
  NA_character_
}

# The aggregate traversal budgets (sitemap-spec.md §2, Axis 3). Unlike every
# other INDEX_* event these describe the WHOLE run rather than any one child:
# they fire when a caller-configured budget (`max_total_sitemaps` /
# `max_total_urls`, both defaulting to Inf) stops the traversal, yielding a
# partial result. That is operational truncation, not a document defect, so they
# are report-scoped and `info` — matching sitemapr's other truncation codes
# (REPORT_TRUNCATED, INSPECTION_*_CAP_HIT) rather than the conformance codes.
index_budget_codes <- c(
  "INDEX_TOTAL_SITEMAPS_EXCEEDED",
  "INDEX_TOTAL_URLS_EXCEEDED"
)

# Contract severity for an INDEX_* code: nesting is a warning (still expanded),
# the aggregate-budget events are info (see above), and the cycle / depth-cap /
# count-cap events are errors (sitemap-spec.md §8).
index_code_severity <- function(code) {
  if (identical(code, "SITEMAP_INDEX_NESTED")) {
    return("warning")
  }
  if (code %in% index_budget_codes) {
    return("info")
  }
  "error"
}

# The run-level subject_ref for a traversal-budget event: the traversal root
# with a `#report:<scope>` fragment (findings-contract.md). Deliberately NOT
# anchored to a child — the budget belongs to the call, and anchoring it to
# whichever child happened to be in hand when it ran out reads as an accusation
# against an innocent document. The child is kept as evidence instead.
index_budget_subject_ref <- function(base) {
  protocol_ref_fragment(base, "#report:traversal-budget")
}

# Build a contract-shaped (8-column) index-expansion findings tibble from the
# `problems` table `expand_index()` records. `layer = "index-expansion"` for all
# of them; the per-child events take `subject_type = "index-child"` and turn the
# problem's subject_ref (a child/index URL) into a `#index-child:-:<url>` ref
# (the ordinal is `-` because the child may sit arbitrarily deep below `base`,
# so its position in the base document does not exist), while the
# aggregate-budget events are report-scoped (see `index_budget_codes`).
# Non-traversal problems are skipped, except a child the fetch policy refused,
# which is FETCH_SSRF_BLOCKED in the fetch layer, a child that failed to
# fetch, which is FETCH_TIMEOUT, FETCH_BODY_CEILING_EXCEEDED or FETCH_FAILED
# there, a nested index entry with no loc, which is SCHEMA_INVALID on that
# index, and a child that fetched but failed to parse, which gets the finding
# its body gets when submitted alone (index_child_parse_finding()), read from
# the side table and never from the message. `child_codes` is
# expand_index()'s side table: the code of a problem row, which the problem
# itself does not carry (R/problems.R). Returns a zero-row tibble when there
# is nothing to map.
index_findings_from_problems <- function(problems, base, child_codes = NULL) {
  if (is.null(problems) || nrow(problems) == 0L) {
    return(empty_index_findings())
  }
  out <- list()
  for (i in seq_len(nrow(problems))) {
    coded <- index_problem_child_code(child_codes, i)
    # An entry with no loc is mapped from the side table alone: its message
    # names the index, whose URL the wording predicates below need not read.
    if (!is.null(coded) && is.na(coded$code)) {
      next
    }
    if (!is.null(coded) && identical(coded$code, "SCHEMA_INVALID")) {
      if (!is.null(coded$detail)) {
        out[[length(out) + 1L]] <- index_nested_missing_loc_findings(
          coded$detail,
          coded$subject
        )
      }
      next
    }
    if (!is.null(coded) && identical(problems$category[i], "classification")) {
      out[[length(out) + 1L]] <- index_child_parse_finding(coded)
      next
    }
    if (index_child_refused(problems$category[i], problems$message[i])) {
      out[[length(out) + 1L]] <- index_child_fetch_finding(
        "FETCH_SSRF_BLOCKED",
        problems$subject_ref[i],
        problems$message[i]
      )
      next
    }
    if (
      index_child_fetch_failed(problems$category[i], problems$message[i]) &&
        index_child_absolute(problems$subject_ref[i])
    ) {
      out[[length(out) + 1L]] <- index_child_fetch_finding(
        if (is.null(coded)) "FETCH_FAILED" else coded$code,
        problems$subject_ref[i],
        problems$message[i]
      )
      next
    }
    code <- index_problem_code(problems$category[i], problems$message[i])
    if (is.na(code)) {
      next
    }
    is_budget <- code %in% index_budget_codes
    out[[length(out) + 1L]] <- index_findings(
      code = code,
      severity = index_code_severity(code),
      subject_type = if (is_budget) "report" else "index-child",
      subject_ref = if (is_budget) {
        index_budget_subject_ref(base)
      } else {
        index_child_subject_ref(base, NA_integer_, problems$subject_ref[i])
      },
      message = problems$message[i],
      evidence = list(finding_evidence(excerpt = problems$subject_ref[i])),
      is_strict_only = FALSE
    )
  }
  if (length(out) == 0L) {
    return(empty_index_findings())
  }
  do.call(rbind, out)
}

# TRUE for the problem `index_blocked_child()` records: an index child the
# fetch policy refused (ADR-013 §3).
index_child_refused <- function(category, message) {
  identical(category, "fetch") &&
    grepl("refused by the fetch policy", message, fixed = TRUE)
}

# The `child_codes` row (see add_child_code(), R/index-expansion.R) for
# problem row `i`, as a list of `code`, `subject` and `detail`, or NULL when
# that problem has none.
index_problem_child_code <- function(child_codes, i) {
  if (is.null(child_codes)) {
    return(NULL)
  }
  hit <- which(child_codes$problem == i)
  if (length(hit) == 0L) {
    return(NULL)
  }
  list(
    code = child_codes$code[[hit[[1L]]]],
    subject = child_codes$subject[[hit[[1L]]]],
    detail = child_codes$detail[[hit[[1L]]]]
  )
}

# TRUE for the problems `index_unfetchable_child()` and
# `index_http_error_child()` record for an index child whose fetch aborted (a
# transport failure, a timeout, the body ceiling, a loc ssrfr could not parse)
# or returned a non-2xx status. The code comes from the child-code side table,
# not from this wording. A child entry with an empty or missing loc is worded
# apart and not matched (SITE-brphivwe).
index_child_fetch_failed <- function(category, message) {
  identical(category, "fetch") &&
    (grepl("could not be fetched; skipped.", message, fixed = TRUE) ||
      grepl("returned HTTP", message, fixed = TRUE))
}

# The row for an index child that fetched but failed to parse
# (index_unparseable_child(), R/index-expansion.R): the one the same body gets
# when submitted alone (validate_sitemap_source()), built by the same producers
# on the child's URL from its side-table row `coded`, so findings_dedup() keeps
# one when both are reported (SITE-eycxhdkj). Batched validation reports
# decompression ceiling and text decode errors on the URL as listed, using
# the condition kept as `detail`.
index_child_parse_finding <- function(coded) {
  if (inherits(coded$detail, "condition")) {
    return(validate_failure_finding(
      list(normalized_url = coded$subject),
      coded$detail
    ))
  }
  ref <- sitemap_subject_ref(coded$subject)
  switch(
    coded$code,
    UNSUPPORTED_HTML_MASQUERADE = validate_classification(
      source_meta(html_masquerade = TRUE),
      ref
    ),
    UNSUPPORTED_ROOT = validate_classification(
      source_meta(unsupported_root = coded$detail),
      ref
    ),
    UNSUPPORTED_FORMAT = validate_classification(
      source_meta(not_well_formed = coded$detail),
      ref
    ),
    UNSUPPORTED_MALFORMED_GZIP = decompression_source_finding(
      coded$code,
      ref,
      coded$detail
    )
  )
}

# TRUE when a child's loc is an absolute http(s) URL. A missing or relative
# loc is never fetched as itself, and the schema and protocol checks already
# report it on the index (SCHEMA_INVALID, PROTOCOL_URL_NOT_ABSOLUTE), so its
# failed fetch adds no FETCH_FAILED of its own.
index_child_absolute <- function(loc) {
  !is.na(loc) && nzchar(loc) && identical(loc_absoluteness(loc), "http(s)")
}

# The finding for an index child that was refused (FETCH_SSRF_BLOCKED), failed
# to fetch (FETCH_FAILED and the specific fetch codes): on the child, as a
# submitted sitemap gets it, so a run that lost a child never reports that
# check as passed.
index_child_fetch_finding <- function(
  code,
  child_url,
  message,
  severity = "fatal",
  layer = "fetch"
) {
  tibble::tibble(
    code = code,
    severity = severity,
    layer = layer,
    subject_type = "source",
    subject_ref = sitemap_subject_ref(child_url),
    message = message,
    evidence = list(finding_evidence(excerpt = child_url)),
    is_strict_only = FALSE
  )
}

# A nested index's entries with no loc, or a blank one: no schema check runs
# on a nested index, so the XSD check a submitted index gets is run on its
# `full` document and on the `stripped` one, without those entries
# (index_note_missing_locs(), R/index-expansion.R). The rows of `full` that
# `stripped` lacks, by code, ref, message and evidence, are what the entries
# cause in that check: never the index's other faults, and none when it stops
# at an unknown namespace either way. They are rows the check gives the index
# itself, so findings_dedup() collapses the two when both are submitted
# (SITE-dmpiqaum).
index_nested_missing_loc_findings <- function(docs, index_url) {
  ref <- sitemap_subject_ref(index_url)
  full <- validate_schema(docs$full, ref)
  stripped <- validate_schema(docs$stripped, ref)
  full[!schema_row_keys(full) %in% schema_row_keys(stripped), , drop = FALSE]
}

# One string per schema finding row, from its code, ref, message and evidence.
schema_row_keys <- function(rows) {
  evidence <- vapply(rows$evidence, deparse1, character(1))
  paste(rows$code, rows$subject_ref, rows$message, evidence, sep = "\r")
}

# Construct an index-expansion findings tibble (the same 8-column contract
# subset the other producers emit, with `layer = "index-expansion"`).
index_findings <- function(
  code = character(0),
  severity = character(0),
  subject_type = character(0),
  subject_ref = character(0),
  message = character(0),
  evidence = list(),
  is_strict_only = logical(0)
) {
  n <- length(code)
  tibble::tibble(
    code = as.character(code),
    severity = as.character(severity),
    layer = rep("index-expansion", n),
    subject_type = as.character(subject_type),
    subject_ref = as.character(subject_ref),
    message = as.character(message),
    evidence = if (length(evidence) > 0L) evidence else vector("list", n),
    is_strict_only = as.logical(is_strict_only)
  )
}

# A zero-row index-expansion findings tibble.
empty_index_findings <- function() {
  index_findings()
}

# Build the producer `parts` list for a top-level RSS/Atom feed source. A
# supported dialect (rss2.0 / atom0.3 / atom1.0) is parsed into the faithful row
# schema and protocol-validated exactly like a `urlset`; an unsupported dialect
# (`parse_feed()` raising `sitemapr_unsupported_feed`) falls through to the XML
# branch, which yields UNSUPPORTED_ROOT for its `<feed>`/`<rss>` root.
validate_feed_parts <- function(
  src,
  user_agent,
  limits,
  index_limits,
  policy,
  ruleset = NULL
) {
  parsed <- tryCatch(
    parse_feed(src$bytes, source_sitemap = src$final_url),
    sitemapr_unsupported_feed = function(cnd) NULL
  )
  if (is.null(parsed)) {
    return(validate_xml_parts(
      src,
      user_agent,
      limits,
      index_limits,
      policy,
      ruleset
    ))
  }
  record_loc_check(src$layer_sink, NA)
  append_robots_part(
    list(
      validate_engine_format(parsed$variant, src$base, ruleset),
      validate_protocol(
        parsed$rows,
        sitemap_url = src$final_url,
        layer_sink = src$layer_sink,
        subject_ref = src$base,
        byte_size = src$byte_size,
        fetched_at = src$fetched_at,
        source_meta = NULL,
        ruleset = ruleset
      )
    ),
    parsed$rows$loc,
    src$robots_ctx,
    src$base,
    src$page_sink,
    parsed$rows$alternates
  )
}

# Document checks shared by validation and audit. Each caller owns its
# inspection policy and index expansion. Record schema at execution time,
# since the outer source format may just say "gzip".
validate_xml_document <- function(xml, src, ruleset = NULL) {
  if (is.na(schema_root_kind(xml$kind))) {
    meta <- source_meta(unsupported_root = xml$kind)
    return(list(validate_classification(meta, src$base)))
  }

  layer_sink_record(src$layer_sink, "schema")
  schema <- validate_schema(xml$doc, src$base)
  record_loc_check(src$layer_sink, TRUE)
  no_loc <- missing_loc_findings(xml$missing_locs, src$base)
  if (identical(xml$kind, "sitemapindex")) {
    return(list(schema, no_loc))
  }

  replay_xml_warnings(xml)
  list(
    schema,
    no_loc,
    validate_protocol(
      xml$rows,
      sitemap_url = src$final_url,
      layer_sink = src$layer_sink,
      subject_ref = src$base,
      byte_size = src$byte_size,
      fetched_at = src$fetched_at,
      source_meta = NULL,
      ruleset = ruleset
    )
  )
}

# Build the producer parts for a resolved XML source.
validate_xml_parts <- function(
  src,
  user_agent,
  limits,
  index_limits,
  policy,
  ruleset = NULL
) {
  xml <- sitemap_xml_document(src$bytes, src$final_url)
  parts <- validate_xml_document(xml, src, ruleset)
  if (identical(xml$kind, "urlset")) {
    return(append_robots_part(
      parts,
      xml$rows$loc,
      src$robots_ctx,
      src$base,
      src$page_sink,
      xml$rows$alternates
    ))
  }
  if (!identical(xml$kind, "sitemapindex")) {
    return(parts)
  }

  # sitemapindex: schema + bounded expansion. The expansion problems become
  # INDEX_* findings; unsupported-dialect feed children become UNSUPPORTED_FEED
  # (supported feeds parse into rows); the rows gathered from leaf children
  # (urlset/text/feed) feed the protocol layer.
  validate_index_parts(
    src,
    parts,
    xml$children,
    user_agent,
    limits,
    index_limits,
    policy,
    ruleset
  )
}

# Assemble the producer parts for a `sitemapindex` root. A local index has no
# origin URL to fetch children from, so expansion only runs for a URL source.
validate_index_parts <- function(
  src,
  parts,
  children,
  user_agent,
  limits,
  index_limits,
  policy,
  ruleset = NULL
) {
  # Index-entry <lastmod> and <loc> are document-local, so they are judged
  # before the expansion gate below: a local index has no origin to fetch
  # children from, but its own field values are right here and stay reportable.
  # The <loc> pass also runs pre-dedup, so a child listed twice is reported
  # before expansion silently collapses it.
  parts <- c(
    parts,
    list(
      checked_index_lastmod(children, src),
      validate_index_locs(children, src$base, ruleset)
    )
  )
  if (is.na(src$final_url)) {
    record_local_index_loc_check(src$layer_sink, children)
    return(parts)
  }

  ex <- expand_index(
    src$final_url,
    children,
    depth = 0L,
    user_agent = user_agent,
    limits = index_limits,
    net_limits = limits,
    policy = policy
  )

  issues <- index_findings_from_problems(ex$problems, src$base, ex$child_codes)
  parts[[length(parts) + 1L]] <- issues
  parts[[length(parts) + 1L]] <- index_missing_loc_findings(ex$missing_locs)
  record_index_loc_check(src$layer_sink, ex, issues)

  parts[[length(parts) + 1L]] <- index_child_scope_findings(
    src$final_url,
    children$loc,
    src$base,
    ruleset
  )

  # Check recognized dialects once per source, independently of URL rows.
  for (feed in ex$feeds) {
    finding <- validate_engine_format(
      feed$variant,
      sitemap_subject_ref(feed$url),
      ruleset
    )
    if (nrow(finding) > 0L) {
      # The index's submission and verification do not extend to its child.
      finding$context <- list(unclass(ruleset_context_for_child()))
      parts[[length(parts) + 1L]] <- finding
    }
  }

  # A child sniffed as a feed but rejected by parse_feed() (unsupported dialect)
  # -> one UNSUPPORTED_FEED per child via the source_meta/classification path.
  feeds <- index_feed_children(ex$problems)
  if (length(feeds) > 0L) {
    parts[[length(parts) + 1L]] <- validate_classification(
      source_meta(feed_children = feeds),
      src$base
    )
  }

  if (nrow(ex$rows) > 0L) {
    parts <- c(
      parts,
      index_protocol_parts(
        ex$rows,
        ex$sources,
        src$base,
        src$robots_ctx,
        ruleset,
        src$page_sink,
        src$layer_sink
      )
    )
  }
  record_index_checks(src$layer_sink, ex, issues, src$base)
  parts
}

# Child URLs the expander sniffed as a feed but `parse_feed()` rejected as an
# unsupported dialect (recorded as a `"feed"`-category expansion problem). These
# drive one UNSUPPORTED_FEED finding each. A SUPPORTED feed child is parsed into
# rows like any leaf and never appears here.
index_feed_children <- function(problems) {
  if (is.null(problems) || nrow(problems) == 0L) {
    return(character(0))
  }
  is_feed <- as.character(problems$category) == "feed"
  as.character(problems$subject_ref[is_feed])
}

index_source_row <- function(sources, sitemap_url) {
  if (is.null(sources) || nrow(sources) == 0L || is.na(sitemap_url)) {
    return(NULL)
  }
  i <- match(sitemap_url, as.character(sources$final_url))
  if (is.na(i)) {
    return(NULL)
  }
  sources[i, , drop = FALSE]
}

index_source_byte_size <- function(source) {
  if (is.null(source) || nrow(source) == 0L) {
    return(NA_real_)
  }
  # `source_metadata()$bytes` records the fetched body size. For gzip children
  # that is the compressed size, while the protocol limit is uncompressed.
  if (identical(as.character(source$format)[[1L]], "gzip")) {
    return(NA_real_)
  }
  as.numeric(source$bytes[[1L]])
}

index_protocol_parts <- function(
  rows,
  sources,
  fallback_base,
  robots_ctx = NULL,
  ruleset = NULL,
  page_sink = NULL,
  layer_sink = NULL
) {
  if (is.null(rows) || nrow(rows) == 0L) {
    return(list())
  }

  sitemap_url <- as.character(rows$source_sitemap)
  known <- !is.na(sitemap_url) & nzchar(sitemap_url)
  if (!any(known)) {
    return(append_robots_part(
      list(validate_protocol(
        rows,
        sitemap_url = NA_character_,
        subject_ref = fallback_base,
        layer_sink = layer_sink,
        byte_size = NA_real_,
        fetched_at = NA,
        source_meta = NULL,
        ruleset = ruleset
      )),
      rows$loc,
      robots_ctx,
      fallback_base,
      page_sink,
      rows$alternates
    ))
  }

  groups <- split(which(known), sitemap_url[known], drop = TRUE)
  parts <- list()
  for (i in seq_along(groups)) {
    child_url <- names(groups)[[i]]
    child_base <- sitemap_subject_ref(child_url)
    child_source <- index_source_row(sources, child_url)
    child_rows <- rows[groups[[i]], , drop = FALSE]
    parts[[length(parts) + 1L]] <- validate_protocol(
      child_rows,
      sitemap_url = child_url,
      subject_ref = child_base,
      layer_sink = layer_sink,
      byte_size = index_source_byte_size(child_source),
      fetched_at = NA,
      source_meta = NULL,
      ruleset = ruleset
    )
    parts <- append_robots_part(
      parts,
      child_rows$loc,
      robots_ctx,
      child_base,
      page_sink,
      child_rows$alternates
    )
  }
  parts
}

# Keep the index child's code and the submitted source's finding in sync.
source_failure_code <- function(cnd) {
  if (inherits(cnd, "sitemapr_text_parse_error")) {
    "UNSUPPORTED_FORMAT"
  } else if (inherits(cnd, "sitemapr_empty_archive")) {
    "UNSUPPORTED_MALFORMED_ARCHIVE"
  } else {
    fetch_failure_code(cnd)
  }
}

# Scalar validate_sitemap() still propagates these conditions. Audits and
# batched validation report them on the source as submitted.
validate_failure_finding <- function(source, cnd) {
  code <- source_failure_code(cnd)
  subject <- source$normalized_url[[1L]]
  ref <- sitemap_subject_ref(subject)
  if (code == "UNSUPPORTED_FORMAT") {
    # The rawToChar() parent can quote the entire body.
    detail <- rlang::cnd_message(cnd, inherit = FALSE)
    return(classification_source_finding(code, ref, detail, excerpt = detail))
  }
  if (code == "UNSUPPORTED_MALFORMED_ARCHIVE") {
    # No individual member to name, as for a truncated tar.
    return(archive_malformed_part(cnd, list(base = ref))$finding)
  }
  tibble::tibble(
    code = code,
    severity = "fatal",
    layer = "fetch",
    subject_type = "source",
    subject_ref = ref,
    message = sprintf(
      "Submitted sitemap source %s failed: %s",
      subject,
      conditionMessage(cnd)
    ),
    evidence = list(finding_evidence(excerpt = subject)),
    is_strict_only = FALSE
  )
}

# The fetch code for a condition that ended a source's fetch: the specific
# refusal, timeout and body-ceiling codes, else FETCH_FAILED (a non-2xx status,
# a transport failure, a URL ssrfr could not parse). A fetch the policy
# refused, a downgrade under "strict" included, is FETCH_SSRF_BLOCKED, never a
# defect of the sitemap (ADR-013 §3; fetch_policy_refusal()). NULL, a fetch
# that returned a non-2xx record without aborting, is FETCH_FAILED too. Every
# one is `fatal`.
fetch_failure_code <- function(cnd) {
  if (fetch_policy_refusal(cnd)) {
    "FETCH_SSRF_BLOCKED"
  } else if (inherits(cnd, "sitemapr_timeout")) {
    "FETCH_TIMEOUT"
  } else if (inherits(cnd, "sitemapr_body_ceiling")) {
    "FETCH_BODY_CEILING_EXCEEDED"
  } else {
    "FETCH_FAILED"
  }
}

# Widen the public robots argument to a `robots_context()`. Two shapes reach
# here: the historical `robots_user_agent=` string — a bare matcher user-agent,
# widened onto the Google policy/matcher defaults, which is what every
# string-taking entry point has always meant — and, since SITE-fsawklnl, a
# context object built by the caller, which passes through with all three axes
# intact.
as_robots_context <- function(x) {
  if (inherits(x, "sitemapr_robots_context")) {
    return(x)
  }
  robots_context(product_token = x)
}

# Resolve the robots context for a call, or NULL when the robots allow/disallow
# check is not active. Returns NULL when `check_robots` is FALSE. When
# `check_robots` is TRUE but the optional `robotstxtr` engine is not installed,
# this signals a classed warning naming the install command (the absence is a
# setup fact about the user's machine, NOT a finding about the sitemap) and
# returns NULL so validation proceeds with every other layer unaffected. An
# engine that IS installed but reports an incompatible contract aborts instead
# (robotstxtr_engine_contract()): wrong matcher semantics would silently corrupt
# robots findings, which is worse than failing.
#
# The context is built only AFTER those gates, so its axis validation reads the
# installed sibling's published value sets rather than being skipped.
resolve_robots_context <- function(check_robots, robots) {
  if (!isTRUE(check_robots)) {
    return(NULL)
  }
  if (!robotstxtr_available()) {
    rlang::warn(
      sprintf(
        paste0(
          "robots allow/disallow check skipped: the optional 'robotstxtr' ",
          "package is not installed. Install it with %s."
        ),
        robotstxtr_install_hint()
      ),
      class = "sitemapr_robots_unavailable"
    )
    return(NULL)
  }
  robotstxtr_engine_contract()
  as_robots_context(robots)
}

# A page-inspection loc sink: a mutable env accumulating every advertised loc
# and the sitemap base that advertised it, across every source of a validate
# call, so batch-wide page inspection (E.1f) fetches the union of the call's
# deduped locs and anchors each transport finding to its advertising
# subject_ref. Created only when `inspect_pages = TRUE`; NULL otherwise.
page_sink_new <- function() {
  sink <- new.env(parent = emptyenv())
  sink$loc <- character(0)
  sink$base <- character(0)
  # Parallel to loc/base: the sitemap-DECLARED hreflang alternates for that
  # advertising occurrence (the row's `alternates` list-column entry, or NULL
  # when the source declares none / carries no such column). Consumed by the
  # E.4 page-hreflang reconciliation; ignored by transport / canonical.
  sink$alt <- list()
  # Parallel to loc: the entry URL of the source that advertised it, NA for a
  # local file. Set per source by page_sink_set_origin(); page inspection
  # sends credentials only to a page on one of these origins (SITE-ksiytozz).
  # Until a source sets it, the origin is "", which matches no page: a loc
  # recorded without one fails closed.
  sink$origin <- character(0)
  sink$current_origin <- ""
  # The per-source robots facts objects this call evaluated (E.3b). They ride
  # the PAGE sink rather than a sink of their own because the §5.4 synthesis is
  # the only consumer and it runs only when page inspection is on — so a
  # NULL sink (inspect_pages = FALSE) already means "never recorded", and no
  # call site has to thread a second argument.
  sink$robots <- list()
  sink
}

# Name the entry URL whose locs the sink records next. A no-op when page
# inspection is off (NULL sink).
page_sink_set_origin <- function(sink, origin) {
  if (!is.null(sink)) {
    sink$current_origin <- origin
  }
  invisible(NULL)
}

# Record one source's evaluated robots facts into the sink. A no-op when page
# inspection is off (NULL sink) or the robots check is inactive (NULL facts),
# so neither the inspect_pages = FALSE path nor the check_robots = FALSE path
# changes.
page_sink_add_robots <- function(sink, facts) {
  if (is.null(sink) || is.null(facts)) {
    return(invisible(NULL))
  }
  sink$robots[[length(sink$robots) + 1L]] <- facts
  invisible(NULL)
}

# The call-wide consultable robots facts, or NULL when nothing was evaluated.
page_sink_robots_facts <- function(sink) {
  if (is.null(sink)) {
    return(NULL)
  }
  robots_facts_merge(sink$robots)
}

# Record advertised `locs` (from the same rows-bearing branch that feeds the
# robots check) into the sink, tagged with the advertising sitemap `base`. A
# no-op when `sink` is NULL, so the byte-identical inspect_pages = FALSE path is
# untouched. Blank/NA locs are dropped; page_inspection_dedup() drops any
# remaining non-http(s)/unparseable ones from eligibility.
page_sink_add <- function(sink, locs, base, alternates = NULL) {
  if (is.null(sink)) {
    return(invisible(NULL))
  }
  locs <- as.character(locs)
  keep <- !is.na(locs) & nzchar(locs)
  locs <- locs[keep]
  if (length(locs) == 0L) {
    return(invisible(NULL))
  }
  # The declared-alternates list runs parallel to the RAW loc vector (a row per
  # advertised URL); subset it by the same keep mask so it stays aligned. A
  # source without an `alternates` column (text sitemaps) contributes NULLs.
  alts <- if (is.null(alternates)) {
    vector("list", length(locs))
  } else {
    as.list(alternates)[keep]
  }
  sink$loc <- c(sink$loc, locs)
  sink$base <- c(sink$base, rep(base, length(locs)))
  sink$origin <- c(sink$origin, rep(sink$current_origin, length(locs)))
  sink$alt <- c(sink$alt, alts)
  invisible(NULL)
}

# Append a robots-layer producer part for the advertised `locs` to `parts` when
# the robots check is active (`robots_ctx` non-NULL), and record the same locs
# into the page-inspection `sink` when one is active. The sink record runs
# regardless of the robots check (page inspection is independent of it); both
# are no-ops when their gate is NULL, so the rows-bearing branches can call this
# unconditionally and the inspect_pages = FALSE path stays byte-identical.
append_robots_part <- function(
  parts,
  locs,
  robots_ctx,
  base,
  sink = NULL,
  alternates = NULL
) {
  page_sink_add(sink, locs, base, alternates)
  if (is.null(robots_ctx)) {
    return(parts)
  }
  # One evaluation, two consumers (E.1b): the ROBOTS_* findings for this source
  # and — via the sink — the call-wide decision the §5.4 trap synthesis
  # consults. The findings half is byte-identical to the former
  # `validate_robots()` call.
  part <- robots_part(locs, robots_ctx, base)
  page_sink_add_robots(sink, part$facts)
  parts[[length(parts) + 1L]] <- part$findings
  parts
}

# Validate one normalized source record. This is the former scalar
# validate_sitemap() body, factored so batched calls can continue per source.
validate_sitemap_source <- function(
  source,
  mode,
  user_agent,
  limits,
  index_limits,
  policy,
  robots_ctx = NULL,
  ruleset = NULL,
  page_sink = NULL
) {
  policy <- request_policy_pin(policy, source)
  page_sink_set_origin(
    page_sink,
    if (validation_target(source)$is_local) NA_character_ else policy$origin_url
  )
  # A corrupt/truncated gzip stream (the `.xml.gz`/`.txt.gz` case, or a
  # `.tar.gz` with a bad outer gzip) makes source resolution raise; catch it and
  # surface UNSUPPORTED_MALFORMED_GZIP rather than propagating the condition. A
  # genuine transport / SSRF / HTTP failure still propagates.
  src <- tryCatch(
    resolve_validation_source(source, user_agent, limits, policy),
    sitemapr_decompression_error = function(cnd) {
      list(
        kind = "malformed-gzip",
        base = sitemap_subject_ref(source$normalized_url[[1L]]),
        cnd = cnd
      )
    }
  )
  # The robots allow/disallow check rides on the resolved source so each
  # rows-bearing branch can feed the advertised `<loc>`s to validate_robots()
  # without a threaded argument (NULL = check inactive). The page-inspection
  # sink rides the same way: each rows-bearing branch records its advertised
  # locs into it via append_robots_part (NULL = page inspection off).
  src$robots_ctx <- robots_ctx
  src$page_sink <- page_sink
  # The run manifest rides along the same way (R/layers-run.R): the branches
  # record the layers they exercise, and the stamp is attached to this source's
  # contract below. Always created — recording is cheap and the stamp is omitted
  # when nothing was recorded.
  layer_sink <- layer_sink_new()
  src$layer_sink <- layer_sink

  parts <- if (identical(src$kind, "malformed-gzip")) {
    record_unread_archive(layer_sink, source, src$cnd)
    list(decompression_source_finding(
      "UNSUPPORTED_MALFORMED_GZIP",
      src$base,
      conditionMessage(src$cnd)
    ))
  } else if (identical(src$kind, "archive")) {
    validate_archive_parts(src, ruleset)
  } else if (identical(src$format, "html")) {
    list(validate_classification(source_meta(html_masquerade = TRUE), src$base))
  } else if (identical(src$format, "text")) {
    lines <- text_sitemap_lines(src$bytes)
    append_robots_part(
      list(validate_text_lines(lines, src$base)),
      text_sitemap_locs(lines),
      src$robots_ctx,
      src$base,
      src$page_sink
    )
  } else if (identical(src$format, "feed")) {
    xml_parts_or_format_finding(
      validate_feed_parts(
        src,
        user_agent,
        limits,
        index_limits,
        policy,
        ruleset
      ),
      src$base
    )
  } else {
    xml_parts_or_format_finding(
      validate_xml_parts(
        src,
        user_agent,
        limits,
        index_limits,
        policy,
        ruleset
      ),
      src$base
    )
  }

  # The encoding signals (§3) are read from the source BYTES and are likewise
  # independent of how the document parsed, so they are appended once here for
  # the same reason: wiring them into the per-format branches would reach only
  # the branches that build a source_meta() today (unsupported root, HTML
  # masquerade, feed children) and would miss the ordinary urlset entirely.
  parts <- append_encoding_part(parts, src)

  # The document-level robots check (§0.6) is independent of how the document
  # parsed — a sitemap at a Disallow-ed path is a defect whether it is a valid
  # urlset, an HTML masquerade or a corrupt gzip — so it is appended once here
  # rather than inside the per-format branches. It evaluates the source's OWN
  # url, which costs one extra robots.txt fetch per source on the opt-in
  # check_robots path; robotstxtr holds no cross-call cache.
  parts <- append_robots_sitemap_part(
    parts,
    as.character(source$normalized_url)[[1L]],
    robots_ctx,
    src$base
  )
  # That call is unconditional whenever `robots_ctx` is set, so a non-NULL
  # context is itself proof the robots layer ran — which is the only evidence a
  # clean run (every advertised URL allowed) ever produces.
  if (!is.null(robots_ctx)) {
    layer_sink_record(layer_sink, "robots")
  }

  out <- layer_sink_stamp(assemble_findings(parts, mode, ruleset), layer_sink)
  stamp_source_checks(out, src, mode)
}

# Append the encoding-conflict part for a resolved source. Only a "document"
# source has bytes to read: the malformed-gzip branch never inflated any, and an
# archive's encoding is a per-member property, reported by
# `archive_member_encoding_findings()`.
append_encoding_part <- function(parts, src) {
  if (!identical(src$kind, "document")) {
    return(parts)
  }
  parts[[length(parts) + 1L]] <- encoding_findings(
    src$bytes,
    src$charset,
    src$base
  )
  parts
}

# Append the document-level robots part for the source's own url, or leave
# `parts` untouched when the robots check is inactive (`robots_ctx` NULL).
append_robots_sitemap_part <- function(parts, sitemap_url, robots_ctx, base) {
  if (is.null(robots_ctx)) {
    return(parts)
  }
  parts[[length(parts) + 1L]] <- validate_robots_sitemap(
    sitemap_url,
    robots_ctx,
    base
  )
  parts
}

# Dedup keeps the first row. When a feed was also submitted directly, put
# its own format finding ahead of the one discovered through an index.
# Only a direct finding carries the call's context (unless both are equal).
prefer_submitted_feed_format <- function(findings, ruleset) {
  feeds <- which(findings$code == "ENGINE_UNSUPPORTED_SITEMAP_FORMAT")
  if (length(feeds) < 2L) {
    return(findings)
  }
  direct <- vapply(
    findings$context[feeds],
    identical,
    logical(1L),
    y = unclass(ruleset$context)
  )
  rows <- seq_len(nrow(findings))
  rows[feeds] <- c(feeds[direct], feeds[!direct])
  findings[rows, , drop = FALSE]
}

# Row-bind already assembled findings contracts from per-source validation. The
# per-source contracts are already stamped with the additive columns when an
# engine `ruleset` is active, so the column set widens to match; the baseline
# (`ruleset = NULL`) path keeps the pinned ten columns unchanged.
combine_findings_contracts <- function(parts, ruleset = NULL) {
  checks <- do.call(rbind, lapply(parts, findings_source_checks))
  out <- combine_findings_rows(parts, ruleset)
  attr(out, "source_checks") <- checks
  attr(out, "archive_encoding") <- archive_encoding_union(parts)
  covered <- unlist(lapply(parts, findings_loc_check))
  if (!is.null(covered)) {
    attr(out, "loc_check") <- loc_check_union(covered)
  }
  out
}

combine_findings_rows <- function(parts, ruleset) {
  # Unioned from the UNFILTERED parts, and before the re-impose below: the
  # zero-row drop that follows would discard the stamp of a source that ran a
  # layer cleanly, which is precisely the run this manifest exists to describe.
  # A layer one source exercised was exercised by the call as a whole.
  layers_run <- findings_layers_run_union(parts)
  parts <- parts[vapply(parts, nrow, integer(1L)) > 0L]
  if (length(parts) == 0L) {
    return(findings_stamp_layers(
      findings_stamp_ruleset(empty_findings_contract(), ruleset),
      layers_run
    ))
  }
  findings <- do.call(rbind, parts)
  if (!is.null(ruleset)) {
    findings <- prefer_submitted_feed_format(findings, ruleset)
  }
  findings <- findings_dedup(findings)
  findings <- findings_sort(findings)
  cols <- names(empty_findings_contract())
  if (!is.null(ruleset)) {
    cols <- c(cols, findings_additive_cols())
  }
  findings <- findings[, cols, drop = FALSE]
  out <- tibble::new_tibble(findings, nrow = nrow(findings))
  # `[` and new_tibble() drop both stamps; the engine half is re-read from the
  # argument rather than unioned, because every part of one call shares it.
  findings_stamp_layers(findings_stamp_ruleset_run(out, ruleset), layers_run)
}

# Validate multiple normalized source records, converting source-level failures
# into findings so successful sources still contribute rows.
validate_sitemap_batch <- function(
  sources,
  mode,
  user_agent,
  limits,
  index_limits,
  policy,
  robots_ctx = NULL,
  ruleset = NULL,
  page_sink = NULL
) {
  parts <- list()
  for (i in seq_len(nrow(sources))) {
    source <- sources[i, , drop = FALSE]
    parts[[length(parts) + 1L]] <- tryCatch(
      suppressWarnings(
        validate_sitemap_source(
          source,
          mode,
          user_agent,
          limits,
          index_limits,
          policy,
          robots_ctx,
          ruleset,
          page_sink
        )
      ),
      error = function(cnd) {
        failed_source_findings(source, cnd, mode, ruleset)
      }
    )
  }
  combine_findings_contracts(parts, ruleset)
}

# Build the engine-aware ruleset spec threaded through the pipeline to the
# findings assembler, or NULL for the baseline path. The baseline
# `"sitemaps.org"` returns NULL so the schema-v1 ten-column contract is emitted
# unchanged (no additive columns, ADR-009 §5/§6); an engine overlay returns the
# selected ruleset, its published revision, and the per-source context, stamped
# by the assembler as the four additive columns.
findings_ruleset_spec <- function(sitemap_ruleset, context) {
  if (identical(sitemap_ruleset, "sitemaps.org")) {
    return(NULL)
  }
  list(
    ruleset = sitemap_ruleset,
    ruleset_revision = ruleset_revision(sitemap_ruleset),
    context = context
  )
}

# The one implementation behind every exported validate_sitemap*() entry point.
# They differ ONLY in what they resolve for two arguments — the engine `ruleset`
# spec (NULL on the baseline) and the `robots` carrier (a matcher user-agent
# string or a `robots_context()`) — so the pipeline lives here once instead of
# being copied per entry point.
#
# `mode` / `page_mode` are match.arg()ed by the callers, not here: their
# defaults are the choice vectors themselves, which only the exported signature
# can express.
validate_sitemap_core <- function(
  x,
  mode,
  user_agent,
  limits,
  index_limits,
  policy,
  check_robots,
  robots,
  ruleset,
  inspect_pages,
  page_sample,
  page_mode,
  page_budget,
  page_user_agent
) {
  sources <- sitemap_public_source_records(x)
  if (is.null(index_limits)) {
    index_limits <- index_limits()
  }
  robots_ctx <- resolve_robots_context(check_robots, robots)
  # The page-inspection sink is created ONLY when inspect_pages is on; it stays
  # NULL otherwise so the loc-gathering plumbing is a strict no-op and the
  # result is byte-identical to a call without page inspection.
  page_sink <- if (isTRUE(inspect_pages)) page_sink_new() else NULL

  base <- if (length(x) == 1L) {
    validate_sitemap_source(
      sources[1L, , drop = FALSE],
      mode = mode,
      user_agent = user_agent,
      limits = limits,
      index_limits = index_limits,
      policy = policy,
      robots_ctx = robots_ctx,
      ruleset = ruleset,
      page_sink = page_sink
    )
  } else {
    validate_sitemap_batch(
      sources,
      mode = mode,
      user_agent = user_agent,
      limits = limits,
      index_limits = index_limits,
      policy = policy,
      robots_ctx = robots_ctx,
      ruleset = ruleset,
      page_sink = page_sink
    )
  }

  if (!isTRUE(inspect_pages)) {
    return(base)
  }
  # The page-layer findings are assembled + combined under the SAME `ruleset` as
  # the base result, so an engine overlay's provenance / context columns
  # (ADR-009 §5.2/§5.3) engage over the transport / canonical / hreflang page
  # findings too rather than emitting as generic baseline diagnostics.
  page_inspection_finalize(
    base = base,
    sink = page_sink,
    mode = mode,
    ruleset = ruleset,
    budget = page_budget,
    sample_size = page_sample,
    page_mode = page_mode,
    user_agent = page_user_agent,
    limits = limits,
    policy = policy
  )
}

#' Validate a sitemap source against the schema, protocol, and classification
#' rules
#'
#' The public validation entry point. Reads one or more sitemap sources —
#' sitemap URLs or local sitemap files — runs every finding-producer over them
#' (the XSD schema layer, the protocol/semantic layer, the byte-level
#' classification layer, and, for a sitemap index, the bounded index-expansion
#' layer), and assembles the results into the stable findings contract.
#'
#' The source is read once and branched on its sniffed format: an HTML document
#' served where a sitemap was expected yields an `UNSUPPORTED_HTML_MASQUERADE`
#' classification finding; a plain-text sitemap is checked line-by-line; an
#' RSS 2.0 or Atom 0.3/1.0 feed is parsed into rows and protocol-validated; an
#' XML document is dispatched on its root element. An XML root that is neither
#' `urlset` nor `sitemapindex` yields an `UNSUPPORTED_ROOT` finding rather than
#' an error, and a document that cannot be parsed as XML an
#' `UNSUPPORTED_FORMAT` finding. A `urlset` is schema- and protocol-validated;
#' a `sitemapindex` is schema-validated and recursively expanded (cycle-,
#' depth-, and count-capped), with the traversal events surfaced as `INDEX_*`
#' findings.
#'
#' When `x` contains more than one source, inputs are normalized, deduplicated,
#' and capped using the submitted-list source-record policy. Validation
#' reports fetch failures in the fetch layer, text decoding failures in
#' classification, and archives with no regular files in decompression.
#' Other sources still contribute their findings. For a single submitted
#' source, these failures raise classed conditions.
#'
#' When `check_robots = TRUE`, each sitemap-advertised URL is additionally
#' tested against its governing robots.txt (via the optional `robotstxtr`
#' engine), emitting `robots`-layer findings for URLs that are disallowed
#' (`ROBOTS_DISALLOWED`, `warning`) or that cannot be decided because robots.txt
#' would not fetch (`ROBOTS_INDETERMINATE`, `info`). Each distinct origin's
#' robots.txt is fetched once under the SSRF-guarded fetch policy; matching is
#' offline, so every advertised URL is checked with no sampling. The sitemap
#' document's own URL is tested too: a sitemap published at a path its own
#' robots.txt disallows yields `ROBOTS_SITEMAP_DISALLOWED` (`warning`, scoped to
#' the source). When `robotstxtr` is not installed, a classed warning naming the
#' install command is signaled and the check is skipped; every other layer is
#' unaffected.
#'
#' @param mode `"strict"` (the default) or `"non-strict"`. In `non-strict`,
#'   strict-only findings are dropped and schema violations are downgraded to
#'   `warning`; in `strict`, the documented info-to-warning codes are elevated.
#' @param check_robots Logical; when `TRUE`, run the robots.txt allow/disallow
#'   check over the advertised URLs and the sitemap document itself (requires
#'   the optional `robotstxtr` package). Defaults to `FALSE`.
#' @param robots_user_agent The robots.txt group to match against when
#'   `check_robots = TRUE`, e.g. `"*"` (the catch-all group, the default) or a
#'   specific crawler token such as `"Googlebot"`.
#' @param inspect_pages Logical; the master opt-in for per-URL page inspection
#'   (Layer E). When `FALSE` (the default) no page is fetched and the result is
#'   byte-identical to a call without it: the pinned ten-column findings surface
#'   and no `page_coverage` attribute. When `TRUE`, a budgeted, deduplicated,
#'   deterministically-sampled set of the advertised page URLs is fetched and
#'   each fetch's transport outcome maps to at most one `page`-layer finding
#'   (`PAGE_STATUS_ERROR`, `PAGE_STATUS_REDIRECT`, `PAGE_REDIRECT_CHAIN`,
#'   `PAGE_FETCH_FAILED`, `PAGE_SSRF_BLOCKED`); the run's coverage rides the
#'   `page_coverage` attribute (see Value). Network expansion is never
#'   implicit. Page inspection is batch-wide: one budget over the union of the
#'   call's deduped page URLs.
#' @param page_sample Integer sample size for `page_mode = "sample"`: how many
#'   of the deduplicated page URLs to inspect, chosen by a deterministic stable
#'   hash order so re-runs pick the same set. Ignored when `page_mode = "full"`.
#' @param page_mode `"sample"` (inspect `page_sample` deduplicated URLs, the
#'   default) or `"full"` (inspect every deduplicated URL, subject to the
#'   budget caps).
#' @param page_budget A page-inspection budget list: the aggregate caps (max
#'   pages, max requests/hops, max aggregate bytes, per-page body cap, max wall
#'   time), each caller-overridable with a safe default. Applies only when
#'   `inspect_pages = TRUE`.
#' @param page_user_agent The HTTP request User-Agent sent when fetching pages
#'   (recorded for the "what did the inspector see" caveat; distinct from a
#'   robots product token). Defaults to sitemapr's inspector UA.
#' @inheritParams read_sitemap
#' @return The findings tibble described in `docs/findings-contract.md`: the
#'   columns `code`, `severity`, `layer`, `subject_type`, `subject_ref`,
#'   `message`, `evidence`, `mode`, `is_strict_only`, and `remediation_hint`, in
#'   the contract's stable order. The same source and mode yield a row-for-row
#'   identical tibble across calls. A genuine transport, SSRF, or HTTP failure
#'   raises a classed error condition. When `inspect_pages = TRUE`, the tibble
#'   additionally carries a `page_coverage` attribute (`attr(x,
#'   "page_coverage")`) — a versioned, batch-wide named list reporting what the
#'   run covered (`eligible`, `deduplicated`, `selected`, `attempted`,
#'   `completed`, `partial`, and which caps bit) so a sampled or capped run is
#'   never misread as clean; it is absent when `inspect_pages = FALSE`. The
#'   tibble may also carry a `layers_run` attribute (`attr(x, "layers_run")`) —
#'   a character vector naming validation layers this run exercised whose
#'   execution the result cannot otherwise evidence, so that
#'   [report_sitemap()] can tell "ran and found nothing" from "never ran". It
#'   records `"robots"` for `check_robots = TRUE` (a clean robots run emits no
#'   findings) and `"schema"` when XSD validation ran on the parsed document. It
#'   is a run manifest and not part of the row contract: treat it as advisory,
#'   present only when there was something to record.
#' @export
#' @examples
#' xml <- paste0(
#'   '<urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">',
#'   '<url><loc>https://example.com/</loc>',
#'   '<priority>2.0</priority></url>',
#'   '</urlset>'
#' )
#' path <- tempfile(fileext = ".xml")
#' writeLines(xml, path)
#' validate_sitemap(path, mode = "non-strict")
#'
#' # Validate directly from a sitemap URL.
#' # validate_sitemap("https://example.com/sitemap.xml")
validate_sitemap <- function(
  x,
  mode = c("strict", "non-strict"),
  user_agent = default_user_agent(),
  limits = fetch_limits(),
  index_limits = NULL,
  policy = request_policy(),
  check_robots = FALSE,
  robots_user_agent = "*",
  inspect_pages = FALSE,
  page_sample = 50L,
  page_mode = c("sample", "full"),
  page_budget = page_inspection_budget(),
  page_user_agent = default_user_agent()
) {
  check_user_agent_arg(user_agent, "user_agent")
  check_user_agent_arg(page_user_agent, "page_user_agent")
  validate_sitemap_core(
    x,
    mode = match.arg(mode),
    user_agent = user_agent,
    limits = limits,
    index_limits = index_limits,
    policy = policy,
    check_robots = check_robots,
    robots = robots_user_agent,
    ruleset = NULL,
    inspect_pages = inspect_pages,
    page_sample = page_sample,
    page_mode = match.arg(page_mode),
    page_budget = page_budget,
    page_user_agent = page_user_agent
  )
}

#' @rdname validate_sitemap
#' @export
validate_sitemaps <- function(
  x,
  mode = c("strict", "non-strict"),
  user_agent = default_user_agent(),
  limits = fetch_limits(),
  index_limits = NULL,
  policy = request_policy(),
  check_robots = FALSE,
  robots_user_agent = "*",
  inspect_pages = FALSE,
  page_sample = 50L,
  page_mode = c("sample", "full"),
  page_budget = page_inspection_budget(),
  page_user_agent = default_user_agent()
) {
  check_user_agent_arg(user_agent, "user_agent")
  check_user_agent_arg(page_user_agent, "page_user_agent")
  validate_sitemap(
    x,
    mode = mode,
    user_agent = user_agent,
    limits = limits,
    index_limits = index_limits,
    policy = policy,
    check_robots = check_robots,
    robots_user_agent = robots_user_agent,
    inspect_pages = inspect_pages,
    page_sample = page_sample,
    page_mode = page_mode,
    page_budget = page_budget,
    page_user_agent = page_user_agent
  )
}

# Resolve which of the two robots-axis surfaces a ruleset call is using, and
# return the carrier `validate_sitemap_core()` wants. Both reach the same axis:
# `robots_user_agent=` is the string shorthand that widens onto the Google
# defaults, `robots_context=` is the explicit three-axis carrier.
#
# Supplying both is refused rather than silently ranked. The two disagree in
# general — a "Bingbot" string still widens onto the GOOGLE policy and matcher,
# while a context names all three axes — so any precedence rule would leave the
# caller unable to tell from the call which one decided the findings, which is
# the ambiguity the context surface exists to remove.
#
# The conflict is detected by VALUE, not by missing(): `validate_sitemaps_*()`
# delegates by forwarding every argument explicitly, so nothing is ever missing
# in the inner call.
resolve_ruleset_robots_axis <- function(robots_context, robots_user_agent) {
  if (is.null(robots_context)) {
    return(robots_user_agent)
  }
  if (!inherits(robots_context, "sitemapr_robots_context")) {
    robots_context_reject(
      "`robots_context` must be a `robots_context()` object or NULL."
    )
  }
  if (!identical(robots_user_agent, "*")) {
    robots_context_reject(
      paste0(
        "`robots_context` and `robots_user_agent` both select the robots ",
        "axis; supply one. `robots_user_agent` is the string shorthand that ",
        "widens onto the Google policy and matcher, so it cannot refine a ",
        "context that already names all three axes."
      )
    )
  }
  robots_context
}

#' Validate a sitemap under an engine-aware ruleset (ADR-009)
#'
#' The versioned, engine-aware entry point parallel to [validate_sitemap()]. It
#' runs the identical validation pipeline (the XSD schema, protocol/semantic,
#' byte-level classification, and bounded index-expansion layers), then, when an
#' engine overlay is selected, augments the findings tibble with the additive
#' schema-v2 columns (`docs/decisions/ADR-009-per-engine-validation-profiles.md`
#' §5/§6, `docs/findings-contract.md` "Per-engine ruleset extension").
#'
#' Backwards compatibility is preserved by construction (ADR-009 §5): a baseline
#' call (`sitemap_ruleset = "sitemaps.org"`, the default) returns exactly the
#' pinned ten-column schema-v1 result, byte-identical to [validate_sitemap()].
#' The four additive columns appear **only** for an explicit engine overlay
#' (`"google"` / `"bing"` / `"yandex"`); there is deliberately no `profile=`
#' argument on [validate_sitemap()] and no silent default switch to an engine.
#'
#' This slice fixes the engine-aware carrier and the additive schema; no
#' per-engine evaluators exist yet, so every finding produced under an overlay
#' is a reused baseline code and carries `provenance = "inherited_protocol"` (an
#' ADR-009 §0 executable class). Later slices override the provenance per code.
#'
#' Per-URL page inspection (`inspect_pages = TRUE`) works exactly as in
#' [validate_sitemap()], except the transport / canonical / hreflang page
#' findings are assembled under the selected `sitemap_ruleset` too: under an
#' engine overlay they carry the same additive schema-v2 columns as the base
#' findings, so the per-engine provenance / context (ADR-009 §5.2/§5.3) engages
#' over the page layer rather than emitting as generic baseline diagnostics. As
#' in [validate_sitemap()], `inspect_pages = FALSE` is byte-identical to a call
#' without the argument.
#'
#' This is the engine-aware entry point, and it carries **both** engine-aware
#' axes: pass `robots_context =` to select an engine's robots semantics in the
#' same call (SITE-otfmeyqx). The two axes stay independent as ADR-009 §1
#' requires — neither is derived from the other, so a Bing sitemap ruleset with
#' a Yandex robots context is a legal and honored pair — but they are no longer
#' mutually exclusive, and a combined call runs the pipeline once rather than
#' fetching everything twice. Each axis governs its own columns: the additive
#' ruleset columns appear only under an engine overlay, and `robots_context`
#' appears only when an explicit robots context is supplied. Use
#' [validate_sitemap_robots()] when you want the robots axis alone.
#'
#' @param sitemap_ruleset The engine ruleset to validate under; one of
#'   [sitemap_rulesets()] (baseline `"sitemaps.org"` first, the default). The
#'   baseline emits the schema-v1 result; an engine overlay adds the additive
#'   columns.
#' @param context A per-source validation context from [ruleset_context()] (the
#'   four independent ADR-009 §1 axes). Carried into the `context` list-column
#'   of the additive result. Ignored on the baseline path (which emits no
#'   additive columns). This is the RULESET context; the robots context is the
#'   separate `robots_context` argument, and passing one where the other belongs
#'   is rejected rather than silently accepted.
#' @param robots_context A robots evaluation context from [robots_context()] or
#'   [robots_context_preset()], or `NULL` (the default) to leave the robots axis
#'   as [validate_sitemap()] treats it. Supplying one runs the robots layer by
#'   construction — as in [validate_sitemap_robots()], the context IS the
#'   request, so `check_robots` need not also be set — and appends the
#'   `robots_context` list-column. It cannot be combined with a non-default
#'   `robots_user_agent`: that argument is the string shorthand for the same
#'   axis, and honoring both would make it ambiguous which one decided the
#'   findings.
#' @inheritParams validate_sitemap
#' @return The findings tibble of [validate_sitemap()]. Under the baseline
#'   `sitemap_ruleset` it is exactly the pinned ten columns; under an engine
#'   overlay it additionally carries `ruleset` (character), `ruleset_revision`
#'   (character), `context` (a list-column of the context object as a named
#'   list), and `provenance` (character, per finding), appended in that order
#'   after the ten pinned columns. The same source, mode, ruleset, and context
#'   yield a row-for-row identical tibble across calls. An engine overlay also
#'   stamps a `ruleset_run` attribute (`attr(x, "ruleset_run")`) naming the
#'   selected ruleset, so [report_sitemap()] can tell an engine-gated check that
#'   ran and passed from one this call could never reach — the `ruleset` column
#'   answers that per row, and a clean run has no rows. Like `layers_run` it is
#'   a run manifest and not part of the row contract; the baseline path stamps
#'   nothing. Supplying `robots_context` appends one further list-column,
#'   `robots_context`, last — after the additive ruleset columns when both axes
#'   are selected. Because each axis governs its own columns, a baseline call
#'   carrying a robots context returns exactly [validate_sitemap_robots()]'s
#'   result for the same context.
#' @seealso [validate_sitemap()] for the baseline entry point,
#'   [validate_sitemap_robots()] for the robots axis alone,
#'   [sitemap_rulesets()] for the ruleset value set, [ruleset_context()] for
#'   the per-source context axes, and [robots_context()] for the robots axes.
#' @export
#' @examples
#' xml <- paste0(
#'   '<urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">',
#'   '<url><loc>https://example.com/</loc></url>',
#'   '</urlset>'
#' )
#' path <- tempfile(fileext = ".xml")
#' writeLines(xml, path)
#'
#' # Baseline: identical to validate_sitemap().
#' validate_sitemap_ruleset(path, "sitemaps.org")
#'
#' # Engine overlay: adds the additive schema-v2 columns.
#' validate_sitemap_ruleset(path, "google")
#'
#' # Both engine-aware axes in one call, independently chosen.
#' # validate_sitemap_ruleset(
#' #   path, "bing", robots_context = robots_context_preset("yandex")
#' # )
validate_sitemap_ruleset <- function(
  x,
  sitemap_ruleset = sitemap_rulesets(),
  context = ruleset_context(),
  mode = c("strict", "non-strict"),
  user_agent = default_user_agent(),
  limits = fetch_limits(),
  index_limits = NULL,
  policy = request_policy(),
  check_robots = FALSE,
  robots_user_agent = "*",
  robots_context = NULL,
  inspect_pages = FALSE,
  page_sample = 50L,
  page_mode = c("sample", "full"),
  page_budget = page_inspection_budget(),
  page_user_agent = default_user_agent()
) {
  check_user_agent_arg(user_agent, "user_agent")
  check_user_agent_arg(page_user_agent, "page_user_agent")
  sitemap_ruleset <- match.arg(sitemap_ruleset, sitemap_rulesets())
  # Guard the `context` name collision head-on. Two context objects now reach
  # this signature, and before SITE-otfmeyqx a `robots_context()` passed as
  # `context` was accepted in silence: `findings_ruleset_spec()` stores it and
  # the baseline path discards it, so the call "worked" and validated under
  # nothing the caller asked for. Mirrors the check validate_sitemap_robots()
  # has always applied to its own context.
  if (!inherits(context, "sitemapr_ruleset_context")) {
    ruleset_context_reject(
      "`context` must be a `ruleset_context()` object."
    )
  }
  robots <- resolve_ruleset_robots_axis(robots_context, robots_user_agent)
  findings <- validate_sitemap_core(
    x,
    mode = match.arg(mode),
    user_agent = user_agent,
    limits = limits,
    index_limits = index_limits,
    policy = policy,
    # Supplying a robots context IS the request to run the layer, exactly as in
    # validate_sitemap_robots(); `check_robots` stays the switch for the
    # string-shorthand path.
    check_robots = check_robots || !is.null(robots_context),
    robots = robots,
    ruleset = findings_ruleset_spec(sitemap_ruleset, context),
    inspect_pages = inspect_pages,
    page_sample = page_sample,
    page_mode = match.arg(page_mode),
    page_budget = page_budget,
    page_user_agent = page_user_agent
  )
  if (is.null(robots_context)) {
    return(findings)
  }
  findings_add_robots_context(findings, robots_context)
}

#' @rdname validate_sitemap_ruleset
#' @export
validate_sitemaps_ruleset <- function(
  x,
  sitemap_ruleset = sitemap_rulesets(),
  context = ruleset_context(),
  mode = c("strict", "non-strict"),
  user_agent = default_user_agent(),
  limits = fetch_limits(),
  index_limits = NULL,
  policy = request_policy(),
  check_robots = FALSE,
  robots_user_agent = "*",
  robots_context = NULL,
  inspect_pages = FALSE,
  page_sample = 50L,
  page_mode = c("sample", "full"),
  page_budget = page_inspection_budget(),
  page_user_agent = default_user_agent()
) {
  check_user_agent_arg(user_agent, "user_agent")
  check_user_agent_arg(page_user_agent, "page_user_agent")
  validate_sitemap_ruleset(
    x,
    sitemap_ruleset = sitemap_ruleset,
    context = context,
    mode = mode,
    user_agent = user_agent,
    limits = limits,
    index_limits = index_limits,
    policy = policy,
    check_robots = check_robots,
    robots_user_agent = robots_user_agent,
    robots_context = robots_context,
    inspect_pages = inspect_pages,
    page_sample = page_sample,
    page_mode = page_mode,
    page_budget = page_budget,
    page_user_agent = page_user_agent
  )
}

# Surface the call's robots context on the result: one additive list-column
# carrying the EXPANDED axes, appended after the pinned columns. This mirrors
# how the engine-aware entry point surfaces its ruleset context, and it is the
# reason a preset expands rather than re-deriving — a caller can read back
# exactly which product token, policy ruleset and matcher backend produced
# these findings.
#
# Constant across rows by construction: the robots context is a call-level
# choice, unlike `ruleset_context()`, which is a per-SOURCE fact. It is stored
# unclassed, as the ruleset context column is, so the column holds plain named
# lists rather than S3 objects.
findings_add_robots_context <- function(findings, context) {
  findings$robots_context <- rep(list(unclass(context)), nrow(findings))
  findings
}

#' Validate a sitemap under an explicit robots context (sitemap-spec §13.0)
#'
#' The robots-aware entry point parallel to [validate_sitemap()]. It runs the
#' identical validation pipeline with the robots allow/disallow layer **on**,
#' evaluated under a caller-supplied [robots_context()] rather than the bare
#' matcher user-agent [validate_sitemap()] accepts, and appends the context to
#' the result as a `robots_context` list-column.
#'
#' Use it when the robots question is "would *this engine* fetch these URLs".
#' [validate_sitemap()] carries only `robots_user_agent`, a matcher user-agent
#' string that widens onto the Google policy and matcher; this entry point
#' carries all three axes, so the `ROBOTS_DISALLOWED` /
#' `ROBOTS_INDETERMINATE` / `ROBOTS_SITEMAP_DISALLOWED` findings are decided by
#' the selected engine's own status policy and matcher. Under the default
#' `robots_context()` the result is exactly `validate_sitemap(check_robots =
#' TRUE)`, plus the added column.
#'
#' The robots axes are independent of the `sitemap_ruleset` axis (ADR-009 §1):
#' this entry point selects an engine's **robots** semantics and does not
#' select a sitemap ruleset. It returns the baseline schema-v1 result, so the
#' additive per-engine ruleset columns of [validate_sitemap_ruleset()] are not
#' present. To select both axes, call [validate_sitemap_ruleset()] with its
#' `robots_context` argument; independence means the axes are chosen separately,
#' not that they cannot be chosen together. This entry point remains the
#' shorthand for the robots axis alone, and is exactly
#' `validate_sitemap_ruleset(x, "sitemaps.org", robots_context = context)`.
#'
#' A backend the installed `robotstxtr` reports as `capability_unavailable`
#' decides nothing rather than guessing: every advertised URL comes back as
#' `ROBOTS_INDETERMINATE`. The same is true of a product token a bounded
#' matcher backend does not accept — prefer [robots_context_preset()], whose
#' tokens are known-good for their backend.
#'
#' @param context A robots evaluation context from [robots_context()] or
#'   [robots_context_preset()] (the three ADR-009 §1 robots axes). Defaults to
#'   [robots_context()], the Google-default widening `validate_sitemap()` has
#'   always applied. Carried into the `robots_context` list-column of the
#'   result.
#' @inheritParams validate_sitemap
#' @return The findings tibble of [validate_sitemap()] — the pinned ten columns
#'   — plus a `robots_context` list-column of the context as a named list,
#'   appended last. The same source, mode and context yield a row-for-row
#'   identical tibble across calls.
#' @seealso [robots_context()] and [robots_context_preset()] for the carrier,
#'   [validate_sitemap()] for the baseline entry point, and
#'   [validate_sitemap_ruleset()] for the independent sitemap-ruleset axis.
#' @export
#' @examples
#' xml <- paste0(
#'   '<urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">',
#'   '<url><loc>https://example.com/</loc></url>',
#'   '</urlset>'
#' )
#' path <- tempfile(fileext = ".xml")
#' writeLines(xml, path)
#'
#' # A local file advertises a remote URL, so this reaches the network only
#' # when `robotstxtr` is installed; without it the layer warns and skips.
#' # validate_sitemap_robots(path, robots_context_preset("yandex"))
validate_sitemap_robots <- function(
  x,
  context = robots_context(),
  mode = c("strict", "non-strict"),
  user_agent = default_user_agent(),
  limits = fetch_limits(),
  index_limits = NULL,
  policy = request_policy(),
  inspect_pages = FALSE,
  page_sample = 50L,
  page_mode = c("sample", "full"),
  page_budget = page_inspection_budget(),
  page_user_agent = default_user_agent()
) {
  check_user_agent_arg(user_agent, "user_agent")
  check_user_agent_arg(page_user_agent, "page_user_agent")
  if (!inherits(context, "sitemapr_robots_context")) {
    robots_context_reject(
      "`context` must be a `robots_context()` object."
    )
  }
  findings_add_robots_context(
    validate_sitemap_core(
      x,
      mode = match.arg(mode),
      user_agent = user_agent,
      limits = limits,
      index_limits = index_limits,
      policy = policy,
      # On by construction: supplying a robots context IS the request to run
      # the robots layer, so there is no `check_robots` argument to contradict
      # it. An absent `robotstxtr` still warns and skips, as everywhere else.
      check_robots = TRUE,
      robots = context,
      ruleset = NULL,
      inspect_pages = inspect_pages,
      page_sample = page_sample,
      page_mode = match.arg(page_mode),
      page_budget = page_budget,
      page_user_agent = page_user_agent
    ),
    context
  )
}

#' @rdname validate_sitemap_robots
#' @export
validate_sitemaps_robots <- function(
  x,
  context = robots_context(),
  mode = c("strict", "non-strict"),
  user_agent = default_user_agent(),
  limits = fetch_limits(),
  index_limits = NULL,
  policy = request_policy(),
  inspect_pages = FALSE,
  page_sample = 50L,
  page_mode = c("sample", "full"),
  page_budget = page_inspection_budget(),
  page_user_agent = default_user_agent()
) {
  check_user_agent_arg(user_agent, "user_agent")
  check_user_agent_arg(page_user_agent, "page_user_agent")
  validate_sitemap_robots(
    x,
    context = context,
    mode = mode,
    user_agent = user_agent,
    limits = limits,
    index_limits = index_limits,
    policy = policy,
    inspect_pages = inspect_pages,
    page_sample = page_sample,
    page_mode = page_mode,
    page_budget = page_budget,
    page_user_agent = page_user_agent
  )
}
