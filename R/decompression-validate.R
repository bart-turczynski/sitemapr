# Decompression-layer diagnostics (Layer F; docs/findings-contract.md). Internal
# only.
#
# The decompression layer inflates a gzip stream and extracts a bounded local
# `.tar.gz` archive (R/decompress.R, R/parse-archive.R). Those modules signal
# failure as CLASSED CONDITIONS (never findings) so the parse API
# (`read_sitemap()`) can keep its throw-on-malformed contract. This file is the
# validate-flow side of that split: `validate_sitemap()` (Layer F) catches the
# same conditions and turns them into contract-shaped FINDINGS, exactly as the
# classification producers (R/classification-validate.R) turn an unsupported
# root or an HTML masquerade into a finding rather than an error.
#
# The four decompression finding codes (docs/findings-registry.csv):
#   - UNSUPPORTED_MALFORMED_GZIP   (error, subject_type source)          — a
#     corrupt/truncated gzip stream (`sitemapr_decompression_error`).
#   - UNSUPPORTED_MALFORMED_ARCHIVE(error, subject_type archive-member)  — a
#     truncated/garbage tar (`sitemapr_malformed_archive`).
#   - DECOMPRESS_TOO_MANY_FILES    (error, subject_type source)          — the
#     ADR-003 100-file archive cap was exceeded (`sitemapr_archive_limit`,
#     limit == "file_count").
#   - DECOMPRESS_NOT_SITEMAP       (info,  subject_type archive-member)  — an
#     archive member that is not a parseable sitemap was skipped (one per
#     member; archive_outcome_rules maps it from the member's record).
#
# sitemapr keeps its container distinction (gzip vs archive) on the
# `UNSUPPORTED_` axis and adopts the validator's failure-mode codes on the
# `DECOMPRESS_` axis — a net superset, no specificity dropped
# (docs/findings-contract.md, resolved reconciliation).
#
# Like every other producer these emit contract-shaped rows only and never
# assemble: no `mode`, no strict-severity adjustment, no dedup/sort. All carry
# `layer = "decompression"` (findings-contract.md layer vocabulary).

# One source-level decompression finding (`subject_type = "source"`, the
# unfragmented sitemap-URL base) — used for the whole-source failures
# (a malformed gzip stream, the archive file-count cap).
decompression_source_finding <- function(
  code,
  base,
  message,
  excerpt = NA_character_
) {
  build_findings(
    layer = "decompression",
    code = code,
    severity = "error",
    subject_type = "source",
    subject_ref = base,
    message = message,
    excerpt = excerpt
  )
}

# An archive that cannot be read as a whole, such as a truncated tar. It names
# no member, so the ref stays at the archive.
decompression_archive_finding <- function(base, message) {
  build_findings(
    layer = "decompression",
    code = "UNSUPPORTED_MALFORMED_ARCHIVE",
    severity = "error",
    subject_type = "archive-member",
    subject_ref = base,
    message = message,
    excerpt = NA_character_
  )
}

# What each outcome of an archive member (archive_outcomes, R/parse-archive.R)
# is as a finding: its layer, code, severity and subject type, and the field of
# the record its excerpt quotes. NA is no finding: the member was read, or its
# unsafe path shows as a problem and as blocked checks.
archive_rule <- function(
  outcome,
  code = NA_character_,
  layer = NA_character_,
  severity = NA_character_,
  subject = NA_character_,
  excerpt = NA_character_
) {
  data.frame(outcome, code, layer, severity, subject, excerpt)
}

archive_format_rule <- function(outcome) {
  archive_rule(
    outcome,
    "UNSUPPORTED_FORMAT",
    "classification",
    "error",
    "source",
    "detail"
  )
}

archive_outcome_rules <- rbind(
  archive_rule("read"),
  archive_rule(
    "skipped",
    "DECOMPRESS_NOT_SITEMAP",
    "decompression",
    "info",
    "archive-member",
    "path"
  ),
  archive_format_rule("not-well-formed"),
  archive_format_rule("undecodable-text"),
  archive_format_rule("sparse-unreadable"),
  archive_rule("unsafe-name"),
  archive_rule(
    "undecodable-name",
    "UNSUPPORTED_MALFORMED_ARCHIVE",
    "decompression",
    "error",
    "archive-member",
    "path"
  )
)

# The codes of a member that is a sitemap, or may be, and was not read. They
# block the member's checks.
archive_failure_codes <- c(
  "UNSUPPORTED_FORMAT",
  "UNSUPPORTED_MALFORMED_ARCHIVE"
)

archive_members_with <- function(members, outcomes) {
  members[vapply(members, function(m) m$outcome %in% outcomes, logical(1L))]
}

# The findings on what happened to the members, one table per code of
# archive_outcome_rules. The ref is `<base>#archive-member:<path>` with the path
# percent-encoded (findings-contract.md rule 2).
archive_member_findings <- function(members, base) {
  rules <- archive_outcome_rules[!is.na(archive_outcome_rules$code), ]
  codes <- unique(rules$code)
  stats::setNames(
    lapply(codes, function(code) {
      rule <- rules[rules$code == code, ]
      hit <- archive_members_with(members, rule$outcome)
      if (length(hit) == 0L) {
        return(empty_findings())
      }
      field <- function(name) vapply(hit, `[[`, character(1L), name)
      build_findings(
        layer = rule$layer[1L],
        code = code,
        severity = rule$severity[1L],
        subject_type = rule$subject[1L],
        subject_ref = archive_member_ref(base, field("ref")),
        message = field("message"),
        excerpt = field(rule$excerpt[1L])
      )
    }),
    codes
  )
}

# The ENCODING_* findings for each sitemap member, with the message and excerpt
# the same file gets outside an archive. This blocks no source check itself: a
# text line has no dates, and an archive has no origin to check page scope
# against. An archive with no rows at all still gets the blocked fallback of
# `source_checks_table()`. Returns a (possibly empty) findings tibble.
archive_member_encoding_findings <- function(members, base) {
  bind_findings(lapply(members, function(m) {
    if (!is.null(m$encoding)) {
      validate_encoding(m$encoding, archive_member_ref(base, m$ref))
    }
  }))
}

# The members held to the size limit, each on its own: the sitemaps, by name or
# by content, read or passed over. One that did not parse is not a sitemap.
archive_sized_members <- function(members) {
  Filter(
    function(m) {
      by_content <- c("xml-urlset", "xml-sitemapindex", "feed")
      m$outcome %in%
        c("read", "skipped") &&
        (!is.null(m$encoding) || m$format %in% by_content)
    },
    members
  )
}

archive_member_size_findings <- function(members, base) {
  sized <- archive_sized_members(members)
  validate_doc_size(
    vapply(sized, `[[`, numeric(1L), "size"),
    archive_member_ref(base, vapply(sized, `[[`, character(1L), "ref"))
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
    finding = decompression_archive_finding(src$base, conditionMessage(cnd))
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
# findings-contract mapping. On success the member records become findings
# (archive_member_findings()) and the extracted rows feed the protocol producer
# (mirroring how index expansion routes its rows). Non-file_count
# archive-byte limits (the 200 MB decompressed / 50 MB on-disk guards) are NOT
# in this mapping and re-propagate as the existing condition, preserving the
# guard behavior.
validate_archive_parts <- function(src, ruleset = NULL) {
  result <- tryCatch(
    list(ok = parse_sitemap_archive(src$opened, source_ref = src$base)),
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
    record_evidence(
      src$layer_sink,
      src$base,
      opening_evidence_archive(),
      stage_evidence("archive", "stopped", result$finding$code)
    )
    return(list(result$finding))
  }

  res <- result$ok
  members <- res$members
  record_evidence(src$layer_sink, src$base, archive_evidence(res))
  record_member_ends(src$layer_sink, members, src$base)
  for (m in archive_members_with(members, "unsafe-name")) {
    record_blocked_checks(
      src$layer_sink,
      archive_member_ref(src$base, m$ref),
      "Unsafe archive member path"
    )
  }
  found <- archive_member_findings(members, src$base)
  for (failures in found[archive_failure_codes]) {
    for (i in seq_len(nrow(failures))) {
      record_blocked_checks(
        src$layer_sink,
        failures$subject_ref[i],
        failures$code[i]
      )
    }
  }
  parts <- c(
    unname(found),
    list(
      archive_member_encoding_findings(members, src$base),
      archive_member_size_findings(members, src$base)
    ),
    archive_missing_loc_parts(members, src$base)
  )
  if (nrow(res$rows) > 0L) {
    parts[[length(parts) + 1L]] <- validate_protocol(
      res$rows,
      sitemap_url = src$final_url,
      layer_sink = src$layer_sink,
      subject_ref = src$base,
      source_meta = NULL,
      ruleset = ruleset
    )
    parts <- append_robots_part(
      parts,
      res$rows$loc,
      src$robots_ctx,
      src$base,
      src$page_sink,
      res$rows$alternates,
      src$layer_sink
    )
  }
  parts
}
