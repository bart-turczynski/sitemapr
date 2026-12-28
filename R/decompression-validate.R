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
#     corrupt/truncated gzip stream (`sitemapr_decompression_error`), the source
#     itself or an archive member.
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
    excerpt = excerpt,
    lines = TRUE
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
    excerpt = NA_character_,
    lines = TRUE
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
  archive_rule(
    "malformed-gzip",
    "UNSUPPORTED_MALFORMED_GZIP",
    "decompression",
    "error",
    "source",
    "detail"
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
  "UNSUPPORTED_MALFORMED_GZIP",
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

# The members held to the size limit, each on its own.
archive_sized_members <- function(members) {
  Filter(function(m) isTRUE(m$sized), members)
}

archive_member_size_findings <- function(members, base) {
  sized <- archive_sized_members(members)
  validate_doc_size(
    vapply(sized, `[[`, numeric(1L), "size"),
    archive_member_ref(base, vapply(sized, `[[`, character(1L), "ref"))
  )
}

# The finding on an archive that could not be read, or NULL for one that was.
# Passing a limit on bytes is no finding here: that condition goes on, as a
# failure of the source.
archive_failure_finding <- function(cnd, base) {
  if (is.null(cnd)) {
    return(NULL)
  }
  if (inherits(cnd, "sitemapr_malformed_archive")) {
    return(decompression_archive_finding(base, conditionMessage(cnd)))
  }
  if (!identical(cnd$limit, "file_count")) {
    rlang::cnd_signal(cnd)
  }
  decompression_source_finding(
    "DECOMPRESS_TOO_MANY_FILES",
    base,
    conditionMessage(cnd)
  )
}

# The findings on what a member that was read lists, as the same file gets them
# outside an archive: its entries are numbered, counted and compared within it
# (#67). A link to a page of another member leads out of the sitemap, as one to
# a page of another child of an index does. `rows` are the member's own.
archive_read_parts <- function(member, rows, src, rulesets) {
  base <- archive_member_ref(src$base, member$ref)
  unread <- unread_parts(member$missing_locs)
  protocol <- if (member$kind == "text") {
    validate_text_lines(
      member$lines,
      base,
      sitemap_url = src$final_url,
      rulesets = rulesets,
      layer_sink = src$layer_sink
    )
  } else {
    validate_protocol(
      rows,
      sitemap_url = src$final_url,
      subject_ref = base,
      unread = unread,
      layer_sink = src$layer_sink,
      source_meta = NULL,
      rulesets = rulesets
    )
  }
  if (!is.null(member$schema)) {
    layer_sink_record(src$layer_sink, "schema")
  }
  append_robots_part(
    list(
      member$schema,
      missing_loc_findings(member$missing_locs, base),
      protocol
    ),
    rows$loc,
    src$robots_ctx,
    base,
    src$page_sink,
    whole_alternates(rows, unread),
    src$layer_sink
  )
}

# The same for each member. `rows` has those of all of them, one after the
# other.
archive_rows_parts <- function(members, rows, src, rulesets) {
  read <- archive_members_with(members, "read")
  sizes <- vapply(read, `[[`, 0L, "n_rows")
  before <- cumsum(c(0L, sizes))
  parts <- lapply(seq_along(read), function(i) {
    own <- before[[i]] + seq_len(sizes[[i]])
    archive_read_parts(read[[i]], rows[own, , drop = FALSE], src, rulesets)
  })
  # A tar can have several files of one name. They have one ref.
  refs <- archive_member_ref(src$base, vapply(read, `[[`, "", "ref"))
  sink <- src$layer_sink
  if (!is.null(sink) && anyDuplicated(refs)) {
    recorded <- entry_list(sink$checks)
    observed <- vapply(recorded, function(x) x$source[[1L]], "")
    combine_redirect_checks(sink, observed, refs)
  }
  unlist(parts, recursive = FALSE)
}

# The findings on a local `.tar.gz` (extract_archive()): on the archive, when it
# could not be read, else on what happened to its members
# (archive_member_findings()) and on what each of them lists.
validate_archive_parts <- function(src, rulesets = ruleset_specs()) {
  failed <- archive_failure_finding(src$archive$failure, src$base)
  if (!is.null(failed)) {
    record_evidence(
      src$layer_sink,
      src$base,
      opening_evidence_archive(),
      stage_evidence("archive", "stopped", failed$code)
    )
    return(list(failed))
  }

  res <- src$archive
  members <- res$members
  record_evidence(src$layer_sink, src$base, archive_evidence(members))
  record_read_members(src$layer_sink, members, src$base)
  record_member_ends(src$layer_sink, members, src$base)
  # Before the checks of the others are blocked: those of members that share a
  # name are joined.
  listed <- archive_rows_parts(members, res$rows, src, rulesets)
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
  c(
    unname(found),
    list(
      archive_member_encoding_findings(members, src$base),
      archive_member_size_findings(members, src$base)
    ),
    listed
  )
}
