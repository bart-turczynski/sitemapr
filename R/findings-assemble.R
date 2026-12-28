# Findings assembler, Layer F core (architecture.md §3;
# docs/findings-contract.md). Internal only.
#
# `assemble_findings()` is the deterministic, side-effect-free core that turns
# the per-producer finding tibbles (Layer C schema, Layer D protocol,
# classification, index-expansion) into `validate_sitemap()`'s final output
# contract. It is pure assembly: it does NOT read sources, parse, or call the
# producers (that is F.2). The producers each emit the same 8-column shape
# (`code, severity, layer, subject_type, subject_ref, message, evidence,
# is_strict_only`); this function row-binds them, stamps the `mode` column,
# applies the strict/non-strict model (findings-contract.md
# "Strict-vs-non-strict"; sitemap-spec.md §6), adds the `remediation_hint`
# column, de-duplicates, and sorts into the contract's stable order.

# The fixed layer order from the findings-contract layer vocabulary. The `layer`
# column is sorted by this order (NOT alphabetically); encoded as factor levels.
findings_layer_order <- c(
  "input",
  "fetch",
  "discovery",
  "classification",
  "decompression",
  "schema",
  "protocol",
  "index-expansion",
  "page",
  "robots",
  "report"
)

# The severity ranking, most-severe first. Sorting is by severity DESCENDING
# (fatal > error > warning > info), so these levels are reversed before use as
# factor levels (a smaller integer code sorts first).
findings_severity_order <- c("fatal", "error", "warning", "info")

# Codes elevated from `info` to `warning` in strict mode (findings-contract.md;
# producers emit them at their non-strict `info` baseline with
# is_strict_only = FALSE, and Layer F owns the elevation).
findings_strict_elevations <- "ENCODING_BOM_DECLARATION_CONFLICT"

# A zero-row 10-column contract tibble with the exact column types. Used when
# there is nothing to assemble, and as the type template the row-bound parts
# extend with `mode` and `remediation_hint`.
empty_findings_contract <- function() {
  tibble::tibble(
    code = character(0),
    severity = character(0),
    layer = character(0),
    subject_type = character(0),
    subject_ref = character(0),
    message = character(0),
    evidence = list(),
    mode = character(0),
    is_strict_only = logical(0),
    remediation_hint = character(0)
  )
}

# Apply the strict/non-strict model to the row-bound, mode-stamped findings
# (findings-contract.md "Strict-vs-non-strict"; sitemap-spec.md §6).
findings_apply_mode <- function(findings, mode) {
  if (identical(mode, "non-strict")) {
    return(findings[!findings$is_strict_only, , drop = FALSE])
  }
  elevate <- findings$code %in%
    findings_strict_elevations &
    findings$severity == "info"
  findings$severity[elevate] <- "warning"
  findings
}

# Drop exact-duplicate rows, keyed on code + subject_ref + severity + message.
# Stable: keeps the first occurrence (producers should not emit duplicates
# within one source, but cross-producer/assembly dedup is Layer F's contract).
# A fetch-layer source finding is keyed without its message: one sitemap that
# failed both as a submitted source and as an index child is one failure, not
# two (SITE-eqaturtc).
findings_dedup <- function(findings) {
  findings[!duplicated(findings_key(findings)), , drop = FALSE]
}

# What makes two findings one. `without_message` are more codes to key without
# their message.
findings_key <- function(findings, without_message = character(0)) {
  source_fetch <- !is.na(findings$layer) &
    findings$layer == "fetch" &
    !is.na(findings$subject_type) &
    findings$subject_type == "source"
  # UNSUPPORTED_FORMAT on a source is one failure too, whether the sitemap was
  # submitted or reached as an index child (SITE-ogrmneaq).
  source_format <- !is.na(findings$subject_type) &
    findings$subject_type == "source" &
    findings$code == "UNSUPPORTED_FORMAT"
  other <- findings$code %in% without_message
  message <- ifelse(source_fetch | source_format | other, "", findings$message)
  paste(
    findings$code,
    findings$subject_ref,
    findings$severity,
    message,
    sep = "\x1f"
  )
}

# The four additive schema-v2 columns (findings-contract.md "Additive
# output-tibble fields (schema v2)"), appended AFTER the ten pinned columns in
# this order. They appear ONLY under an engine overlay; the baseline path never
# sees them, so the schema-v1 ten-column contract holds byte-for-byte.
findings_additive_cols <- function() {
  c("ruleset", "ruleset_revision", "context", "provenance")
}

# The single default provenance for a finding produced under an engine overlay
# in this slice. No per-engine evaluators exist yet, so every finding is a
# reused baseline code explicitly inherited from the sitemaps.org baseline (an
# ADR-009 §0 executable class; findings-contract.md "Provenance vocabulary").
# Later slices override this per code where an engine evaluator produces a
# genuinely engine-specific verdict; keeping it a single named default is the
# hook they extend.
findings_default_provenance <- function() {
  "inherited_protocol"
}

# Per-(ruleset, code) provenance overrides for the §12 provenance tables. A
# finding's provenance defaults to `findings_default_provenance()`
# (`inherited_protocol`); an entry here overrides it where §12 assigns a
# different §0 tag to a specific code under an engine. §12.2a page-scope
# (`PROTOCOL_URL_OUT_OF_SCOPE`) and §12.2b index-child scope
# (`INDEX_CHILD_OUT_OF_SCOPE`): google/yandex `documented`, bing the inherited
# baseline. §12.5 yandex decoded-URL-length rule
# (`PROTOCOL_URL_DECODED_TOO_LONG`): an `application_choice` verdict yandex
# alone emits (google/bing do not, so no entry there). §12.5/§12.7 yandex
# per-tag data-limit guard (`PROTOCOL_TAG_DATA_LIMIT_EXCEEDED`): an `advisory`
# verdict yandex alone emits (its 100-byte limit is documented, the `<loc>` one
# tool-observed). §12.3 yandex sitemap-format
# acceptance (`ENGINE_UNSUPPORTED_SITEMAP_FORMAT`): a `documented` verdict
# yandex alone emits (its rejected-format list is documented; the
# parse-then-reject mechanism is a message detail, not the provenance). §12.6
# inherited file-limit rules (`PROTOCOL_URL_COUNT_EXCEEDED`,
# `INDEX_CHILD_COUNT_EXCEEDED`, `PROTOCOL_SIZE_EXCEEDED`): all three engines
# independently document the 50,000-URL / 50 MB caps, so `documented` under
# each. §12.5 yandex raw-IRI acceptance (`PROTOCOL_URL_NOT_ESCAPED`): an
# explicit `inherited_protocol` record (equals the default, changes nothing)
# that a raw-IRI `<loc>` is engine-accepted under the RFC-3987 baseline. §12.7
# invalid metadata: yandex `PROTOCOL_LASTMOD_INVALID` and
# `PROTOCOL_PRIORITY_OUT_OF_RANGE` are `documented` (both are in its error
# dictionary's Warnings), `PROTOCOL_CHANGEFREQ_INVALID` is `advisory` (no entry
# there; seen only in Yandex's sitemap checker). Google's Sitemaps report lists
# "Invalid date", so its `PROTOCOL_LASTMOD_INVALID` is `documented`. The page,
# quote and reading date behind each entry are in spec §12.9.
# Later slices extend this map.
findings_provenance_overrides <- function() {
  list(
    google = c(
      PROTOCOL_URL_OUT_OF_SCOPE = "documented",
      INDEX_CHILD_OUT_OF_SCOPE = "documented",
      PROTOCOL_URL_COUNT_EXCEEDED = "documented",
      INDEX_CHILD_COUNT_EXCEEDED = "documented",
      PROTOCOL_SIZE_EXCEEDED = "documented",
      PROTOCOL_LASTMOD_INVALID = "documented"
    ),
    bing = c(
      PROTOCOL_URL_OUT_OF_SCOPE = "inherited_protocol",
      INDEX_CHILD_OUT_OF_SCOPE = "inherited_protocol",
      PROTOCOL_URL_COUNT_EXCEEDED = "documented",
      INDEX_CHILD_COUNT_EXCEEDED = "documented",
      PROTOCOL_SIZE_EXCEEDED = "documented"
    ),
    yandex = c(
      PROTOCOL_URL_OUT_OF_SCOPE = "documented",
      INDEX_CHILD_OUT_OF_SCOPE = "documented",
      PROTOCOL_URL_DECODED_TOO_LONG = "application_choice",
      PROTOCOL_TAG_DATA_LIMIT_EXCEEDED = "advisory",
      ENGINE_UNSUPPORTED_SITEMAP_FORMAT = "documented",
      PROTOCOL_URL_COUNT_EXCEEDED = "documented",
      INDEX_CHILD_COUNT_EXCEEDED = "documented",
      PROTOCOL_SIZE_EXCEEDED = "documented",
      # spec 12.5: a raw-IRI <loc> is engine-accepted under the RFC-3987
      # baseline; this explicit inherited_protocol entry equals the default
      # and is an auditable record only -- it changes no behavior.
      PROTOCOL_URL_NOT_ESCAPED = "inherited_protocol",
      PROTOCOL_LASTMOD_INVALID = "documented",
      PROTOCOL_CHANGEFREQ_INVALID = "advisory",
      PROTOCOL_PRIORITY_OUT_OF_RANGE = "documented"
    )
  )
}

# Levels of an engine whose known behavior differs from the general one
# (findings-contract.md "Severity levels", rule 3). A finding keeps its emitted
# severity unless an entry here overrides it under the given ruleset. Google and
# Bing ignore `priority`; Yandex uses it to order its crawl (spec 12.7), so
# there a bad one loses a hint. The schema finding on that tag goes with it
# (rule 4), so one bad value never has two levels.
findings_severity_overrides <- function() {
  list(
    yandex = c(
      PROTOCOL_PRIORITY_OUT_OF_RANGE = "warning",
      "SCHEMA_INVALID#field:priority" = "warning"
    )
  )
}

# Resolve the per-finding severity vector for a code vector under a ruleset,
# applying findings_severity_overrides() over each finding's emitted severity.
# A schema finding is looked up by its code and the field in its `subject_ref`.
findings_severity_for <- function(code, ruleset, severity, subject_ref) {
  ov <- findings_severity_overrides()[[ruleset]]
  if (is.null(ov)) {
    return(severity)
  }
  schema <- code == "SCHEMA_INVALID"
  code[schema] <- paste0(
    code[schema],
    sub("^.*(#field:)", "\\1", subject_ref[schema])
  )
  hit <- match(code, names(ov))
  matched <- !is.na(hit)
  severity[matched] <- unname(ov[hit[matched]])
  severity
}

# Resolve the per-finding provenance vector for a code vector under a ruleset,
# applying findings_provenance_overrides() over the inherited-protocol default.
findings_provenance_for <- function(code, ruleset) {
  prov <- rep(findings_default_provenance(), length(code))
  ov <- findings_provenance_overrides()[[ruleset]]
  if (!is.null(ov)) {
    hit <- match(code, names(ov))
    matched <- !is.na(hit)
    prov[matched] <- unname(ov[hit[matched]])
  }
  prov
}

# Build the per-finding `context` list-column: each row's context is the uniform
# ruleset `base_ctx` MERGED with that finding's own contribution (if any).
# Producer keys WIN on collision (`modifyList` overlays `extra` onto `base`), so
# a page producer can refine an axis the ruleset also stamps. A finding that
# supplies no contribution (NULL / empty) gets the uniform `base_ctx` unchanged,
# which is exactly the pre-merge behavior.
findings_merge_context <- function(base_ctx, producer_context, n) {
  base_list <- rep(list(base_ctx), n)
  if (is.null(producer_context)) {
    return(base_list)
  }
  Map(
    function(base, extra) {
      if (is.null(extra) || length(extra) == 0L) {
        return(base)
      }
      utils::modifyList(base, extra)
    },
    base_list,
    producer_context
  )
}

# Resolve the per-finding `provenance`: it DEFAULTS to the `(code, ruleset)`
# value from `findings_provenance_for()`; a producer-supplied non-NA provenance
# OVERRIDES the default for those rows (§0.10 option (a)). A producer that
# supplies none (NULL, or all-NA) keeps the `(code, ruleset)` default, so the
# per-code provenance tables stay authoritative for every current producer.
findings_override_provenance <- function(default_prov, producer_provenance) {
  if (is.null(producer_provenance)) {
    return(default_prov)
  }
  supplied <- !is.na(producer_provenance)
  default_prov[supplied] <- as.character(producer_provenance[supplied])
  default_prov
}

# Stamp the additive engine-aware columns onto an assembled findings tibble.
# `ruleset` is a ruleset spec (a list of `ruleset`, `ruleset_revision`,
# `context`) or NULL for the baseline path. When NULL the tibble is returned
# UNCHANGED so the schema-v1 contract is byte-identical. When non-NULL the four
# columns are appended per row: the `ruleset` / `ruleset_revision` scalars, a
# `context` list-column carrying the context object as a plain named list, and
# the per-finding `provenance`. `producer_context` / `producer_provenance` are
# the (row-aligned) per-finding contributions captured before the 10-column
# re-impose; both default to NULL, in which case the columns collapse to the
# uniform-stamp / `(code, ruleset)`-default behavior of every existing caller.
findings_stamp_ruleset <- function(
  findings,
  ruleset,
  producer_context = NULL,
  producer_provenance = NULL
) {
  if (is.null(ruleset)) {
    return(findings)
  }
  n <- nrow(findings)
  findings$ruleset <- rep(ruleset$ruleset, n)
  findings$ruleset_revision <- rep(ruleset$ruleset_revision, n)
  findings$context <- findings_merge_context(
    unclass(ruleset$context),
    producer_context,
    n
  )
  findings$provenance <- findings_override_provenance(
    findings_provenance_for(findings$code, ruleset$ruleset),
    producer_provenance
  )
  findings$severity <- findings_severity_for(
    findings$code,
    ruleset$ruleset,
    findings$severity,
    findings$subject_ref
  )
  findings <- findings_sort(findings)
  tibble::new_tibble(findings, nrow = n)
}

# Sort into the contract's stable order: layer (per the layer vocabulary, not
# alphabetical), then severity descending (fatal first), then subject_ref
# lexicographically, then code. Layer and severity ranks are fixed factor
# levels so the order never depends on the data present.
findings_sort <- function(findings) {
  layer_rank <- factor(findings$layer, levels = findings_layer_order)
  severity_rank <- factor(findings$severity, levels = findings_severity_order)
  ord <- byte_order(
    as.integer(layer_rank),
    as.integer(severity_rank),
    findings$subject_ref,
    findings$code
  )
  findings[ord, , drop = FALSE]
}

# Per-code ceiling on INDIVIDUAL findings in the result of one call. A blanket
# `Disallow: /` over a 50 000-URL sitemap yields one ROBOTS_DISALLOWED row per
# URL: a report nobody can read, however fast it was produced. Each code
# contributes at most this many rows plus one rollup accounting for the rest.
# Resolves from `getOption("sitemapr.max_findings_per_code")`; `Inf` opts out.
#
# A cap below 1 is refused (#89): it would keep no row of a code that fired, and
# the report reads a code without rows as a check that passed. The exported
# functions that reach the cap call this first, before any fetch.
findings_per_code_cap <- function() {
  cap <- getOption("sitemapr.max_findings_per_code", 100L)
  if (!is.numeric(cap) || length(cap) != 1L || is.na(cap) || cap < 1) {
    abort(
      paste(
        "Option `sitemapr.max_findings_per_code` must be a single number of at",
        "least 1, or Inf for no cap."
      ),
      class = "sitemapr_invalid_limits"
    )
  }
  cap
}

# How often each of `codes` occurs in `code`, as a named integer vector. By
# default the codes present, in the C locale's order: table() would sort them by
# the session's locale, so a report could differ between machines (#89).
findings_count_codes <- function(
  code,
  codes = sort(unique(code), method = "radix")
) {
  stats::setNames(tabulate(match(code, codes), length(codes)), codes)
}

# Within-group occurrence number for each row, in the row order given (so a
# sorted input yields the contract-order rank). Grouped over the ~95 registry
# codes, not over rows, so the loop is bounded by the vocabulary.
findings_code_rank <- function(code) {
  rank <- integer(length(code))
  for (idx in split(seq_along(code), match(code, unique(code)))) {
    rank[idx] <- seq_along(idx)
  }
  rank
}

# The single report-scoped row accounting for every capped-away finding. Built
# from an existing row so the column set (including the additive columns)
# matches by construction. Truncation is operational, not a document
# defect, so this is `info` and report-scoped — the same treatment the aggregate
# traversal budgets get (`index_budget_codes`, R/index-findings.R). A joined
# table (join_views()) names the rulesets of the omitted rows.
findings_truncation_row <- function(findings, keep, cap, ruleset) {
  omitted <- findings_count_codes(findings$code[!keep])
  detail <- paste0(names(omitted), ": ", omitted)
  row <- findings[1L, , drop = FALSE]
  row$code <- "REPORT_TRUNCATED"
  row$severity <- "info"
  row$layer <- "report"
  row$subject_type <- "report"
  row$subject_ref <- protocol_ref_fragment(NA_character_, "#report:finding-cap")
  row$message <- sprintf(
    paste0(
      "Report truncated: %d finding code(s) exceeded the per-code cap of %s ",
      "individual rows; %d row(s) omitted (%s). Counts are complete; the ",
      "individual rows are not."
    ),
    length(omitted),
    number_text(cap),
    sum(omitted),
    paste(detail, collapse = "; ")
  )
  row$evidence <- finding_evidence(paste(detail, collapse = "; "))
  row$is_strict_only <- FALSE
  row$remediation_hint <- NA_character_
  if (!is.null(ruleset)) {
    row$context <- list(unclass(ruleset$context))
    row$provenance <- findings_provenance_for(row$code, ruleset$ruleset)
  }
  marks <- findings[["rulesets"]]
  if (!is.null(marks)) {
    names <- findings_rulesets(findings)
    cut <- vapply(names, function(x) any(marks_ruleset(marks[!keep], x)), NA)
    row$rulesets <- toString(names[cut])
  }
  row
}

# The real count of each of `codes` under every ruleset, before the cap. The
# rows of a table are all under `ruleset`, but a joined one says which are under
# what.
findings_ruleset_totals <- function(findings, codes, ruleset) {
  marks <- findings[["rulesets"]]
  if (is.null(marks)) {
    totals <- list(findings_count_codes(findings$code, codes))
    return(stats::setNames(totals, run_manifest_ruleset_name(ruleset)))
  }
  names <- findings_rulesets(findings)
  totals <- lapply(names, function(name) {
    findings_count_codes(findings$code[marks_ruleset(marks, name)], codes)
  })
  stats::setNames(totals, names)
}

# Apply the per-code cap, accounting for the omissions in one REPORT_TRUNCATED
# row. The LAST step of a call, on its joined, de-duplicated findings, and the
# only place that caps (#63): capping each source first would drop rows before
# de-duplication and leave totals that cannot be added up. Expects `findings`
# already sorted, so the survivors are the first `cap` in contract order and the
# choice is deterministic across runs.
#
# The run manifest gets the REAL count of every capped code. The rows can no
# longer answer "how often did this fire", and a reader who only counts them
# understates a capped code by up to three orders of magnitude. Only CAPPED
# codes are recorded: for every other code the row count IS the total.
#
# It also gets the same tally per code and severity, for the report, which
# counts by severity, and a digest of all rows of each capped code, for
# compare_sitemap_audits().
findings_cap_per_code <- function(
  findings,
  ruleset = NULL,
  cap = findings_per_code_cap()
) {
  if (!is.finite(cap) || nrow(findings) == 0L) {
    return(findings)
  }
  if (all(findings_code_rank(findings$code) <= cap)) {
    return(findings)
  }
  keep <- findings_cap_keep(findings, cap)
  if (all(keep)) {
    return(findings)
  }
  rollup <- findings_truncation_row(findings, keep, cap, ruleset)
  capped <- findings_sort(rbind(findings[keep, , drop = FALSE], rollup))
  out <- tibble::new_tibble(capped, nrow = nrow(capped))
  omitted <- sort(unique(findings$code[!keep]), method = "radix")
  totals <- findings_count_codes(findings$code, omitted)
  cut <- findings$code %in% omitted
  keys <- findings_level_key(findings)
  level <- unique(keys[cut])
  number <- function(rows) tabulate(match(keys[rows], level), length(level))
  levels <- data.frame(
    level = level,
    total = number(TRUE),
    kept = number(keep),
    problems = number(findings_counted(findings))
  )
  manifest <- run_manifest_set_totals(
    findings_manifest(findings),
    totals,
    findings_ruleset_totals(findings, omitted, ruleset),
    levels,
    findings_cut_record(findings[cut, ], keep[cut])
  )
  run_manifest_stamp(out, manifest)
}

# Of each code in `findings`, all of them codes that the cap cut: the number of
# its rows, their digest (R/row-digests.R), and that of the rows it could
# `keep`, which tells whether a table still has those.
findings_cut_record <- function(findings, keep) {
  text <- audit_diff_finding_text(findings)
  all <- digest_rows(text, findings$code)
  kept <- digest_rows(text[keep], findings$code[keep])
  data.frame(
    code = all$key,
    total = all$rows,
    digest = all$digest,
    kept = kept$digest[match(all$key, kept$key)]
  )
}

# Whether a finding is the one that tells of the cap, and not of the site.
is_cut_note <- function(code) {
  !is.na(code) & code == "REPORT_TRUNCATED"
}

# The codes that a REPORT_TRUNCATED row says were cut, each with the number of
# rows that were left out. Tables joined by hand can have several such rows.
findings_omitted <- function(findings) {
  text <- findings$message[is_cut_note(findings$code)]
  text <- unlist(regmatches(
    text,
    gregexpr("[A-Z][A-Z0-9_]+: [0-9]+", text)
  ))
  code <- as.character(sub(": .*$", "", text))
  codes <- unique(code)
  number <- as.numeric(sub("^.*: ", "", text))
  stats::setNames(
    vapply(codes, function(x) sum(number[code == x]), 0),
    codes
  )
}

# The rows the cap keeps: the first `cap` of each code, but always one of each
# severity a code fired at, and in a joined table of each set of rulesets, or
# the report could not show that it did. Those count toward the cap, and go over
# it only where it is smaller than their number.
findings_cap_keep <- function(findings, cap) {
  repeated <- duplicated(findings_level_key(findings))
  ord <- order(repeated)
  keep <- !repeated
  keep[ord] <- keep[ord] | findings_code_rank(findings$code[ord]) <= cap
  keep
}

# A URL that robots.txt blocks has a row for each group that blocks it, as the
# message names the group of the crawler (#137). It is one problem.
counted_message_codes <- c("ROBOTS_DISALLOWED", "ROBOTS_SITEMAP_DISALLOWED")

# Which rows count a problem, each of them once. In a joined table, one that an
# engine rates differently has a row for each severity, and the most serious one
# counts.
findings_counted <- function(findings) {
  if (is.null(findings[["rulesets"]])) {
    return(rep(TRUE, nrow(findings)))
  }
  ord <- order(match(findings$severity, findings_severity_order))
  level <- findings_level_key(findings)
  findings$severity <- rep("", nrow(findings))
  reworded <- c(join_message_codes, counted_message_codes)
  key <- findings_key(findings, reworded)
  # Rows that are equal are as many problems.
  key <- paste(key, nth_of_equal(paste(level, key)), sep = "\x1f")
  repeated <- duplicated(key[ord])
  counted <- logical(nrow(findings))
  counted[ord] <- !repeated
  counted
}

findings_level_key <- function(findings) {
  key <- paste(findings$code, findings$severity)
  if (is.null(findings[["rulesets"]])) {
    return(key)
  }
  paste(key, findings_row_rulesets(findings))
}

#' Assemble producer finding tibbles into the final contract tibble (Layer F)
#'
#' The deterministic, side-effect-free assembler core. Row-binds the
#' per-producer finding tibbles, stamps `mode`, applies the strict/non-strict
#' model, adds `remediation_hint`, de-duplicates, and sorts into the
#' contract's stable order. Pure assembly only — it does not read sources,
#' parse, or call the producers (that is F.2). It never caps: the call does,
#' once, on everything it assembled (`findings_cap_per_code()`).
#'
#' @param parts A list of producer finding tibbles, each the 8-column shape
#'   (`code, severity, layer, subject_type, subject_ref, message, evidence,
#'   is_strict_only`); some may be zero-row, and the list itself may be empty.
#' @param mode `"strict"` or `"non-strict"`. In `non-strict`, rows with
#'   `is_strict_only == TRUE` are dropped; in `strict`, the one documented
#'   info->warning code is elevated.
#' @param ruleset A ruleset spec (a list of `ruleset`, `ruleset_revision`,
#'   `context`) for the engine-aware surface, or `NULL` (the default, baseline
#'   path). When `NULL` the ten-column contract is emitted UNCHANGED; when
#'   non-`NULL` the four additive schema-v2 columns are appended (ADR-009 §6).
#' @return The 10-column contract tibble (`code, severity, layer, subject_type,
#'   subject_ref, message, evidence, mode, is_strict_only, remediation_hint`),
#'   in the contract's stable order — plus the four additive columns when
#'   `ruleset` is non-`NULL`. Same `parts` + `mode` (+ `ruleset`) yields a
#'   row-for-row identical tibble across calls.
#' @keywords internal
#' @noRd
assemble_findings <- function(parts, mode, ruleset = NULL) {
  parts <- parts[vapply(parts, nrow, integer(1)) > 0L]
  if (length(parts) == 0L) {
    return(findings_stamp_ruleset(empty_findings_contract(), ruleset))
  }

  findings <- bind_findings(parts)
  findings$mode <- rep(mode, nrow(findings))
  findings <- findings_apply_mode(findings, mode)
  # remediation_hint pass-through: a producer-supplied hint column (any non-NA
  # rows) is PRESERVED; producers that supply none get the all-NA default. The
  # column is pinned (col 10), so it survives the re-impose below unchanged.
  if (is.null(findings[["remediation_hint"]])) {
    findings$remediation_hint <- rep(NA_character_, nrow(findings))
  } else {
    findings$remediation_hint <- as.character(findings$remediation_hint)
  }
  findings <- add_refusal_hints(findings)

  if (nrow(findings) == 0L) {
    return(findings_stamp_ruleset(empty_findings_contract(), ruleset))
  }

  findings <- findings_dedup(findings)
  findings <- findings_sort(findings)

  # Capture the row-aligned producer-supplied context / provenance BEFORE the
  # 10-column re-impose drops them; they feed the stamp's per-finding merge /
  # override. `[[` is NULL when the producer attached none -> default behavior.
  producer_context <- findings[["context"]]
  producer_provenance <- findings[["provenance"]]

  cols <- names(empty_findings_contract())
  findings <- findings[, cols, drop = FALSE]
  findings_stamp_ruleset(
    tibble::new_tibble(findings, nrow = nrow(findings)),
    ruleset,
    producer_context,
    producer_provenance
  )
}
