# The findings of an index expansion (#65). Index expansion records what
# happened to each child as an outcome that names no finding
# (R/index-outcomes.R). This file gives each kind of outcome its finding code,
# and builds the rows.

# One kind of outcome: its finding `code` (NA: none), the severity, and what the
# finding is `about`: "index-child" (the child, as an entry of the index),
# "source" (the child, as a submitted sitemap gets it), "index" (the index that
# lists it) or "report" (the whole run).
outcome_rule <- function(kind, code, severity = NA_character_, about = NA) {
  data.frame(
    kind = kind,
    code = code,
    severity = severity,
    about = as.character(about)
  )
}

# The one table from kind to finding. A test holds it and index_outcome_kinds to
# the same kinds, and the rows built below to its codes and severities.
#
# A cycle is a warning (the looped index was already read). Nesting, the depth
# cap and the child-count cap are errors: engines do not support nested indexes,
# and a child past a cap is not read (sitemap-spec.md §8). The two budgets are
# caller-configured and off by default, and stop the whole traversal: that is
# operational truncation, not a defect of the document, so they are `info` and
# about the run, like the other truncation codes (REPORT_TRUNCATED,
# INSPECTION_*_CAP_HIT).
index_outcome_rules <- rbind(
  outcome_rule("accepted", NA_character_),
  outcome_rule("nested", "SITEMAP_INDEX_NESTED", "error", "index-child"),
  outcome_rule("cycle", "INDEX_CYCLE_DETECTED", "warning", "index-child"),
  outcome_rule(
    "depth-exceeded",
    "INDEX_DEPTH_EXCEEDED",
    "error",
    "index-child"
  ),
  outcome_rule(
    "child-cap",
    "INDEX_CHILD_COUNT_EXCEEDED",
    "error",
    "index-child"
  ),
  outcome_rule(
    "too-many-entries",
    "INDEX_CHILD_COUNT_EXCEEDED",
    "error",
    "index-child"
  ),
  outcome_rule(
    "sitemap-budget",
    "INDEX_TOTAL_SITEMAPS_EXCEEDED",
    "info",
    "report"
  ),
  outcome_rule("url-budget", "INDEX_TOTAL_URLS_EXCEEDED", "info", "report"),
  outcome_rule("missing-loc", "SCHEMA_INVALID", "warning", "index"),
  outcome_rule("hidden-loc", NA_character_),
  outcome_rule("refused", "FETCH_SSRF_BLOCKED", "fatal", "source"),
  outcome_rule("timeout", "FETCH_TIMEOUT", "fatal", "source"),
  outcome_rule("too-large", "FETCH_BODY_CEILING_EXCEEDED", "fatal", "source"),
  outcome_rule("redirect-limit", "FETCH_REDIRECT_LIMIT", "error", "source"),
  outcome_rule("fetch-failed", "FETCH_FAILED", "fatal", "source"),
  outcome_rule("http-error", "FETCH_FAILED", "fatal", "source"),
  outcome_rule("not-well-formed", "UNSUPPORTED_FORMAT", "error", "source"),
  outcome_rule("unsupported-root", "UNSUPPORTED_ROOT", "error", "source"),
  outcome_rule("other-format", "UNSUPPORTED_FORMAT", "error", "source"),
  outcome_rule("html-page", "UNSUPPORTED_HTML_MASQUERADE", "error", "source"),
  outcome_rule(
    "malformed-gzip",
    "UNSUPPORTED_MALFORMED_GZIP",
    "error",
    "source"
  ),
  outcome_rule("undecodable-text", "UNSUPPORTED_FORMAT", "error", "source"),
  outcome_rule(
    "inflated-too-big",
    "FETCH_BODY_CEILING_EXCEEDED",
    "fatal",
    "source"
  ),
  outcome_rule("unsupported-feed", "UNSUPPORTED_FEED", "error", "index-child"),
  outcome_rule("unparseable", NA_character_)
)

# The codes of the two traversal budgets.
index_budget_codes <- index_outcome_rules$code[
  which(index_outcome_rules$about == "report")
]

# The codes of the limits that cut an expansion short, budgets first.
index_truncation_codes <- function(outcomes) {
  limits <- c("sitemap-budget", "url-budget", "child-cap")
  hit <- limits[limits %in% outcome_field(outcomes, "kind")]
  index_outcome_rules$code[match(hit, index_outcome_rules$kind)]
}

# The findings of an expansion of the index `base`, in the order of its
# outcomes. `outcomes` is expand_index()'s.
index_outcome_findings <- function(outcomes, base) {
  at <- match(outcome_field(outcomes, "kind"), index_outcome_rules$kind)
  coded <- which(!is.na(index_outcome_rules$code[at]))
  bind_findings(lapply(coded, function(i) {
    index_outcome_finding(outcomes[[i]], index_outcome_rules[at[[i]], ], base)
  }))
}

# The notice of an offline call: what the index lists was not read (ADR-015 §3).
# It is about the run, like a budget, and no fault of the index.
offline_index_finding <- function(children, base) {
  n <- count_listed_sitemaps(children)
  if (n == 0L) {
    return(empty_findings())
  }
  build_findings(
    layer = "index-expansion",
    code = "INDEX_CHILDREN_NOT_READ",
    severity = "info",
    subject_type = "report",
    subject_ref = protocol_ref_fragment(base, "#report:offline"),
    message = unread_children_message(n)
  )
}

# An index with too many entries shows without reading any of them, so a call
# that is offline finds it too. Counted as an expansion does.
offline_child_cap_findings <- function(decoded, base, limits) {
  acc <- list2env(
    list(limits = limits, outcomes = new_entries()),
    parent = emptyenv()
  )
  children <- followed_children(decoded)
  dedup_and_cap_children(children$loc[!children$hidden], base, 1L, acc)
  outcomes <- lapply(entry_list(acc$outcomes), function(outcome) {
    outcome$detail$unread <- TRUE
    outcome
  })
  index_outcome_findings(outcomes, base)
}

# The size limit, for every sitemap and index below `base` that was read. Two
# entries that lead to one document give one finding.
index_child_size_findings <- function(outcomes) {
  read <- outcomes_of_kind(outcomes, c("accepted", "nested"))
  url <- outcome_url(read)
  size <- as.numeric(outcome_detail(read, "size"))
  once <- !duplicated(url)
  validate_doc_size(size[once], url[once])
}

# The findings of one outcome with a code, or NULL for none.
index_outcome_finding <- function(outcome, rule, base) {
  if (identical(outcome$kind, "missing-loc")) {
    return(index_missing_loc_schema_findings(outcome))
  }
  if (identical(outcome$kind, "unsupported-feed")) {
    meta <- source_meta(feed_children = outcome$final)
    return(validate_classification(meta, base))
  }
  if (!identical(rule$about, "source")) {
    return(index_event_finding(outcome, rule, base))
  }
  if (startsWith(rule$code, "FETCH_") && is.null(outcome$detail$cause)) {
    return(index_child_fetch_finding(outcome, rule))
  }
  index_child_parse_finding(outcome)
}

# A traversal event's finding. One about a child has a `#index-child:-:<url>`
# ref: the child may sit arbitrarily deep below `base`, so it has no position in
# the base document. A budget is about the run, never about the child in hand
# when it ran out, which would accuse an innocent document. That child is the
# evidence instead.
index_event_finding <- function(outcome, rule, base) {
  url <- index_outcome_subject(outcome)
  build_findings(
    layer = "index-expansion",
    code = rule$code,
    severity = rule$severity,
    subject_type = rule$about,
    subject_ref = if (identical(rule$about, "report")) {
      index_budget_subject_ref(base)
    } else {
      index_child_subject_ref(base, NA_integer_, url)
    },
    message = index_outcome_message(outcome),
    excerpt = url
  )
}

# The run-level subject_ref for a traversal-budget event: the traversal root
# with a `#report:<scope>` fragment (findings-contract.md).
index_budget_subject_ref <- function(base) {
  protocol_ref_fragment(base, "#report:traversal-budget")
}

# The finding for a child that was refused or could not be fetched, on the
# child as a submitted sitemap gets it, so a run that lost a child never reports
# that check as passed. A refused child is reported whatever its loc, and one
# that failed only for an absolute loc (index_child_absolute()).
index_child_fetch_finding <- function(outcome, rule) {
  url <- index_outcome_subject(outcome)
  if (!identical(outcome$kind, "refused") && !index_child_absolute(url)) {
    return(NULL)
  }
  build_findings(
    layer = "fetch",
    code = rule$code,
    severity = rule$severity,
    subject_type = "source",
    subject_ref = sitemap_subject_ref(url),
    message = index_outcome_message(outcome),
    excerpt = url,
    reason_code = outcome_detail(list(outcome), "reason_code")
  )
}

# TRUE when a child's loc is an absolute http(s) URL. A missing or relative
# loc is never fetched as itself, and the schema and protocol checks already
# report it on the index (SCHEMA_INVALID, PROTOCOL_URL_NOT_ABSOLUTE), so its
# failed fetch adds no FETCH_FAILED of its own.
index_child_absolute <- function(loc) {
  !is.na(loc) && nzchar(loc) && identical(loc_absoluteness(loc), "http(s)")
}

# The row for a child that was fetched but is not a sitemap: the one the same
# body gets when submitted alone (source_findings()), built by the same
# producers on the child's URL, so findings_dedup() keeps one when both are
# reported (SITE-eycxhdkj). Batched validation reports the decompression ceiling
# and text decode errors on the URL as listed, before redirects, from the
# condition.
index_child_parse_finding <- function(outcome) {
  cause <- outcome$detail$cause
  if (inherits(cause, "condition")) {
    submitted <- index_loc_key(outcome$listed)
    if (is.na(submitted)) {
      submitted <- outcome$listed
    }
    return(validate_failure_finding(list(normalized_url = submitted), cause))
  }
  ref <- sitemap_subject_ref(outcome$final)
  switch(
    outcome$kind,
    "html-page" = validate_classification(
      source_meta(html_masquerade = TRUE),
      ref
    ),
    "unsupported-root" = validate_classification(
      source_meta(unsupported_root = cause),
      ref
    ),
    "not-well-formed" = ,
    "other-format" = validate_classification(
      source_meta(not_well_formed = cause),
      ref
    ),
    "malformed-gzip" = decompression_source_finding(
      "UNSUPPORTED_MALFORMED_GZIP",
      ref,
      cause
    )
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
# (SITE-dmpiqaum). NULL for an entry without the documents: one of the root's,
# or one after the first in its index.
index_missing_loc_schema_findings <- function(outcome) {
  docs <- outcome$detail$docs
  if (is.null(docs)) {
    return(NULL)
  }
  ref <- sitemap_subject_ref(outcome$parent)
  full <- validate_schema(docs$full, ref)
  stripped <- validate_schema(docs$stripped, ref)
  full[!schema_row_keys(full) %in% schema_row_keys(stripped), , drop = FALSE]
}

# One string per schema finding row, from its code, ref, message and evidence.
schema_row_keys <- function(rows) {
  evidence <- vapply(rows$evidence, deparse1, character(1))
  paste(rows$code, rows$subject_ref, rows$message, evidence, sep = "\r")
}
