# The one constructor of producer findings, for every layer. Internal only.
#
# A producer passes vectors and gets one table: `build_findings()` is called
# once per rule, on every row the rule found, never once per finding.
# `bind_findings()` joins the tables of several rules. Building a tibble per
# finding made validation of a large sitemap take minutes (#75).
#
# The columns are the 8-column producer shape of docs/findings-contract.md
# (`code, severity, layer, subject_type, subject_ref, message, evidence,
# is_strict_only`), then the optional ones a producer passes: `context` and
# `provenance` ride the schema-v2 additive surface, and a producer or a
# decorator (R/page-robots-trap.R) may add `remediation_hint`. Layer F adds the
# rest (R/findings-assemble.R).

# One finding per element of the arguments. Each has one value per finding or a
# single value for all of them; an argument of length zero means no findings.
# `subject_ref = NULL` is a document without a URL (NA). `excerpt`, `line` and
# `column` make the `evidence` cells, with the excerpt cut to `excerpt_max`
# characters. `context` is a list with one entry per finding. `lines`
# is that of message_text().
build_findings <- function(
  layer,
  code,
  severity,
  subject_type,
  subject_ref,
  message,
  excerpt = NA_character_,
  line = NA_integer_,
  column = NA_integer_,
  is_strict_only = FALSE,
  excerpt_max = 500L,
  context = NULL,
  provenance = NULL,
  reason_code = NA_character_,
  lines = FALSE
) {
  if (is.null(subject_ref)) {
    subject_ref <- NA_character_
  }
  cols <- list(
    code = as.character(code),
    severity = as.character(severity),
    layer = as.character(layer),
    subject_type = as.character(subject_type),
    subject_ref = as.character(subject_ref),
    message = message_text(as.character(message), lines),
    evidence = finding_evidence(
      excerpt,
      line,
      column,
      excerpt_max,
      reason_code
    ),
    is_strict_only = as.logical(is_strict_only)
  )
  cols$context <- context
  if (!is.null(provenance)) {
    cols$provenance <- as.character(provenance)
  }
  sizes <- lengths(cols)
  n <- if (any(sizes == 0L)) 0L else max(sizes)
  if (n > 0L && !all(sizes %in% c(1L, n))) {
    stop("Finding fields must have one value, or one per finding.")
  }
  new_findings(lapply(cols, rep_len, n), n)
}

new_findings <- function(cols, n) {
  tibble::new_tibble(cols, nrow = n)
}

# No findings, in the shape every producer returns.
empty_findings <- function() {
  build_findings(
    layer = character(0),
    code = character(0),
    severity = character(0),
    subject_type = character(0),
    subject_ref = character(0),
    message = character(0)
  )
}

# The `evidence` column: a list of `list(excerpt, line, column)` cells, each
# excerpt cut to the contract's cap (findings-contract.md). A cell has a fourth
# field, `reason_code`, only where ssrfr gave a code (R/refusal.R).
finding_evidence <- function(
  excerpt = NA_character_,
  line = NA_integer_,
  column = NA_integer_,
  excerpt_max = 500L,
  reason_code = NA_character_
) {
  if (length(excerpt) == 0L) {
    return(list())
  }
  present <- !is.na(excerpt)
  if (any(present)) {
    excerpt[present] <- substr(excerpt[present], 1L, excerpt_max)
  }
  cells <- .mapply(
    function(excerpt, line, column) {
      list(excerpt = excerpt, line = line, column = column)
    },
    list(
      excerpt = unname(excerpt),
      line = as.integer(line),
      column = as.integer(column)
    ),
    NULL
  )
  reason_code <- rep_len(as.character(reason_code), length(cells))
  for (i in which(!is.na(reason_code))) {
    cells[[i]]$reason_code <- reason_code[[i]]
  }
  cells
}

# Join producer tables in the order given; NULL and zero-row ones drop out. A
# table without an optional column that another one has gets the empty value.
bind_findings <- function(parts) {
  sizes <- vapply(parts, NROW, integer(1L))
  parts <- parts[sizes > 0L]
  if (length(parts) == 0L) {
    return(empty_findings())
  }
  if (length(parts) == 1L) {
    return(parts[[1L]])
  }
  cols <- unique(unlist(lapply(parts, names)))
  names(cols) <- cols
  joined <- lapply(cols, function(col) {
    do.call(c, unname(lapply(parts, findings_column, col)))
  })
  new_findings(joined, sum(sizes))
}

findings_column <- function(part, col) {
  if (!is.null(part[[col]])) {
    return(part[[col]])
  }
  if (identical(col, "context")) {
    vector("list", nrow(part))
  } else {
    rep(NA_character_, nrow(part))
  }
}

# A rule's findings with the position of each in the document, for a producer
# whose rules each scan every entry: `bind_findings_at()` joins such tables in
# document order, by position and then rule by rule.
findings_at <- function(at, findings) {
  list(at = at, findings = findings)
}

bind_findings_at <- function(parts) {
  out <- bind_findings(lapply(parts, `[[`, "findings"))
  at <- as.integer(unlist(lapply(parts, `[[`, "at")))
  out[order(at), , drop = FALSE]
}
