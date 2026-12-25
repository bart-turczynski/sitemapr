# Deterministic comparison of two `sitemap_audit` objects (SITE-cprripyn).
#
# `compare_sitemap_audits()` diffs two audits component-by-component and reports
# added / removed / changed rows per component. It is built for CI drift
# monitoring: re-running the same audit twice MUST yield an empty diff, so the
# comparison is (a) order-independent (rows are matched by a stable identity
# key, never by position) and (b) insensitive to run-varying metadata.
#
# Volatile columns excluded from change detection. The only clearly run-varying
# column in any component contract is `sources$timing` (elapsed fetch seconds;
# see `source_metadata()` in R/fetch-config.R). It is keyed out of the "changed"
# comparison so that two runs of the same audit do not diff on wall-clock. There
# is no `fetched_at`/timestamp column in the current source-metadata contract;
# `profile_id`, `bytes`, `status`, and the redirect/namespace list-columns are
# deterministic content and ARE compared. The urls, problems and tree carry only
# content columns and no volatile fields. Of a finding only the severity is
# compared.

# Per-component comparison spec: how to identify a row (`key`) and which columns
# to ignore when deciding whether a matched row "changed" (`ignore`). A `key` of
# "*" means the row's whole content is its identity (set semantics: a row is
# either present or absent, never "changed") — used for problems, where one
# present in one audit and not the other is added/removed.
#
# A finding is identified by what the problem is and where, and only another
# severity, or other `rulesets` that it falls under, change it (#82, #83). Its
# other columns depend on the settings of the
# run, the words of its message and its hint included, and `settings` in the
# result tells those. `compare` names the only columns to compare, in place of
# `ignore`. `repeats` says that equal rows are counted. Findings are compared
# ruleset by ruleset (audit_diff_findings()).
audit_diff_specs <- function() {
  list(
    urls = list(key = "loc", ignore = character(0)),
    findings = list(
      key = c("code", "subject_type", "subject_ref", "evidence"),
      compare = c("severity", "rulesets"),
      repeats = TRUE
    ),
    sources = list(key = "requested_url", ignore = "timing"),
    problems = list(key = "*", ignore = character(0)),
    tree = list(
      key = c("sitemap_url", "parent_sitemap", "depth"),
      ignore = character(0)
    )
  )
}

# Serialize one cell value (atomic scalar, atomic vector, or nested list) to a
# stable string, so list-columns (images/evidence/redirect_chain/...) compare
# structurally and reproducibly. Element order is preserved (producers emit it
# deterministically); names are kept for record-style list cells.
audit_diff_serialize_value <- function(x) {
  if (is.list(x)) {
    if (length(x) == 0L) {
      return("{}")
    }
    nms <- names(x)
    parts <- vapply(
      seq_along(x),
      function(i) {
        v <- audit_diff_serialize_value(x[[i]])
        if (!is.null(nms) && nzchar(nms[[i]])) paste0(nms[[i]], "=", v) else v
      },
      character(1L)
    )
    return(paste0("{", paste(parts, collapse = ","), "}"))
  }
  if (length(x) == 0L) {
    return("")
  }
  if (length(x) > 1L) {
    return(paste(
      vapply(x, audit_diff_serialize_value, character(1L)),
      collapse = ";"
    ))
  }
  if (is.na(x)) {
    return("<NA>")
  }
  as.character(x)
}

# `x` with a mark on its text in UTF-8. An audit made in the C locale has the
# name of a local file without one, which equals no marked name.
audit_diff_text <- function(x) {
  marked <- readable_text(x)
  ifelse(is.na(marked), x, marked)
}

# A per-row signature over `cols`, joined with the unit separator so distinct
# column layouts cannot collide. Returns a length-`nrow(df)` character vector
# (all-empty strings when `cols` is empty), independent of row order.
audit_diff_row_keys <- function(df, cols) {
  n <- nrow(df)
  if (length(cols) == 0L || n == 0L) {
    return(character(n))
  }
  parts <- lapply(cols, function(cn) {
    col <- df[[cn]]
    out <- if (is.list(col)) {
      vapply(col, audit_diff_serialize_value, character(1L))
    } else {
      out <- as.character(col)
      out[is.na(col)] <- "<NA>"
      out
    }
    audit_diff_text(out)
  })
  do.call(paste, c(parts, list(sep = "")))
}

# Deterministically order and slice the diff rows for one change class. A
# locale-independent radix sort on the key makes CI output reproducible.
audit_diff_slice <- function(df, idx, keyvec) {
  idx <- idx[byte_order(keyvec[idx])]
  out <- df[idx, , drop = FALSE]
  rownames(out) <- NULL
  out
}

# Resolve a spec `key` ("*" means "every column") against the actual frames.
audit_diff_key_cols <- function(spec_key, old_df, new_df) {
  if (identical(spec_key, "*")) {
    return(union(names(old_df), names(new_df)))
  }
  spec_key
}

# Diff one component: match rows by identity key, then classify. `added` and
# `removed` are set differences on the identity key; `changed` are keys present
# in both whose content signature (all columns except key and ignored) differs.
audit_diff_component <- function(old_df, new_df, spec) {
  key_cols <- audit_diff_key_cols(spec$key, old_df, new_df)
  content_cols <- intersect(
    spec$compare,
    intersect(names(old_df), names(new_df))
  )
  if (is.null(spec$compare)) {
    content_cols <- setdiff(names(new_df), c(key_cols, spec$ignore))
  }

  old_key <- audit_diff_row_keys(old_df, key_cols)
  new_key <- audit_diff_row_keys(new_df, key_cols)
  if (isTRUE(spec$repeats)) {
    old_sig <- audit_diff_row_keys(old_df, content_cols)
    new_sig <- audit_diff_row_keys(new_df, content_cols)
    return(audit_diff_repeats(
      list(rows = old_df, key = old_key, sig = old_sig),
      list(rows = new_df, key = new_key, sig = new_sig)
    ))
  }

  added <- which(!(new_key %in% old_key))
  removed <- which(!(old_key %in% new_key))

  changed <- integer(0)
  common <- intersect(new_key, old_key)
  if (length(common) > 0L && length(content_cols) > 0L) {
    old_sig <- audit_diff_row_keys(old_df, content_cols)[match(common, old_key)]
    new_sig <- audit_diff_row_keys(new_df, content_cols)[match(common, new_key)]
    drifted <- common[old_sig != new_sig]
    changed <- which(new_key %in% drifted)
  }

  list(
    added = audit_diff_slice(new_df, added, new_key),
    removed = audit_diff_slice(old_df, removed, old_key),
    changed = audit_diff_slice(new_df, changed, new_key)
  )
}

# The same for rows that can repeat: every row is used once. Equal rows cancel
# out first, one for one. Of what is left, rows with the same key are paired as
# changed, and the rest is added or removed.
audit_diff_repeats <- function(old, new) {
  old$key_sig <- paste(old$key, old$sig, sep = "\x1f")
  new$key_sig <- paste(new$key, new$sig, sep = "\x1f")
  old_left <- audit_diff_unpaired(old$key_sig, new$key_sig)
  new_left <- audit_diff_unpaired(new$key_sig, old$key_sig)
  # In a fixed order, so that the pairs do not depend on the order of the rows.
  old_left <- old_left[byte_order(old$key_sig[old_left])]
  new_left <- new_left[byte_order(new$key_sig[new_left])]
  removed <- audit_diff_unpaired(old$key[old_left], new$key[new_left])
  added <- audit_diff_unpaired(new$key[new_left], old$key[old_left])
  slice <- function(side, idx) audit_diff_slice(side$rows, idx, side$key_sig)
  list(
    added = slice(new, new_left[added]),
    removed = slice(old, old_left[removed]),
    changed = slice(new, new_left[setdiff(seq_along(new_left), added)])
  )
}

# Which of `x` are left when each of `y` takes away one equal to it.
audit_diff_unpaired <- function(x, y) {
  each <- function(v) paste(nth_of_equal(v), v)
  which(!each(x) %in% each(y))
}

# ---- rulesets ----------------------------------------------------------------

# The rules that an audit checked, one row for each with whether the `old` and
# the `new` audit did.
audit_diff_rulesets <- function(old, new) {
  old <- findings_rulesets(old$findings)
  new <- findings_rulesets(new$findings)
  names <- union(new, old)
  names <- names[order(match(names, sitemap_rulesets()))]
  tibble::tibble(ruleset = names, old = names %in% old, new = names %in% new)
}

# The diff of the findings of two audits with `rulesets`, from
# audit_diff_rulesets(). Audits that checked the same rules are compared as they
# are. So are findings that share none, such as those of validate_sitemap() and
# of validate_sitemap_ruleset() put into two sitemap_audit() calls (#82).
#
# Otherwise only the rules that both checked count. Under any other, a finding
# would be new or gone only because it was looked for in one of them. Each
# ruleset is compared on its own full table, and the differences are joined: the
# cap per code can leave a row out of the joined table of one audit for the sake
# of an engine that the other one did not check.
audit_diff_findings <- function(old, new, rulesets, spec) {
  shared <- rulesets$ruleset[rulesets$old & rulesets$new]
  if (length(shared) %in% c(0L, nrow(rulesets))) {
    return(audit_diff_component(old$findings, new$findings, spec))
  }
  views <- audit_diff_views(old, new, shared)
  # A row under one ruleset may still name the others of its audit.
  spec$compare <- "severity"
  diffs <- lapply(views, function(view) {
    audit_diff_component(view$old, view$new, spec)
  })
  if (length(diffs) == 1L) {
    return(diffs[[1L]])
  }
  key_of <- function(rows) {
    audit_diff_row_keys(rows, c(spec$key, spec$compare))
  }
  lapply(stats::setNames(nm = names(diffs[[1L]])), function(change) {
    rows <- join_rulesets(lapply(diffs, `[[`, change), key_of)
    audit_diff_slice(rows, seq_len(nrow(rows)), key_of(rows))
  })
}

# The findings of two audits under each of the rules `shared`. Where one of them
# no longer has its full tables, the rows of both are used, so that like is
# compared with like.
audit_diff_views <- function(old, new, shared) {
  full <- function(x) {
    audit_has_views(x) || length(findings_rulesets(x$findings)) == 1L
  }
  kept <- full(old) && full(new)
  view <- function(x, name) audit_view(x, name, kept && audit_has_views(x))
  lapply(stats::setNames(nm = shared), function(name) {
    list(old = view(old, name), new = view(new, name))
  })
}

# Says which rules were compared, where only one of the audits checked others.
audit_diff_print_rulesets <- function(x) {
  rules <- x$rulesets
  both <- rules$old & rules$new
  if (all(both)) {
    return(invisible())
  }
  if (!any(both)) {
    cat("  rules: none in both audits, so all findings were compared\n")
    return(invisible())
  }
  only <- c(
    if (any(rules$old & !both)) {
      paste("only old:", toString(rules$ruleset[rules$old & !both]))
    },
    if (any(rules$new & !both)) {
      paste("only new:", toString(rules$ruleset[rules$new & !both]))
    }
  )
  cat(sprintf(
    "  rules compared: %s (%s)\n",
    toString(rules$ruleset[both]),
    paste(only, collapse = "; ")
  ))
}

# ---- settings ----------------------------------------------------------------

# The settings of both audits (run_settings()), one row per setting.
# "unknown" stands for one that an audit does not record: a finding table built
# by hand, or saved by a version before #82, records none.
# The attribute `unrecorded` names the audits without any, for print().
audit_diff_settings <- function(old, new) {
  unrecorded <- audit_diff_unrecorded(old, new)
  old <- findings_settings(old$findings)
  new <- findings_settings(new$findings)
  names <- union(names(new), names(old))
  value <- function(settings) {
    out <- unname(settings[names])
    if (is.null(out)) {
      out <- rep(NA_character_, length(names))
    }
    out
  }
  old <- value(old)
  new <- value(new)
  differs <- old != new
  old[is.na(old)] <- "unknown"
  new[is.na(new)] <- "unknown"
  out <- tibble::tibble(
    setting = as.character(names),
    old = old,
    new = new,
    differs = differs
  )
  attr(out, "unrecorded") <- unrecorded
  out
}

# Which audits have findings, but no record of the settings they came from.
audit_diff_unrecorded <- function(old, new) {
  unrecorded <- vapply(
    list(old = old, new = new),
    function(audit) is.null(findings_settings(audit$findings)),
    logical(1L)
  )
  # Without findings on either side, no setting can have mattered.
  rows <- nrow(old$findings) + nrow(new$findings)
  if (all(unrecorded) && rows == 0L) {
    return(character(0))
  }
  names(unrecorded)[unrecorded]
}

audit_diff_print_settings <- function(x) {
  unrecorded <- attr(x$settings, "unrecorded")
  if (length(unrecorded) > 0L) {
    which <- paste(unrecorded, collapse = " and ")
    cat(sprintf("  settings unknown: %s\n", which))
    return(invisible())
  }
  # NA is a setting that one of the audits does not record.
  differs <- x$settings$differs
  rows <- x$settings[is.na(differs) | differs, ]
  if (NROW(rows) > 0L) {
    cat("  settings differ:\n")
    cat(
      sprintf("    %s: %s -> %s\n", rows$setting, rows$old, rows$new),
      sep = ""
    )
  }
  invisible()
}

# ---- the diff object ---------------------------------------------------------

# Bare constructor for the classed diff object.
new_sitemap_audit_diff <- function(components, settings, rulesets) {
  structure(
    list(components = components, settings = settings, rulesets = rulesets),
    class = "sitemap_audit_diff"
  )
}

audit_diff_check_class <- function(x) {
  if (!inherits(x, "sitemap_audit_diff")) {
    rlang::abort(
      "`x` must be a `sitemap_audit_diff` object.",
      class = "sitemapr_bad_input"
    )
  }
  invisible(x)
}

# One row per component with its added / removed / changed row counts, in the
# canonical component order.
audit_diff_counts <- function(x) {
  names_v <- names(x$components)
  count_class <- function(cls) {
    unname(vapply(
      names_v,
      function(n) nrow(x$components[[n]][[cls]]),
      integer(1L)
    ))
  }
  tibble::tibble(
    component = names_v,
    added = count_class("added"),
    removed = count_class("removed"),
    changed = count_class("changed")
  )
}

#' Compare two sitemap audits
#'
#' Deterministically diffs two [sitemap_audit()] objects component-by-component
#' and reports which rows were added, removed, or changed. Built for CI drift
#' monitoring (e.g. a scheduled job that flags when a site's sitemap audit
#' changes): comparing an audit to an identically-recomputed copy of itself
#' always yields an empty diff.
#'
#' Rows are matched by identity key. For repeated keys the component comparison
#' compares the first matching row on each side for changes. Keys are `loc` for
#' `urls`;
#' `requested_url` for `sources`; `sitemap_url` + `parent_sitemap` + `depth` for
#' `tree`; and the whole row for `problems`.
#'
#' A finding is identified by what the problem is and where: its `code`,
#' `subject_type`, `subject_ref` and `evidence`. The same problem with another
#' `severity` is changed. Equal findings are counted, so one of two that is gone
#' is removed. The other columns are not compared, as they depend on the
#' settings too: a message can name the engine, for example. A `subject_ref` has
#' the position of an entry, so a URL added at the top of a sitemap gives the
#' problems below it as removed and added.
#'
#' When the audits were made with different settings, for example under stricter
#' rules, a finding can be new or gone for that reason alone. The result
#' therefore has the settings of both, and `print()` shows those that differ.
#'
#' Of two audits made with other `checks` in [audit_sitemap()], only the
#' findings under the rules that both checked are compared, so that a new engine
#' does not look like a change on the site. The column `rulesets` then names
#' those a difference falls under. With the same engines in both audits, a
#' finding that falls under other rules than before is changed too. Checks other
#' than rules, such as `"robots"`, are a setting: their findings are new when
#' the second audit adds them.
#'
#' Change detection ignores run-varying metadata so re-running the same audit
#' does not show spurious diffs: the elapsed-fetch column `sources$timing` is
#' excluded from the comparison. All other columns of `urls`, `sources`,
#' `problems` and `tree` are compared.
#'
#' @param old,new `sitemap_audit` objects (the baseline and the new capture).
#' @param coverage Set to `TRUE` to interpret missing URLs using both audits'
#'   source evidence. For confirmation, save both [audit_sitemap()] captures
#'   with `coverage = TRUE`. Defaults to `FALSE`. No documents are fetched.
#' @return A `sitemap_audit_diff`: a classed list whose `components` element
#'   holds, for each of `urls`, `findings`, `sources`, `problems`, and `tree`, a
#'   list of `added`, `removed`, and `changed` tibbles (each carrying the
#'   component's columns, deterministically ordered by key). Use
#'   [audit_unchanged()] to test whether anything changed, and `summary()` for a
#'   per-component count table. Both use only the component differences.
#'
#'   Its `settings` element is a tibble with a row per `setting` that decides
#'   which findings an audit has, its text in the `old` and the `new` audit, and
#'   whether it `differs`. A setting that an audit does not record, because it
#'   was saved by an earlier version or its findings were built or joined by
#'   hand, is `"unknown"`, and `differs` is `NA`. The settings come from the run
#'   that made the findings. The user agent and the request policy are not
#'   recorded.
#'
#'   Its `rulesets` element is a tibble with a row per `ruleset` that an audit
#'   checked, and whether the `old` and the `new` one did. The findings under
#'   those that both checked were compared, or all of them where the audits have
#'   no rules in common, as with findings joined by hand.
#'
#'   With `coverage = TRUE`, two extra tibbles accompany the components.
#'   `coverage` has one row with the `old` and `new` capture states and their
#'   `comparison`. Only complete captures with matching requests, redirects
#'   and tree lineage are comparable. A changed lineage is ambiguous.
#'   Failed, truncated, streamed, incomplete, ambiguous or unknown captures
#'   leave absence unobserved. Confirmation requires collected XML URL sets
#'   with matching per-source tree counts and source checks. Older audits and
#'   directly submitted leaves without tree counts lack this evidence.
#'
#'   `missing_urls` lists each exact `source_sitemap` and `loc` pair whose
#'   `new_count` is below its `old_count`, ordered by source and location.
#'   The `status` is `unobserved` unless the captures are comparable.
#'   Then `confirmed_absent` means the URL is missing throughout the new
#'   capture, `absent_from_source` means another source still lists it, and
#'   `fewer_occurrences` means this source still lists it. None implies
#'   deletion of the page from the site.
#' @seealso [sitemap_audit()] for the compared container, and
#'   [audit_unchanged()] for the "did anything change?" predicate.
#' @export
#' @examples
#' base <- paste0(
#'   '<urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">',
#'   "<url><loc>https://example.com/</loc></url>",
#'   "<url><loc>https://example.com/a</loc></url></urlset>"
#' )
#' moved <- paste0(
#'   '<urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">',
#'   "<url><loc>https://example.com/</loc></url>",
#'   "<url><loc>https://example.com/b</loc></url></urlset>"
#' )
#' p1 <- tempfile(fileext = ".xml")
#' p2 <- tempfile(fileext = ".xml")
#' writeLines(base, p1)
#' writeLines(moved, p2)
#'
#' old <- sitemap_audit(urls = read_sitemap(p1))
#' new <- sitemap_audit(urls = read_sitemap(p2))
#' d <- compare_sitemap_audits(old, new)
#' d
#' summary(d)
#'
#' # These partial audits lack evidence to confirm a removal.
#' interpreted <- compare_sitemap_audits(old, new, coverage = TRUE)
#' interpreted$coverage
#' interpreted$missing_urls
#'
#' # An audit compared with itself has an empty diff.
#' audit_unchanged(compare_sitemap_audits(old, old))
compare_sitemap_audits <- function(old, new, coverage = FALSE) {
  audit_diff_require_audit(old, "old")
  audit_diff_require_audit(new, "new")
  check_switch(coverage, "coverage")

  specs <- audit_diff_specs()
  names_v <- audit_component_names()
  rulesets <- audit_diff_rulesets(old, new)
  components <- lapply(names_v, function(nm) {
    if (identical(nm, "findings")) {
      return(audit_diff_findings(old, new, rulesets, specs[[nm]]))
    }
    audit_diff_component(old[[nm]], new[[nm]], specs[[nm]])
  })
  names(components) <- names_v
  out <- new_sitemap_audit_diff(
    components,
    audit_diff_settings(old, new),
    rulesets
  )
  if (coverage) {
    out$coverage <- audit_diff_coverage(old, new)
    out$missing_urls <- audit_missing_urls(old$urls, new$urls, out$coverage)
  }
  out
}

audit_diff_require_audit <- function(x, arg) {
  if (!inherits(x, "sitemap_audit")) {
    rlang::abort(
      sprintf("`%s` must be a `sitemap_audit` object.", arg),
      class = "sitemapr_bad_input"
    )
  }
  invisible(x)
}

#' Did a sitemap-audit comparison find any change?
#'
#' The "did anything change?" predicate for a [compare_sitemap_audits()] result:
#' `TRUE` when the two audits are identical (an empty diff), `FALSE` otherwise.
#' It is about the content only: two audits made with different settings are
#' unchanged when they found the same.
#'
#' @param x A `sitemap_audit_diff`, as returned by [compare_sitemap_audits()].
#' @return A length-one logical: `TRUE` if no rows were added, removed, or
#'   changed in any component, else `FALSE`.
#' @seealso [compare_sitemap_audits()].
#' @export
#' @examples
#' xml <- paste0(
#'   '<urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">',
#'   "<url><loc>https://example.com/</loc></url></urlset>"
#' )
#' path <- tempfile(fileext = ".xml")
#' writeLines(xml, path)
#' audit <- sitemap_audit(urls = read_sitemap(path))
#'
#' audit_unchanged(compare_sitemap_audits(audit, audit))
audit_unchanged <- function(x) {
  audit_diff_check_class(x)
  counts <- audit_diff_counts(x)
  sum(counts$added, counts$removed, counts$changed) == 0L
}

#' @param x,object,... A `sitemap_audit_diff` object and ignored extra
#'   arguments, for the `print()`/`summary()` methods.
#' @rdname compare_sitemap_audits
#' @export
print.sitemap_audit_diff <- function(x, ...) {
  counts <- audit_diff_counts(x)
  total <- sum(counts$added, counts$removed, counts$changed)
  cat("<sitemap_audit_diff>\n")
  if (total == 0L) {
    cat("  no changes\n")
    audit_diff_print_rulesets(x)
    audit_diff_print_settings(x)
    return(invisible(x))
  }
  for (i in seq_len(nrow(counts))) {
    cat(sprintf(
      "  %-9s +%d  -%d  ~%d\n",
      counts$component[[i]],
      counts$added[[i]],
      counts$removed[[i]],
      counts$changed[[i]]
    ))
  }
  audit_diff_print_rulesets(x)
  audit_diff_print_settings(x)
  invisible(x)
}

#' @rdname compare_sitemap_audits
#' @export
summary.sitemap_audit_diff <- function(object, ...) {
  audit_diff_counts(object)
}
