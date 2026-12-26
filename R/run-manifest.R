# The run manifest: what one call checked on each source, and what it missed
# (ADR-014).
#
# The findings tibble says what fired. It cannot say whether a check that did
# not fire ran at all: `check_robots = TRUE` leaves no row when every URL is
# allowed, and an inflated gzip document's root is gone from the result. The RUN
# knows these facts and the RESULT forgets them, so the code that runs a check
# records it here, and the report reads it back.
#
# One attribute, `run_manifest`, holds all of it. It is an attribute and never a
# column because the ten columns are the public contract (schema v1).
# `layers_run`, `page_coverage`, `ruleset_run` and `source_checks` are the
# documented views: run_manifest_stamp() writes them from the manifest, and
# nothing in this package reads them back.
#
# This file owns the shape (run_manifest()), the joining across sources
# (run_manifest_combine()), the attribute (run_manifest_stamp()), and the
# readers (findings_*()). What each fact means is with its producer:
# R/check-evidence.R, R/source-checks.R and R/page-findings.R.

# ---- recording ---------------------------------------------------------------

# A source-scoped collector. It rides on the resolved source
# (`src$layer_sink`), as `robots_ua` and `page_sink` do, so recording costs no
# new function argument. source_views() turns it into that source's manifest.
#
# `layers` names only what the result cannot prove by itself: `schema`,
# `robots`, and `discovery`, which audit_sitemap(from = "root") records. The
# ARCHIVE path is not a gap: validate_archive_parts() reaches no
# validate_schema() call, so a `.tar.gz` genuinely has no schema check.
layer_sink_new <- function() {
  sink <- new.env(parent = emptyenv())
  sink$layers <- character(0)
  sink$checks <- new_entries()
  # An environment and a counter, as an index can add 50,000 records.
  sink$evidence <- new.env(parent = emptyenv())
  sink$count <- 0L
  sink$profiles <- list()
  # By source with elements inside an XML entity: may one hold an address?
  sink$hidden <- new.env(parent = emptyenv())
  # By source: the rulesets under which a page is out of its scope, where that
  # is not all of them (record_source_checks()).
  sink$fired_under <- new.env(parent = emptyenv())
  sink
}

# Record `layer` as exercised. NULL-safe, so an internal producer called
# directly (or from a test) with no sink is a no-op rather than an error.
layer_sink_record <- function(sink, layer) {
  if (is.null(sink)) {
    return(invisible(NULL))
  }
  if (!layer %in% sink$layers) {
    sink$layers <- c(sink$layers, layer)
  }
  invisible(NULL)
}

# Add what `from`, the sink of a streamed expansion, recorded to `sink`.
layer_sink_join <- function(sink, from) {
  for (checks in entry_list(from$checks)) {
    add_entry(sink$checks, checks)
  }
  for (record in sink_records(from)) {
    sink_add_record(sink, record)
  }
  new <- setdiff(names(from$profiles), names(sink$profiles))
  sink$profiles <- c(sink$profiles, from$profiles[new])
  for (source in ls(from$fired_under, all.names = TRUE)) {
    sink$fired_under[[source]] <- union(
      sink$fired_under[[source]],
      from$fired_under[[source]]
    )
  }
  invisible(NULL)
}

# ---- shape -------------------------------------------------------------------

# One manifest. What depends on the rules a run applied is kept per ruleset, so
# a run can hold several (#83); the rest describes the documents and is shared.
#
#   rulesets          named by ruleset, `sitemaps.org` for the baseline, which
#                     an audit always has (join_views()). Each
#                     entry has `checks`, the source_check_rows() of every
#                     source, or NULL when none were recorded, `evidence`, what
#                     each stage did with each source (R/check-evidence.R), NULL
#                     when nothing was recorded, and `totals`, the real count
#                     of each capped code under that ruleset (named integer).
#   totals            the real count of each capped code in the whole table, one
#                     per row. A row can fall under several rulesets (#83), so
#                     this is not the sum of theirs, and cannot be worked out
#                     from them once rows are gone.
#   levels            the same count per severity of each capped code: a data
#                     frame of the findings_level_key(), its `total`, the rows
#                     the cap `kept`, and the `problems` counted at this level
#                     (findings_counted()). NULL when nothing was capped.
#   cut               a record of all rows of each capped code, for
#                     compare_sitemap_audits() (findings_cut_record()). NULL
#                     when nothing was capped.
#   rows              the number of rows per code of the table the manifest was
#                     put on (run_manifest_stamp()). A table with others is no
#                     longer what this run found.
#   layers            layers that ran and may have left no trace.
#   page_coverage     page_coverage_attr() of the call, NULL without page
#                     inspection.
#   settings          what the call was asked to do, as text by name
#                     (run_settings()), for compare_sitemap_audits(). It belongs
#                     to the call, so run_manifest_set_settings() adds it once,
#                     last, and joining drops it.
#
# `ruleset` is a name or the spec of findings_ruleset_spec(), whose NULL is the
# baseline.
run_manifest <- function(
  ruleset = NULL,
  checks = NULL,
  evidence = NULL,
  layers = character(0),
  page_coverage = NULL
) {
  entry <- list(
    checks = checks,
    evidence = evidence,
    totals = no_capped_codes()
  )
  list(
    rulesets = stats::setNames(list(entry), run_manifest_ruleset_name(ruleset)),
    totals = no_capped_codes(),
    levels = NULL,
    cut = NULL,
    layers = layers,
    page_coverage = page_coverage
  )
}

run_manifest_baseline <- "sitemaps.org"

run_manifest_ruleset_name <- function(ruleset) {
  if (is.null(ruleset)) {
    return(run_manifest_baseline)
  }
  if (is.list(ruleset)) ruleset$ruleset else ruleset
}

no_capped_codes <- function() {
  stats::setNames(integer(0), character(0))
}

# ---- joining -----------------------------------------------------------------

# Join the manifests of one call's parts, in order; a NULL part has nothing to
# add. A layer one source exercised was exercised by the call. Checks stay
# apart by ruleset, so a source checked under one says nothing about another.
#
# All `totals`, `levels` and `cut` are dropped: they cannot be added up, since
# findings of two sources may be duplicates. findings_cap_per_code() sets them
# once, last, on the joined findings.
run_manifest_combine <- function(manifests) {
  manifests <- Filter(Negate(is.null), manifests)
  field <- function(name) lapply(manifests, `[[`, name)
  by_ruleset <- field("rulesets")
  rulesets <- unique(unlist(lapply(by_ruleset, names)))
  entries <- lapply(rulesets, function(ruleset) {
    checks <- lapply(by_ruleset, function(x) x[[ruleset]]$checks)
    evidence <- lapply(by_ruleset, function(x) x[[ruleset]]$evidence)
    list(
      checks = do.call(rbind, checks),
      evidence = combine_evidence(evidence),
      totals = no_capped_codes()
    )
  })
  # Page inspection runs once per call, over every source's pages together.
  coverage <- Filter(Negate(is.null), field("page_coverage"))
  stopifnot(length(coverage) <= 1L)
  list(
    rulesets = stats::setNames(entries, rulesets),
    totals = no_capped_codes(),
    levels = NULL,
    cut = NULL,
    layers = as.character(unique(unlist(field("layers")))),
    page_coverage = if (length(coverage) > 0L) coverage[[1L]]
  )
}

# Set the capped totals: `totals` of the whole table, `by_ruleset`, a list of
# each ruleset's own, by name, and `levels` and `cut` as in run_manifest(). A
# hand-built findings table has no manifest, so it gets one here.
run_manifest_set_totals <- function(
  manifest,
  totals,
  by_ruleset,
  levels = NULL,
  cut = NULL
) {
  if (is.null(manifest)) {
    manifest <- run_manifest(names(by_ruleset)[[1L]])
  }
  manifest$totals <- totals
  manifest$levels <- levels
  manifest$cut <- cut
  for (name in names(by_ruleset)) {
    manifest$rulesets[[name]]$totals <- by_ruleset[[name]]
  }
  manifest
}

# ---- the settings of the call ------------------------------------------------

# The settings that decide which findings a call gives, as text by name: of
# `run`, a source_run(), under `rulesets`, some of its own by name, and what its
# entry point passes as `from` and `inspect_pages`. Every call has every name,
# so one that is missing was not known to the version that recorded it. The
# request policy is left out, as it holds credentials, and so is the user agent.
run_settings <- function(
  run,
  rulesets = names(run$checks$rulesets),
  from = "sitemap",
  inspect_pages = FALSE
) {
  checks <- run$checks
  revision <- lapply(stats::setNames(nm = rulesets), ruleset_revision)
  engines <- setdiff(rulesets, run_manifest_baseline)
  settings <- list(
    mode = checks$mode,
    sitemap_ruleset = toString(rulesets),
    ruleset_revision = if (length(revision) > 1L) revision else revision[[1L]],
    # The engines of one call have the same context.
    context = if (length(engines) > 0L) {
      checks$rulesets[[engines[[1L]]]]$context
    },
    check_robots = robots_setting(checks$robots_ctx, rulesets),
    inspect_pages = inspect_pages,
    from = from,
    offline = run$offline,
    max_findings_per_code = findings_per_code_cap()
  )
  limits <- c(limits = run$limits, index_limits = run$index_limits)
  vapply(c(settings, limits, option_limits()), setting_text, "")
}

# The crawler that each of `rulesets` asks robots.txt for, or one for all. A
# preset's name is no setting: its values are.
robots_setting <- function(context, rulesets) {
  if (is.null(context)) {
    return(FALSE)
  }
  axes <- lapply(robots_contexts(context), function(one) {
    unclass(one)[robots_axes]
  })
  if (length(axes) > 1L) {
    axes <- axes[rulesets]
  }
  if (length(axes) > 1L) axes else axes[[1L]]
}

# The limits that only an option sets. A bad one warns where it is used.
option_limits <- function() {
  suppressWarnings(c(
    protocol_limits = protocol_limits(),
    archive_limits = archive_limits(),
    max_decompressed = default_max_decompressed()
  ))
}

# One setting as text. Numbers are written out in full, so 20 and 20L are the
# same.
setting_text <- function(x) {
  if (length(x) == 0L) {
    return("none")
  }
  if (is.list(x)) {
    return(paste0(names(x), ": ", lapply(x, setting_text), collapse = ", "))
  }
  if (is.numeric(x)) {
    x <- number_text(x)
  }
  paste(x, collapse = " ")
}

run_manifest_set_settings <- function(findings, settings) {
  manifest <- findings_manifest(findings)
  if (!is.null(manifest)) {
    manifest$settings <- settings
    attr(findings, "run_manifest") <- manifest
  }
  findings
}

# ---- the attribute -----------------------------------------------------------

# Put `manifest` on a findings tibble and write the documented attributes from
# it. An empty fact leaves its attribute off, so an absent one never claims
# anything. This REPLACES what the tibble carried: `[`, rbind() and
# tibble::new_tibble() keep the attributes of their first input, so a joined
# table starts out with the first source's manifest.
run_manifest_stamp <- function(findings, manifest) {
  overlays <- setdiff(names(manifest$rulesets), run_manifest_baseline)
  manifest$rows <- findings_row_counts(findings)
  attr(findings, "run_manifest") <- manifest
  attr(findings, "layers_run") <- if (length(manifest$layers) > 0L) {
    manifest$layers
  }
  attr(findings, "page_coverage") <- manifest$page_coverage
  attr(findings, "ruleset_run") <- if (length(overlays) > 0L) overlays
  attr(findings, "source_checks") <- run_manifest_checks(manifest)
  findings
}

# The number of rows per code, which a filtered or joined table does not keep.
findings_row_counts <- function(findings) {
  codes <- sort(unique(as.character(findings$code)), method = "radix")
  table <- tabulate(match(findings$code, codes), length(codes))
  stats::setNames(table, codes)
}

# Every ruleset's checks as one table. A `ruleset` column tells them apart, but
# only where a run has several: one ruleset keeps the documented columns.
run_manifest_checks <- function(manifest) {
  checks <- lapply(manifest$rulesets, `[[`, "checks")
  if (length(checks) > 1L) {
    checks <- Map(run_manifest_label_checks, checks, names(checks))
  }
  do.call(rbind, unname(checks))
}

run_manifest_label_checks <- function(checks, ruleset) {
  if (is.null(checks)) {
    return(NULL)
  }
  cbind(ruleset = rep(ruleset, nrow(checks)), checks)
}

# ---- readers -----------------------------------------------------------------
#
# The only way the package reads a manifest. A table without one, hand-built or
# from an older version, answers with the empty value of each fact.

findings_manifest <- function(findings) {
  attr(findings, "run_manifest", exact = TRUE)
}

# Whether the table still has the rows it was stamped with. `[` and rbind() keep
# the attribute, so a table a user filtered or joined carries the manifest of a
# run whose findings it no longer shows.
findings_unchanged <- function(findings) {
  identical(findings_manifest(findings)$rows, findings_row_counts(findings))
}

# One ruleset's part. `ruleset` may be left out for a run of one.
findings_manifest_ruleset <- function(findings, ruleset = NULL) {
  rulesets <- findings_manifest(findings)$rulesets
  if (!is.null(ruleset)) {
    return(rulesets[[ruleset]])
  }
  stopifnot(length(rulesets) <= 1L)
  if (length(rulesets) > 0L) rulesets[[1L]]
}

# The ruleset to ask about something that no ruleset changes, such as whether a
# source was read: the first of a run, which is the baseline in an audit.
findings_first_ruleset <- function(findings) {
  names(findings_manifest(findings)$rulesets)[1L]
}

# The engine rulesets a run applied: none for a baseline run. The additive
# `ruleset` column has the name too, but per ROW, so a clean run has no value
# there just when the report needs it (SITE-lbhbltzf).
findings_ruleset_run <- function(findings) {
  names <- names(findings_manifest(findings)$rulesets)
  setdiff(as.character(names), run_manifest_baseline)
}

# The settings of the run, NULL where they were not recorded. A table with more
# rows of a code than the run gave was joined by hand from several, and has the
# manifest of the first alone.
findings_settings <- function(findings) {
  manifest <- findings_manifest(findings)
  rows <- findings_row_counts(findings)
  known <- manifest$rows[names(rows)]
  if (any(is.na(known) | rows > known)) {
    return(NULL)
  }
  manifest$settings
}

findings_source_checks <- function(findings, ruleset = NULL) {
  findings_manifest_ruleset(findings, ruleset)$checks
}

# What each stage did with each source, as one row per piece of evidence.
# NULL where nothing was recorded.
findings_evidence <- function(findings, ruleset = NULL) {
  part <- findings_manifest_ruleset(findings, ruleset)
  if (is.null(part$evidence)) {
    return(NULL)
  }
  rows <- evidence_rows(part$evidence)
  rows <- rbind(rows, source_check_evidence(part$checks, rows))
  exclude_strict_stages(rows, part$evidence$strict)
}

# The real count of every capped code, in the whole table or under one ruleset.
# For any other code the rows are the count.
findings_precap_totals <- function(findings, ruleset = NULL) {
  part <- if (is.null(ruleset)) {
    findings_manifest(findings)
  } else {
    findings_manifest_ruleset(findings, ruleset)
  }
  totals <- part$totals
  if (is.null(totals)) no_capped_codes() else totals
}

# The same per code and severity, as in run_manifest(). A table that no longer
# has the rows `kept` says was filtered or joined since the cap, so its rows are
# all that can be counted. A manifest from before audits had several rulesets
# has no `problems`: each row was one.
findings_precap_levels <- function(findings) {
  levels <- findings_manifest(findings)$levels
  if (!is.null(levels) && is.null(levels[["problems"]])) {
    levels$problems <- levels$total
  }
  levels
}
