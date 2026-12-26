# One run of the checks for several rulesets (#83).
#
# A source is read and checked once, whatever the number of rulesets. A few
# checks depend on the rules: the scope of a page, the decoded length of a URL
# (R/protocol-loc.R), Yandex's limits per tag, whether an engine takes a feed,
# and the scope of an index child. They get every ruleset of the run and mark
# each finding with those it is for, in an internal column `rulesets`. A finding
# without a mark is for all of them.
#
# The findings are then assembled once for each ruleset, from those that are for
# it: its severities, its provenance, its context and its run manifest. Such a
# table is a "view". validate_sitemap*() run one ruleset and return its view, so
# the view of an engine in an audit is what validate_sitemap_ruleset() returns.

# The rulesets of a run, by name, each as findings_ruleset_spec() gives it: NULL
# for the baseline.
ruleset_specs <- function(
  names = run_manifest_baseline,
  context = ruleset_context()
) {
  specs <- lapply(names, findings_ruleset_spec, context = context)
  stats::setNames(specs, names)
}

# `make(ruleset, name)` for each of `rulesets`, by name.
each_ruleset <- function(rulesets, make) {
  out <- lapply(names(rulesets), function(name) make(rulesets[[name]], name))
  stats::setNames(out, names(rulesets))
}

# ---- marks -------------------------------------------------------------------

# Several rulesets are one text, in the order of the run: "google, bing". Text
# prints in a table and survives a CSV file.

# Which of the texts `marks` name the ruleset `name`.
marks_ruleset <- function(marks, name) {
  sets <- unique(marks)
  named <- vapply(strsplit(sets, ", ", fixed = TRUE), is.element, NA, el = name)
  marks %in% sets[named]
}

# What `check(ruleset)` finds under each of `rulesets`, marked with it.
under_each_ruleset <- function(rulesets, check) {
  if (length(rulesets) == 1L) {
    return(check(rulesets[[1L]]))
  }
  bind_findings(each_ruleset(rulesets, function(ruleset, name) {
    found <- check(ruleset)
    found$rulesets <- rep(name, nrow(found))
    found
  }))
}

# The marks of the rows `at` of `flags`, a logical matrix with a column per
# ruleset, or a vector where the ruleset makes no difference. NULL if every row
# is for every ruleset.
flag_marks <- function(flags, at) {
  if (!is.matrix(flags)) {
    return(NULL)
  }
  flags <- flags[at, , drop = FALSE]
  if (all(flags)) {
    return(NULL)
  }
  marks <- ruleset_marks(flags)
  marks[rowSums(flags) == ncol(flags)] <- NA
  marks
}

# The mark of each row of `flags`, a logical matrix with a column per ruleset.
# Makes only as many texts as there are different rows.
ruleset_marks <- function(flags) {
  set <- as.vector(flags %*% 2^(seq_len(ncol(flags)) - 1L))
  first <- which(!duplicated(set))
  marks <- vapply(
    first,
    function(i) toString(colnames(flags)[flags[i, ]]),
    ""
  )
  marks[match(set, set[first])]
}

# The findings that are for the ruleset `name`, without the marks.
findings_for_ruleset <- function(findings, name) {
  marks <- findings[["rulesets"]]
  if (is.null(marks)) {
    return(findings)
  }
  findings$rulesets <- NULL
  findings[is.na(marks) | marks_ruleset(marks, name), , drop = FALSE]
}

# ---- views -------------------------------------------------------------------

# The views of one source, from what all its checks found (`parts`) and what its
# sink recorded. Every source passes here once, whether it was read or failed.
source_views <- function(parts, src, checks) {
  found <- bind_findings(parts)
  sink <- src$layer_sink
  recorded <- recorded_checks(sink)
  # Only the robots check can differ in what it reached.
  evidence <- if (!isTRUE(sink$by_ruleset)) sink_evidence(sink, checks$mode)
  each_ruleset(checks$rulesets, function(ruleset, name) {
    findings <- assemble_findings(
      list(findings_for_ruleset(found, name)),
      checks$mode,
      ruleset
    )
    run_manifest_stamp(
      findings,
      run_manifest(
        ruleset,
        checks = source_checks_table(
          findings,
          src,
          checks$mode,
          recorded,
          name
        ),
        evidence = if (isTRUE(sink$by_ruleset)) {
          sink_evidence(sink, checks$mode, name)
        } else {
          evidence
        },
        layers = sink$layers
      )
    )
  })
}

# Join the views of several sources, ruleset by ruleset.
combine_views <- function(parts, rulesets) {
  each_ruleset(rulesets, function(ruleset, name) {
    combine_findings_contracts(lapply(parts, `[[`, name), ruleset)
  })
}
