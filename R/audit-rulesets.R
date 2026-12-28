# audit_sitemap(checks =): the checks an audit adds to the sitemap's own, and
# the table that joins the findings of several rulesets (#83, ADR-009 §5).
#
# An audit checks every source once for all its rulesets (R/ruleset-views.R).
# What it shows is one table with one row per problem, and a column `rulesets`
# that names the rules the row falls under. The full view of each ruleset, with
# its source labels, is kept beside it for audit_findings(ruleset =).

# ---- the arguments -----------------------------------------------------------

# "all" stands for every other value, and grows with them.
audit_check_values <- function() {
  c(audit_engines(), "robots", "all")
}

audit_engines <- function() {
  setdiff(sitemap_rulesets(), run_manifest_baseline)
}

# What the arguments of audit_sitemap() that choose checks ask for:
#   rulesets  the rulesets of the run (ruleset_specs()), sitemaps.org first
#   robots    whether to check robots.txt, and `robots_axis`, for which crawler:
#             NULL for that of each ruleset
audit_checks_input <- function(
  checks,
  ruleset_context,
  robots_user_agent,
  robots_context
) {
  asked <- audit_checks_expand(checks)
  engines <- intersect(audit_engines(), asked)
  if (!is.null(ruleset_context)) {
    audit_check_needs("ruleset_context", engines, audit_engines())
    check_ruleset_context(ruleset_context, "ruleset_context")
  }
  robots <- intersect("robots", asked)
  if (!is.null(robots_context)) {
    audit_check_needs("robots_context", robots, "robots")
  }
  if (!is.null(robots_user_agent)) {
    audit_check_needs("robots_user_agent", robots, "robots")
  }
  if (is.null(ruleset_context)) {
    ruleset_context <- ruleset_context()
  }
  list(
    rulesets = ruleset_specs(
      c(run_manifest_baseline, engines),
      ruleset_context
    ),
    robots = length(robots) > 0L,
    robots_axis = resolve_ruleset_robots_axis(robots_context, robots_user_agent)
  )
}

audit_checks_expand <- function(checks) {
  values <- audit_check_values()
  if (is.null(checks) || identical(checks, character(0))) {
    return(character(0))
  }
  if (!is.character(checks) || anyNA(checks)) {
    audit_checks_refuse("`checks` must name checks as text.")
  }
  checks <- check_readable(checks, "checks")
  if ("pages" %in% checks) {
    audit_checks_refuse(paste(
      "`checks` cannot be \"pages\" yet. To check the listed pages, use",
      "`validate_sitemap(inspect_pages = TRUE)`."
    ))
  }
  if (run_manifest_baseline %in% checks) {
    audit_checks_refuse(
      "The sitemaps.org rules always run, so `checks` does not name them."
    )
  }
  unknown <- setdiff(checks, values)
  if (length(unknown) > 0L) {
    # An address in the wrong place can hold a login.
    audit_checks_refuse(
      if (grepl("^[[:alnum:]._ -]{1,100}$", unknown[[1L]])) {
        sprintf("`checks` cannot be \"%s\".", unknown[[1L]])
      } else {
        "`checks` has a value that is no check."
      }
    )
  }
  if ("all" %in% checks) setdiff(values, "all") else unique(checks)
}

audit_checks_refuse <- function(message) {
  values <- toString(dQuote(audit_check_values(), FALSE))
  abort(
    paste0(message, " It can be any of ", values, "."),
    class = "sitemapr_bad_input"
  )
}

# A setting that has no effect would mislead, as `robots_txt` without
# `from = "root"` would.
audit_check_needs <- function(arg, asked, values) {
  if (length(asked) == 0L) {
    abort(
      sprintf(
        "`%s` needs %s in `checks`.",
        arg,
        paste(dQuote(values, FALSE), collapse = " or ")
      ),
      class = "sitemapr_bad_input"
    )
  }
}

# What of `checks` cannot do without the web, for check_offline(). "all" is
# more than its robots.txt check, so its error names the rest.
audit_checks_offline <- function(checks, offline) {
  if (isTRUE(offline) && "all" %in% checks) {
    abort_offline(sprintf(
      paste(
        "`offline = TRUE` cannot be combined with `checks = \"all\"`, which",
        "reads robots.txt from the web. Name the engines instead: `checks =",
        "%s`."
      ),
      audit_checks_code(audit_engines())
    ))
  }
  c("checks = \"robots\"" = "robots" %in% checks)
}

# Values of `checks` as R code.
audit_checks_code <- function(values) {
  if (setequal(values, c(audit_engines(), "robots"))) {
    values <- "all"
  }
  code <- toString(dQuote(values, FALSE))
  if (length(values) == 1L) code else sprintf("c(%s)", code)
}

audit_checks_call <- function(values) {
  sprintf("audit_sitemap(checks = %s)", audit_checks_code(values))
}

# The call that adds `engines`, by default all, to those of a run. NULL if it
# has them. It keeps the robots.txt check of the run.
engines_request <- function(findings, engines = audit_engines()) {
  run <- findings_rulesets(findings)
  if (all(engines %in% run)) {
    return(NULL)
  }
  robots <- intersect("robots", findings_manifest(findings)$layers)
  audit_checks_call(c(intersect(audit_engines(), c(run, engines)), robots))
}

# The verdicts of a run, with the call that adds the robots.txt check. It also
# names the engines of the run, so that who pastes it keeps them.
verdicts_keep_engines <- function(verdicts, findings) {
  engines <- intersect(audit_engines(), findings_rulesets(findings))
  alone <- audit_checks_call("robots")
  both <- audit_checks_call(c(engines, "robots"))
  verdicts$request <- lapply(verdicts$request, function(request) {
    replace(request, request == alone, both)
  })
  verdicts
}

# ---- the joined table --------------------------------------------------------

# Codes whose message names what an engine allows. A row for several engines
# gets the message of the last one, as Google, the strictest on where an index's
# child may be, comes first (sitemap_rulesets()): a child that all of them
# report is on another site.
join_message_codes <- "INDEX_CHILD_OUT_OF_SCOPE"

# What makes two rows of several tables one problem. A child on another site
# that Google accepts there, and reports for its folder alone, is a problem of
# its own: the other engines report its site.
join_key <- function(rows) {
  folder <- rows$code %in%
    join_message_codes &
    grepl(sprintf("(%s;", index_scope_folder), rows$message, fixed = TRUE)
  paste(findings_key(rows, join_message_codes), folder, sep = "\x1f")
}

# The rows of several findings `tables`, named by their rulesets, as one table
# with a row per problem and the rulesets it falls under, in the order of the
# tables. A ruleset that rates it differently has a row of its own. `key_of`
# gives what makes two rows one problem.
join_rulesets <- function(tables, key_of = join_key) {
  cols <- names(empty_findings_contract())
  rows <- do.call(
    rbind,
    lapply(unname(tables), function(table) as.data.frame(table)[cols])
  )
  of <- rep(names(tables), vapply(tables, nrow, 0L))
  key <- key_of(rows)
  # A table made by hand can have a row twice.
  key <- paste(key, nth_of_equal(paste(of, key)), sep = "\x1f")
  keys <- unique(key)
  first <- match(keys, key)
  last <- length(key) + 1L - match(keys, rev(key))
  under <- do.call(
    cbind,
    each_ruleset(tables, function(table, name) {
      keys %in% key[of == name]
    })
  )
  out <- rows[first, ]
  reworded <- out$code %in% join_message_codes
  out$message[reworded] <- rows$message[last[reworded]]
  out$rulesets <- ruleset_marks(under)
  tibble::new_tibble(out, nrow = nrow(out))
}

# For each of `x`, how many equal to it there are up to and including it.
nth_of_equal <- function(x) {
  group <- match(x, unique(x))
  out <- integer(length(x))
  out[order(group)] <- sequence(tabulate(group))
  out
}

# One table of the findings of several views. That of a single ruleset stays as
# it is.
join_views <- function(views) {
  if (length(views) == 1L) {
    return(views[[1L]])
  }
  run_manifest_stamp(
    findings_sort(join_rulesets(views)),
    run_manifest_combine(lapply(views, findings_manifest))
  )
}

# ---- the views of an audit ---------------------------------------------------

# From the `views` that all sources gave together (combine_views()), the table
# an audit shows and the finished views it keeps beside it, with a fingerprint
# of that table. It keeps none where the shown table is the only one: without an
# engine or a robots context, which validate_sitemap_ruleset() adds as a column.
#
# Each table is capped for itself. The joined one is made before that, or a row
# that one view had to leave out would be missing under the other rulesets too.
audit_tables <- function(views, run, from, optional, robots_context) {
  rulesets <- run$checks$rulesets
  views <- each_ruleset(rulesets, function(ruleset, name) {
    add_held_back_findings(views[[name]], run, ruleset)
  })
  evidence <- call_evidence(optional)
  finish <- function(findings, names, ruleset = NULL) {
    findings <- findings_cap_per_code(findings, ruleset)
    findings <- add_call_evidence(findings, evidence)
    run_manifest_set_settings(findings, run_settings(run, names, from))
  }
  shown <- finish(join_views(views), names(rulesets))
  if (length(rulesets) == 1L && is.null(robots_context)) {
    return(list(shown = shown))
  }
  kept <- each_ruleset(rulesets, function(ruleset, name) {
    view <- finish(views[[name]], name, ruleset)
    if (is.null(robots_context)) {
      return(view)
    }
    findings_add_robots_context(view, robots_context)
  })
  attr(kept, "shown") <- findings_fingerprint(shown)
  list(shown = shown, views = kept)
}

# Tells whether a table is still the one it was, in any cell.
findings_fingerprint <- function(findings) {
  text <- setdiff(names(findings), "evidence")
  rlang::hash(list(
    do.call(paste, c(as.list(as.data.frame(findings)[text]), sep = "\x1f")),
    unname(as.list(findings[["evidence"]]))
  ))
}

# Whether an audit still has the table that its views belong to. Somebody can
# filter, edit or replace `x$findings`, and the views do not follow.
audit_has_views <- function(x) {
  shown <- attr(attr(x, "ruleset_findings", exact = TRUE), "shown")
  !is.null(shown) && identical(shown, findings_fingerprint(x$findings))
}

# The rulesets each row of a table falls under, as in the column `rulesets` of
# an audit. The table of a baseline run has no such column, and a table joined
# by hand has no `ruleset` in the baseline's rows.
findings_row_rulesets <- function(findings) {
  marks <- findings[["rulesets"]]
  if (is.null(marks)) {
    marks <- findings[["ruleset"]]
  }
  if (is.null(marks)) {
    marks <- NA_character_
  }
  marks <- rep_len(as.character(marks), nrow(findings))
  marks[is.na(marks)] <- run_manifest_baseline
  marks
}

# The rulesets whose findings a table has, in the order of the run. Its rows can
# name more than its manifest does: rbind() keeps the manifest of the first
# table only. A table from before there was a manifest has `ruleset_run`.
findings_rulesets <- function(findings) {
  run <- names(findings_manifest(findings)$rulesets)
  if (is.null(run)) {
    run <- attr(findings, "ruleset_run", exact = TRUE)
  }
  marks <- unique(findings_row_rulesets(findings))
  names <- c(run, unlist(strsplit(marks, ", ", fixed = TRUE)))
  names <- intersect(sitemap_rulesets(), names)
  if (length(names) == 0L) run_manifest_baseline else names
}

# The findings of an audit under one of its rulesets: the view it kept, or the
# rows of its table where it has none (audit_has_views()).
audit_view <- function(x, ruleset, kept = audit_has_views(x)) {
  if (kept) {
    return(attr(x, "ruleset_findings", exact = TRUE)[[ruleset]])
  }
  if (length(findings_rulesets(x$findings)) == 1L) {
    return(x$findings)
  }
  x$findings[marks_ruleset(findings_row_rulesets(x$findings), ruleset), ]
}

audit_check_ruleset <- function(x, ruleset) {
  known <- sitemap_rulesets()
  if (!rlang::is_string(ruleset) || !ruleset %in% known) {
    abort(
      sprintf(
        "`ruleset` must be NULL or one of %s.",
        toString(dQuote(known, FALSE))
      ),
      class = "sitemapr_bad_input"
    )
  }
  if (!ruleset %in% findings_rulesets(x$findings)) {
    how <- if (ruleset %in% audit_engines()) {
      sprintf(" To add them: `%s`.", engines_request(x$findings, ruleset))
    }
    abort(
      paste0("This audit did not check the ", ruleset, " rules.", how),
      class = "sitemapr_bad_input"
    )
  }
  invisible(x)
}
