# The verdict on each check, from the run manifest (#63, ADR-014).
#
# One of five:
#
#   fired           the findings have the code
#   passed          the check ran on something it applies to, on every source
#                   that has such a thing, and found nothing
#   partial         the same, but part of what it applies to was missed
#   not-applicable  every source proves that it has nothing the check applies to
#   not-run         neither: the check was not asked for, its ruleset was not
#                   selected, or what it applies to was not read
#
# Only the evidence counts (R/check-evidence.R), never the rows or the source
# records. No evidence means no verdict but `not-run`.

check_verdict_names <- c(
  "fired",
  "passed",
  "partial",
  "not-applicable",
  "not-run"
)

no_evidence <- "No evidence"

# One row per active code, in pipeline order: the registry's `layer`, `code`,
# `severity` and `ruleset`, the `verdict`, `why` a check did not run, and three
# lists of reasons, each empty where there is none:
#   missed    what kept the check from something it applies to, or may apply to.
#             Set for a fired code too: it may have more to report.
#   request   why a check that was not asked for did not run, mostly the call
#             that asks for it
#   excluded  why there was nothing to check
# `why` is NA but for `not-run`: "evidence" where the run left none, "changed"
# where the table is not the one the run put its evidence on, "ruleset"
# where it did not select the check's ruleset, "request" where it did not ask
# for the check, else "missed".
# `ruleset` names one ruleset of a run that has several. Without it, a code has
# fired where it did under any of them, and the evidence is the first one's.
check_verdicts <- function(findings, ruleset = NULL) {
  codes <- findings_active_codes()
  fired <- codes$code %in% check_fired_codes(findings, ruleset)
  part <- findings_manifest_ruleset(
    findings,
    if (is.null(ruleset)) findings_first_ruleset(findings) else ruleset
  )
  changed <- !is.null(part$evidence) && !findings_unchanged(findings)
  known <- !is.null(part$evidence) && !changed
  found <- check_stage_reasons(if (known) part)
  at <- match(
    check_stages$stage[match(codes$code, check_stages$code)],
    found$stage
  )
  has <- function(state) lengths(found[[state]][at]) > 0L
  reasons <- function(state) {
    # The code itself is no news beside its own finding.
    own <- ifelse(fired, codes$code, "")
    drop <- function(x, code) as.character(setdiff(x, c("", code)))
    Map(drop, found[[state]][at], own, USE.NAMES = FALSE)
  }
  selected <- if (is.null(ruleset)) findings_ruleset_run(findings) else ruleset
  selected <- setdiff(selected, run_manifest_baseline)

  verdict <- rep("not-run", nrow(codes))
  verdict[has("excluded") & !has("missed")] <- "not-applicable"
  verdict[has("checked")] <- "passed"
  verdict[has("checked") & has("missed")] <- "partial"
  why <- rep("missed", nrow(codes))
  why[has("not-requested")] <- "request"
  why[!check_reachable(codes$ruleset, selected)] <- "ruleset"
  why[is.na(at) | !known] <- if (changed) "changed" else "evidence"
  verdict[why != "missed"] <- "not-run"
  verdict[fired] <- "fired"
  why[verdict != "not-run"] <- NA_character_

  codes$verdict <- verdict
  codes$why <- why
  codes$missed <- if (known) reasons("missed") else list(character(0))
  codes$request <- reasons("not-requested")
  codes$excluded <- reasons("excluded")
  # Radix sorts the codes the same way in every locale.
  layer <- factor(codes$layer, levels = report_layer_order)
  codes[order(layer, codes$code, method = "radix"), ]
}

# Whether the reason of a check nobody asked for is the call that adds it.
is_request_call <- function(request) {
  grepl("^[a-z_]+\\(", request)
}

# The checks a run did not ask for, by the call that asks for them: a data frame
# of `layer`, `request` and the number of checks `n`.
check_requests <- function(verdicts) {
  verdicts <- verdicts[which(verdicts$why == "request"), ]
  request <- vapply(verdicts$request, `[[`, character(1L), 1L)
  is_call <- is_request_call(request)
  key <- paste(verdicts$layer, request)[is_call]
  first <- !duplicated(key)
  data.frame(
    layer = verdicts$layer[is_call][first],
    request = request[is_call][first],
    n = as.integer(table(factor(key, unique(key))))
  )
}

# The codes a run reported, under one ruleset where it had several. A baseline
# run has no `ruleset` column, and a joined table names them in `rulesets`.
check_fired_codes <- function(findings, ruleset) {
  if (is.null(ruleset)) {
    return(findings$code)
  }
  marks <- findings[["rulesets"]]
  if (!is.null(marks)) {
    return(findings$code[marks_ruleset(marks, ruleset)])
  }
  of <- rep(run_manifest_baseline, nrow(findings))
  if ("ruleset" %in% names(findings)) {
    stamped <- !is.na(findings[["ruleset"]])
    of[stamped] <- findings[["ruleset"]][stamped]
  }
  findings$code[of == ruleset]
}

# Whether a run that selected the engine rulesets `selected` could reach checks
# with these cells in the registry's `ruleset` column: `baseline` is reached by
# every call, `overlay` by any engine, and an engine's name by that engine.
check_reachable <- function(ruleset, selected) {
  overlay <- if (length(selected) > 0L) "overlay"
  ruleset %in% c("baseline", selected, overlay)
}

# What the evidence of a run says about each stage: for every state the distinct
# reasons, as a list column. A state without a reason still counts, as "".
check_stage_reasons <- function(part) {
  rows <- check_evidence_summary(part)
  states <- setdiff(evidence_states, "stopped")
  out <- lapply(states, function(state) {
    at <- rows$state == state
    stage <- factor(rows$stage[at], levels = check_stage_names)
    sets <- split(rows$reason[at], stage)
    unname(lapply(sets, function(x) sort(unique(x), method = "radix")))
  })
  c(list(stage = check_stage_names), stats::setNames(out, states))
}

# A sitemap that an index lists and that was also submitted has the gaps of a
# child, and the evidence of the submitted one that fills them.
drop_child_gaps <- function(set) {
  gap <- set$state == "missed" & set$reason %in% evidence_children
  filled <- gap & set$stage %in% set$stage[!gap]
  lapply(set, `[`, !filled)
}

# The distinct pieces of evidence of a run, without the sources. A stage that a
# source has no evidence for counts as missed there. An index can have 50,000
# children, so this goes by the few sets of evidence they have between them.
check_evidence_summary <- function(part) {
  evidence <- part$evidence
  if (is.null(evidence)) {
    return(stage_evidence(check_stage_names, "missed", no_evidence))
  }
  checks <- part$checks
  source <- evidence$sources$source
  sets <- lapply(evidence$profiles, expand_stopped)
  call <- do.call(
    join_evidence,
    sets[unique(evidence$sources$profile[is.na(source)])]
  )
  by_source <- split(evidence$sources$profile, source)
  answered <- names(by_source) %in% checks$source
  by_source <- Map(c, by_source, answered)
  own <- check_stages$stage[check_stages$code %in% source_check_codes]
  each <- lapply(unique(unname(by_source)), function(x) {
    n <- length(x)
    set <- drop_child_gaps(do.call(join_evidence, sets[x[-n]]))
    known <- c(set$stage, call$stage, if (identical(x[[n]], "TRUE")) own)
    silent <- setdiff(check_source_stages, known)
    join_evidence(set, stage_evidence(silent, "missed", no_evidence))
  })
  all <- do.call(join_evidence, c(each, list(call)))
  silent <- setdiff(check_stage_names, c(all$stage, own))
  all <- join_evidence(all, stage_evidence(silent, "missed", no_evidence))
  rows <- source_check_evidence(checks, evidence_rows(evidence, own))
  all <- join_evidence(all, rows)
  all <- exclude_strict_stages(all, evidence$strict)
  lapply(all, function(x) ifelse(is.na(x), "", x))
}
