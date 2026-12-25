# Robots facts/decisions producer — the consultable robots layer (E.1b,
# SITE-kwkggijf; docs/design/layer-e-page-inspection.md §7, §5.4, §0.3).
# Internal only.
#
# E.5 (R/robots-validate.R) originally called the legacy Google-only facade
# `robotstxtr::allowed_by_robots_url()` and returned FINDINGS ONLY: an allowed
# URL produced no row and the decisions object was discarded. The §5.4
# synthesis (robots.txt Disallow × noindex) has to ask "is THIS url disallowed?"
# for URLs that produce no finding, so that shape is not consultable.
#
# This file owns the refactor: one producer evaluates robots once and returns a
# per-URL decision object; BOTH the ROBOTS_* findings (R/robots-validate.R) and
# the E.3 synthesis read from it.
#
# Two deliberate design points:
#
# 1. The robots axes are carried EXPLICITLY, never derived from
#    `sitemap_ruleset`. ADR-009 keeps its axes independent, and
#    `ruleset_context()` carries only the four sitemap-source axes — a robots
#    policy ruleset and a matcher backend are different questions from "which
#    engine's sitemap rules am I validating under". The carrier itself
#    (`robots_context()`) and its per-engine presets live in R/robots-context.R.
#
# 2. Evaluation routes through the v1 engine contract
#    (`robots_evaluate_url_v1()`), so `matcher_status` / availability / the
#    policy axes flow through for E.3's per-engine gate. The ROBOTS_* findings
#    read a legacy-SHAPED view derived here from the published v1 fields
#    (`robots_findings_view()`), which works for any context; a test pins it
#    against the sibling's Google-bounded `as_legacy_robots_decisions_v1()`.

# A zero-URL facts object: nothing testable was advertised, so no evaluation
# ran. Consulting it always yields "undetermined". `unasked` says that there
# were URLs, on sites whose robots.txt this robotstxtr may not be asked for.
robots_facts_empty <- function(context, unasked = FALSE) {
  structure(
    list(
      context = context,
      urls = character(0),
      decision = character(0),
      decisions = NULL,
      view = NULL,
      unasked = unasked
    ),
    class = "sitemapr_robots_facts"
  )
}

# The two per-row predicates every derivation below shares, joined to the
# per-source evidence once. `evaluated` is "the matcher actually returned a
# verdict"; `missing_allow` is "robots.txt was absent (404/410), which IS a
# policy allow-all". They are separated because the v1 fields alone cannot tell
# an absent robots.txt from a forbidden one — see the note on the trichotomy
# below.
robots_row_flags <- function(results, evidence) {
  idx <- match(results$source_id, evidence$source_id)
  final_status <- evidence$final_http_status[idx]
  list(
    idx = idx,
    evaluated = !is.na(results$matcher_status) &
      results$matcher_status == "evaluated",
    missing_allow = !is.na(final_status) & final_status %in% c(404L, 410L)
  )
}

# The row view the ROBOTS_* finding producers read (R/robots-validate.R):
# `allowed` plus the four columns the messages and evidence quote. Derived HERE
# from the PUBLISHED v1 fields, so it exists for ANY robots context — that is
# what lets a non-Google context produce findings at all (SITE-fsawklnl).
#
# It reproduces `as_legacy_robots_decisions_v1()`'s arithmetic deliberately, for
# the same reason `robots_decision_trichotomy()` does: the sibling's shim is
# engine-agnostic in how it DERIVES these columns and Google-bounded only in the
# guard it opens with, so reproducing the derivation is the whole of what a
# non-Google path needs. A test asserts this view agrees with the shim's own
# `results` column-for-column under a Google context, so E.5's output stays
# byte-identical (ADR-009 §5) and the two cannot drift.
#
# Only the six columns with a reader are built. The rest of the legacy schema
# (`input_id`, `decision_source`, `robots_url`, `http_status`, `error_*`) is
# consumed nowhere in sitemapr, and deriving it would be an unread copy of the
# sibling's shim rather than the minimum a finding needs. The shim has no reason
# for a refusal, so `reason_code` and `refused_host` are added here.
robots_findings_view <- function(results, evidence) {
  n <- nrow(results)
  flags <- robots_row_flags(results, evidence)
  matched <- flags$evaluated
  has_source <- !is.na(flags$idx)

  allowed <- rep(NA, n)
  allowed[matched] <- results$url_decision[matched] == "allow"
  allowed[flags$missing_allow] <- TRUE

  # No matching evidence row means the input never reached the fetcher at all.
  fetch_outcome <- rep("input_invalid", n)
  fetch_outcome[has_source] <- evidence$legacy_fetch_outcome[
    flags$idx[has_source]
  ]

  # An unevaluated row carries no matched rule: the matcher never ran, so the
  # rule columns describe nothing and must not leak a stale value into a
  # finding's evidence.
  matched_rule_type <- results$matched_rule_type
  matched_rule_type[!matched] <- "unknown"
  matched_rule_value <- results$matched_rule_value
  matched_rule_value[!matched] <- NA_character_
  matched_line <- results$matched_line
  matched_line[!matched] <- NA_integer_

  data.frame(
    url = results$url,
    allowed = allowed,
    fetch_outcome = fetch_outcome,
    matched_line = matched_line,
    matched_rule_type = matched_rule_type,
    matched_rule_value = matched_rule_value,
    reason_code = robots_reason_code(evidence)[flags$idx],
    refused_host = robots_refused_host(evidence)[flags$idx],
    stringsAsFactors = FALSE
  )
}

# ssrfr's code for each robots.txt that was refused, or whose address could not
# be read; NA for any other. robotstxtr has one spelling of its own.
robots_reason_code <- function(evidence) {
  code <- evidence$safety_block_reason
  code[which(code == "https_downgrade")] <- "downgrade"
  code
}

# The host that was refused: where the last redirect led, or else the site that
# was asked. robotstxtr keeps no address of it.
robots_refused_host <- function(evidence) {
  vapply(
    seq_len(nrow(evidence)),
    function(i) {
      if (is.na(evidence$safety_block_reason[[i]])) {
        return(NA_character_)
      }
      hops <- evidence$redirect_hops[[i]]
      if (length(hops) == 0L) {
        return(refused_host(evidence$requested_url[[i]]))
      }
      refused_host(hops[[length(hops)]]$location_target)
    },
    ""
  )
}

# Reduce the v1 per-row result to the trichotomy the finding producers and the
# §5.4 synthesis actually consult.
#
# This mirrors `as_legacy_robots_decisions_v1()`'s rule deliberately, because
# the v1 fields ALONE cannot separate two cases that must not be conflated: a
# 404/410 robots.txt (a real policy allow-all) and a 403 (unknown) both surface
# as `matcher_status = "not_needed"`, `url_decision = "allow"`,
# `reason = "policy_allow_all"`. The only discriminator is the HTTP status,
# exactly as the shim uses it. A test asserts this trichotomy agrees with the
# legacy `allowed` column row-for-row, so the two cannot drift.
#
# Deliberately CONSERVATIVE: "disallow" is reported only on an evaluated
# matcher verdict, and "allow" only on a confident allow. Anything else is
# "undetermined". The synthesis fires only on "disallow", so conservatism can
# never manufacture a false trap warning — it can only decline to claim one.
robots_decision_trichotomy <- function(results, evidence) {
  n <- nrow(results)
  if (n == 0L) {
    return(character(0))
  }
  flags <- robots_row_flags(results, evidence)
  evaluated <- flags$evaluated
  missing_allow <- flags$missing_allow

  out <- rep("undetermined", n)
  out[
    evaluated & !is.na(results$url_decision) & results$url_decision == "allow"
  ] <- "allow"
  out[missing_allow] <- "allow"
  out[
    evaluated &
      !is.na(results$url_decision) &
      results$url_decision == "disallow"
  ] <- "disallow"
  out
}

# Signal that the robots engine failed outright, so the robots layer is skipped
# while every other layer proceeds. Deliberately a classed WARNING rather than a
# finding: like the missing-sibling degrade in `resolve_robots_context()`, an
# engine that errors on a body it should have decoded is a setup fact about the
# user's installed robotstxtr, not a diagnostic about the sitemap. The engine's
# own message is quoted so the cause stays diagnosable, and the install hint
# names the upgrade that fixes it.
robots_engine_failed_warn <- function(cnd) {
  from_caller(warn(
    sprintf(
      paste0(
        "robots allow/disallow check skipped: the 'robotstxtr' engine failed ",
        "to evaluate robots.txt (%s). Upgrade it with %s."
      ),
      conditionMessage(cnd),
      robotstxtr_install_hint()
    ),
    lines = TRUE,
    class = "sitemapr_robots_engine_failed",
    parent = cnd
  ))
}

# --- One robots.txt per origin and call (#113) -------------------------------
#
# robotstxtr requests an origin's robots.txt once for all URLs it is given at a
# time. That is one source, or one child of an index, so on its own it asks the
# same server again for each. The context of a call therefore has `rules`: what
# robotstxtr first got from each origin, by the address of its robots.txt. Later
# URLs there are decided on that, also where the answer was an error, so that
# all findings of a call rest on the same rules. A robots.txt that the caller
# supplied for an origin is there from the start (robots_rules_supply()). A
# context without `rules` remembers nothing.
#
# robotstxtr takes no earlier answer back. But where it consulted the body, its
# function for a supplied body gives the same result, and where it did not, the
# result is the same for each URL of the origin.

robots_rules_new <- function() {
  new.env(parent = emptyenv())
}

# The decisions on `urls`, which are all different, in their order.
robots_decide <- function(urls, context) {
  asked <- robots_engine_urls(urls)
  decisions <- robots_decide_asked(unique(asked), context)
  if (!identical(asked, urls)) {
    row <- match(asked, decisions$results$url)
    decisions$results <- decisions$results[row, , drop = FALSE]
    decisions$results$url <- urls
    rownames(decisions$results) <- NULL
  }
  decisions
}

# The URLs as robotstxtr gets them. It takes some hosts for another site than a
# browser does, such as one with a fullwidth letter, a capital umlaut or a
# backslash after it, and would ask that one. So it gets the site as read here.
robots_engine_urls <- function(urls) {
  odd <- grepl(
    "^[^:]*://[^/?#]*(\\\\|[\\x80-\\xff])",
    urls,
    perl = TRUE,
    useBytes = TRUE
  )
  odd <- which(odd & validUTF8(urls))
  if (length(odd) == 0L) {
    return(urls)
  }
  parsed <- parse_url_adapter(urls[odd])
  read <- !is.na(parsed$host) & nzchar(parsed$host)
  rest <- sub("^[^:]*://[^/\\\\?#]*", "", urls[odd], perl = TRUE)
  path <- sub("[?#].*$", "", rest)
  query <- substring(rest, nchar(path) + 1L)
  asked <- paste0(url_origin(parsed), chartr("\\", "/", path), query)
  urls[odd[read]] <- asked[read]
  urls
}

# Each site that `rules` does not have is asked first, with one plain address,
# and then all of its addresses are decided on the answer together: robotstxtr
# parses each address that it gets with a request on its own, which takes minutes
# for a large sitemap (#135). What is left goes to it one by one: an address that
# it refuses, for which it makes no request, and one on a site whose answer
# cannot be kept (robots_rules_keep()).
robots_decide_asked <- function(urls, context) {
  if (is.null(context$rules)) {
    context$rules <- robots_rules_new()
  }
  at <- robots_sites(urls)
  robots_ask_sites(setdiff(at, c(NA, names(context$rules))), context)
  at[!at %in% robots_kept(context$rules)] <- NA_character_
  groups <- split(urls, at)
  parts <- Map(
    function(urls, id) robots_decide_known(urls, context$rules[[id]], context),
    groups,
    names(groups)
  )
  if (anyNA(at)) {
    parts <- c(parts, list(robots_decide_fetched(urls[is.na(at)], context)))
  }
  if (length(parts) == 1L) {
    return(parts[[1L]])
  }
  results <- do.call(rbind, unname(lapply(parts, `[[`, "results")))
  results <- results[match(urls, results$url), , drop = FALSE]
  rownames(results) <- NULL
  evidence <- do.call(rbind, unname(lapply(parts, `[[`, "evidence")))
  list(results = results, evidence = evidence)
}

# Request the robots.txt at each address in `sites`, and remember the answers.
robots_ask_sites <- function(sites, context) {
  if (length(sites) == 0L) {
    return(invisible(NULL))
  }
  asked <- robots_decide_fetched(sub("robots\\.txt$", "", sites), context)
  robots_rules_keep(context$rules, asked)
  robots_note_asked(context, asked$evidence)
  robots_own_copy(asked$evidence, context)
}

# For each URL the address of its robots.txt, or NA where robotstxtr would not
# ask for it: it refuses some URLs that parse here, such as one with a tab.
# `known` keeps that question to the URLs on those sites, and the rest are NA.
robots_sites <- function(urls, known = NULL) {
  parsed <- parse_url_adapter(urls)
  at <- robots_txt_url(url_origin(parsed))
  if (!is.null(known)) {
    at[!at %in% known] <- NA_character_
  }
  plain <- !is.na(parsed$parse_status) & parsed$parse_status == "ok-fast"
  unsure <- which(!is.na(at) & !plain)
  at[unsure[robots_refused(urls[unsure])]] <- NA_character_
  at
}

# Which of `urls` robotstxtr refuses. It has a function for that, which 0.3.1
# lacks. There, an evaluation without a product token names them, and makes no
# request.
robots_refused <- function(urls) {
  if (length(urls) == 0L) {
    return(logical(0))
  }
  if ("robots_origin_key" %in% getNamespaceExports("robotstxtr")) {
    origin_key <- getExportedValue("robotstxtr", "robots_origin_key")
    return(is.na(origin_key(urls)))
  }
  none <- list(
    product_token = NA_character_,
    policy_ruleset = "google",
    matcher_backend = "google"
  )
  error <- robots_engine_decisions(urls, none)$results$error_class
  !is.na(error) & error == "robots_invalid_url"
}

# The caller's safety settings hold for the robots check too (seor ADR 0016 §1),
# and it names itself as sitemapr's own requests do. Timeouts, retries, the
# throttle, and the size and redirect limits stay with each package.
robots_fetch_settings <- function(policy, user_agent) {
  list(
    # Checked again, as in fetch_ssrf_policy(): a policy can be edited.
    safety_level = request_policy_check_safety_level(
      policy_safety_level(policy)
    ),
    fetch_allow_ranges = fetch_checked_allow_ranges(
      policy_allow_ranges(policy)
    ),
    fetch_user_agent = fetch_user_agent(policy, user_agent)
  )
}

# Does the installed robotstxtr take the caller's safety settings? One that does
# not (0.3.1) also fetches without ssrfr, so sitemapr makes no request through
# it (seor ADR 0016 §2). The arguments decide, and not the version number, so
# that a development version which has them works.
robotstxtr_takes_settings <- function() {
  known <- names(formals(robotstxtr::robots_evaluate_url_v1))
  all(c("safety_level", "fetch_allow_ranges", "fetch_user_agent") %in% known)
}

# A context without `settings` fetches as robotstxtr does by default, at
# "strict" and with no range reopened.
robots_engine_decisions <- function(urls, context) {
  rlang::exec(
    robotstxtr::robots_evaluate_url_v1,
    urls,
    robots_product_token = robots_engine_product_token(context$product_token),
    robots_policy_ruleset = context$policy_ruleset,
    matcher_backend = context$matcher_backend,
    !!!context$settings
  )
}

# Decide with a request to each origin. robotstxtr numbers the sources of each
# evaluation from 1, so they are named by the address of the robots.txt here.
robots_decide_fetched <- function(urls, context) {
  decisions <- robots_engine_decisions(urls, context)
  id <- decisions$evidence$requested_url
  source <- match(decisions$results$source_id, decisions$evidence$source_id)
  decisions$results$source_id <- id[source]
  decisions$evidence$source_id <- id
  decisions
}

# Put the robots.txt text of `origin` that the caller supplied among the rules,
# as if it had been requested there.
robots_rules_supply <- function(context, origin, text) {
  id <- robots_txt_url(origin)
  decisions <- robots_engine_text(text, paste0(origin, "/"), context, id)
  robots_rules_keep(context$rules, decisions)
}

robots_engine_text <- function(text, urls, context, id) {
  robotstxtr::robots_evaluate_text_v1(
    text,
    urls,
    robots_product_token = robots_engine_product_token(context$product_token),
    robots_policy_ruleset = context$policy_ruleset,
    matcher_backend = context$matcher_backend,
    source_id = id
  )
}

# Remember what an evaluation got from each origin: its row of evidence, one row
# of results, and the body as text. A body with a NUL byte cannot be text, so
# that robots.txt is requested again for each source, and the entry has no text.
robots_rules_keep <- function(rules, decisions) {
  if (is.null(rules)) {
    return(invisible(NULL))
  }
  evidence <- decisions$evidence
  for (i in seq_len(nrow(evidence))) {
    body <- as.raw(evidence$body[[i]])
    id <- evidence$source_id[[i]]
    if (any(body == as.raw(0L))) {
      rules[[id]] <- list(text = NULL)
      next
    }
    text <- rawToChar(body)
    Encoding(text) <- "bytes"
    row <- match(id, decisions$results$source_id)
    rules[[id]] <- list(
      evidence = evidence[i, , drop = FALSE],
      result = decisions$results[row, , drop = FALSE],
      text = text
    )
  }
  invisible(NULL)
}

# The sites in `rules` whose answer could be kept.
robots_kept <- function(rules) {
  Filter(function(id) !is.null(rules[[id]]$text), names(rules))
}

# Decide with what `rules` has on the origin of these URLs.
robots_decide_known <- function(urls, known, context) {
  results <- known$result
  partial <- identical(known$evidence$evidence_status, "partial")
  if (identical(results$policy_action, "use_rules") && !partial) {
    id <- known$evidence$source_id
    results <- robots_engine_text(known$text, urls, context, id)$results
  } else {
    results <- results[rep(1L, length(urls)), , drop = FALSE]
    results$url <- urls
  }
  list(results = results, evidence = known$evidence)
}

# The facts producer. Evaluates every testable advertised loc ONCE through the
# v1 engine contract and returns the consultable object. `view` is the row view
# the ROBOTS_* findings derive from; unlike the sibling's legacy shim it is
# built for every context, so an engine other than Google produces findings
# rather than an error.
robots_evaluate_facts <- function(locs, context = robots_context()) {
  testable <- robots_testable_locs(locs)
  all <- length(testable)
  if (isFALSE(context$asks)) {
    testable <- robots_supplied_locs(testable, context)
  }
  unasked <- length(testable) < all
  if (length(testable) == 0L) {
    return(robots_facts_empty(context, unasked))
  }
  # Gate the sibling's contract before touching the v1 API, so an incompatible
  # robotstxtr fails loudly here rather than erroring on a missing field.
  robotstxtr_engine_contract()

  # The engine reports every EXPECTED robots failure as data — a `fetch_outcome`
  # of missing/timeout/ssrf_blocked, with `allowed` NA — so a bare R error out
  # of the v1 call is by definition unforeseen. An old wholesale-installed
  # sibling aborts here on a robots.txt carrying a NUL byte ("embedded nul in
  # string", a plain `simpleError` from `rawToChar()`); one malformed robots.txt
  # on a crawled origin would otherwise abort the whole validation run.
  #
  # Degrade rather than propagate, and report it the way a missing sibling is
  # already reported (`resolve_robots_context()`): a classed warning, because an
  # engine that cannot decode a body is a fact about the INSTALLED ENGINE, not a
  # finding about the sitemap. Fixed upstream, so a current robotstxtr never
  # trips this — but robotstxtr is Suggests and installed wholesale, so a
  # version pin cannot repair an already-installed build (SITE-wgifofwc).
  decisions <- catch_error(
    robots_decide(testable, context),
    function(cnd) {
      robots_engine_failed_warn(cnd)
      NULL
    }
  )
  if (is.null(decisions)) {
    return(robots_facts_empty(context))
  }
  structure(
    list(
      context = context,
      urls = decisions$results$url,
      decision = robots_decision_trichotomy(
        decisions$results,
        decisions$evidence
      ),
      decisions = decisions,
      view = robots_findings_view(decisions$results, decisions$evidence),
      unasked = unasked
    ),
    class = "sitemapr_robots_facts"
  )
}

# The `locs` on a site whose robots.txt the caller supplied: the only ones that
# can be decided without a request.
robots_supplied_locs <- function(locs, context) {
  at <- robots_sites(robots_engine_urls(locs), robots_kept(context$rules))
  locs[!is.na(at)]
}

# Merge the per-source facts a validate call accumulated into ONE consultable
# object (E.3b). Each source evaluates its own advertised locs, so a URL two
# sitemaps both advertise is evaluated twice — under the SAME context, against
# the same robots.txt, so the two decisions agree and the first is kept.
#
# The merged object carries `decisions`/`view` as NULL on purpose: it exists
# to be CONSULTED (`robots_decision_for()` / `robots_facts_consultable()`), not
# to derive findings from. `robots_findings_from_facts()` stays per-source,
# where each finding still anchors to its own advertising sitemap base.
robots_facts_merge <- function(parts) {
  parts <- parts[!vapply(parts, is.null, logical(1L))]
  if (length(parts) == 0L) {
    return(NULL)
  }
  urls <- unlist(lapply(parts, function(p) p$urls), use.names = FALSE)
  decision <- unlist(lapply(parts, function(p) p$decision), use.names = FALSE)
  keep <- !duplicated(urls)
  structure(
    list(
      context = parts[[1L]]$context,
      urls = urls[keep],
      decision = decision[keep],
      decisions = NULL,
      view = NULL
    ),
    class = "sitemapr_robots_facts"
  )
}

# Consult the facts for one URL (the §5.4 synthesis entry point). Returns
# "allow", "disallow", or "undetermined"; a URL that was never evaluated (not
# advertised, not testable, or robots evaluation disabled) is "undetermined".
robots_decision_for <- function(facts, url) {
  if (is.null(facts) || length(facts$urls) == 0L) {
    return(rep("undetermined", length(url)))
  }
  idx <- match(as.character(url), facts$urls)
  out <- rep("undetermined", length(url))
  out[!is.na(idx)] <- facts$decision[idx[!is.na(idx)]]
  out
}

# Is a consultable robots decision available at all? The §7 gate: the synthesis
# may only run when robots evaluation was both ENABLED (check_robots = TRUE, so
# a facts object exists) and AVAILABLE (robotstxtr present, so it holds rows).
robots_facts_consultable <- function(facts) {
  !is.null(facts) && length(facts$urls) > 0L
}
