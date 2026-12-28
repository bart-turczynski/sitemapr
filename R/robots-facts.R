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
# 1. The robots axes are carried EXPLICITLY, not read off `sitemap_ruleset`
#    here. ADR-009 keeps its axes independent, and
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
      group = character(0),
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
# `allowed` plus the five columns the messages and evidence quote. Derived HERE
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
# Only the seven columns with a reader are built. The rest of the legacy schema
# (`input_id`, `decision_source`, `robots_url`, `error_*`) is
# consumed nowhere in sitemapr, and deriving it would be an unread copy of the
# sibling's shim rather than the minimum a finding needs. The shim has no reason
# for a refusal and no group, so `reason_code`, `refused_host` and `group` are
# added here.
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
    http_status = evidence$legacy_http_status[flags$idx],
    matched_line = matched_line,
    matched_rule_type = matched_rule_type,
    matched_rule_value = matched_rule_value,
    group = robots_deciding_group(results),
    reason_code = robots_reason_code(evidence)[flags$idx],
    refused_host = robots_refused_host(evidence)[flags$idx],
    stringsAsFactors = FALSE
  )
}

# The robots.txt group whose rules decided each URL: the crawler's own, or "*"
# where the file has none for it. NA where no rule was looked at, and with a
# robotstxtr that does not tell (0.3.1).
robots_deciding_group <- function(results) {
  group <- results[["group_token"]]
  if (is.null(group)) {
    group <- rep(NA_character_, nrow(results))
  }
  status <- results$matcher_status
  group[is.na(status) | status != "evaluated"] <- NA_character_
  group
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
  from_caller(
    warn(
      sprintf(
        paste0(
          "robots allow/disallow check skipped: the 'robotstxtr' engine ",
          "failed to evaluate robots.txt (%s). Upgrade it with %s."
        ),
        conditionMessage(cnd),
        robotstxtr_install_hint()
      ),
      lines = TRUE,
      class = "sitemapr_robots_engine_failed",
      parent = cnd
    ),
    class = "sitemapr_robots_engine_failed"
  )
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

# The decisions on `urls`, which are all different, in their order: one set for
# each of robots_contexts(), under its name. Where robotstxtr failed on the
# rules of one, its error is there instead, and the others keep theirs.
robots_decide <- function(urls, context) {
  asked <- robots_engine_urls(urls)
  spelled <- robots_spelled_urls(urls, asked)
  each <- robots_decide_asked(unique(c(asked, spelled)), context)
  if (identical(asked, urls) && identical(spelled, urls)) {
    return(each)
  }
  lapply(each, function(decisions) {
    if (inherits(decisions, "condition")) {
      return(decisions)
    }
    all <- decisions$results
    results <- all[match(asked, all$url), , drop = FALSE]
    other <- all[match(spelled, all$url), , drop = FALSE]
    # Of two rules as long, the one that allows counts.
    more <- robots_rule_length(other) - robots_rule_length(results)
    allows <- other$matched_rule_type == "allow"
    closer <- which(more > 0L | (more == 0L & allows))
    results[closer, ] <- other[closer, ]
    results$url <- urls
    rownames(results) <- NULL
    decisions$results <- results
    decisions
  })
}

# An escape that a plain letter has no need of.
plain_escape <- "%(2[DdEe]|3[0-9]|[46][1-9A-Fa-f]|[57][0-9Aa]|5[Ff]|7[Ee])"

# How many bytes the rule has that decided each row, or -1 where none did. The
# longest rule that matches counts, measured with plain letters as they are and
# all others escaped (RFC 9309 section 2.2.2).
robots_rule_length <- function(results) {
  rule <- gsub(plain_escape, "x", results$matched_rule_value)
  rule <- gsub("[^\\x01-\\x7f]", "%xx", rule, perl = TRUE, useBytes = TRUE)
  ifelse(is.na(rule), -1L, nchar(rule, type = "bytes"))
}

# The URLs as robotstxtr gets them: the address that is requested, whatever its
# spelling in the sitemap. Its matcher compares the text, and leaves it to the
# caller to escape letters outside ASCII and to undo the escapes of plain ones
# (RFC 9309 section 2.2.2). It also takes some hosts for another site than a
# browser does, such as one with a fullwidth letter or a backslash after it, and
# would ask that one, so it gets the site as read here.
robots_engine_urls <- function(urls) {
  parsed <- parse_url_adapter(urls)
  read <- !is.na(parsed$host) & nzchar(parsed$host)
  odd <- which(read & parsed$parse_status != "ok-fast" & validUTF8(urls))
  # An empty query is no part of the key, but a rule such as `/*?` matches it.
  query <- parsed$query
  query[is.na(query)] <- ""
  mark <- ifelse(nzchar(query) | grepl("^[^#]*[?]", urls), "?", "")
  asked <- paste0(url_origin(parsed), parsed$path, mark, query)
  urls[odd] <- asked[odd]
  urls
}

# The same addresses with the escapes of plain letters kept, for those of `urls`
# that have any (`/%7Euser/`). A matcher does not undo such an escape in a rule,
# so a rule that has it too matches only this spelling.
robots_spelled_urls <- function(urls, asked) {
  for (i in which(asked != urls & grepl(plain_escape, urls))) {
    url <- catch_error(
      rurl::resolve_url(
        urls[[i]],
        urls[[i]],
        url_standard = "whatwg",
        output = "serialized"
      ),
      function(cnd) NA_character_
    )
    path <- sub("^[^:]*://[^/?#]*([^?#]*).*$", "\\1", url)
    if (!is.na(path)) {
      parts <- "^([^:]*://[^/?#]*)[^?]*(.*)$"
      site <- sub(parts, "\\1", asked[[i]])
      query <- sub(parts, "\\2", asked[[i]])
      path <- url_normalize_triplets(path, decode = FALSE)
      asked[[i]] <- paste0(site, path, query)
    }
  }
  asked
}

# Each site that `rules` does not have is asked first, with one plain address,
# and then all of its addresses are decided on the answer together: robotstxtr
# parses each address that it gets with a request on its own, which takes
# minutes for a large sitemap (#135). An address that it refuses still goes to
# it, and it makes no request for that one.
robots_decide_asked <- function(urls, context) {
  if (is.null(context$rules)) {
    context$rules <- robots_rules_new()
  }
  at <- robots_sites(urls)
  robots_ask_sites(setdiff(at, c(NA, names(context$rules))), context)
  at[!at %in% names(context$rules)] <- NA_character_
  sites <- unique(at[!is.na(at)])
  groups <- split(urls, match(at, sites))
  names(groups) <- sites
  contexts <- robots_contexts(context)
  left <- if (anyNA(at)) robots_decide_fetched(urls[is.na(at)], contexts)
  decide <- function(i) {
    robots_stop_failed(left[[i]])
    parts <- Map(
      function(urls, id) {
        robots_decide_known(urls, context$rules[[id]], contexts[[i]], i)
      },
      groups,
      names(groups)
    )
    robots_join_decisions(c(parts, left[i]), urls)
  }
  each <- lapply(seq_along(contexts), function(i) {
    catch_error(decide(i), function(cnd) cnd)
  })
  stats::setNames(each, names(contexts))
}

# robotstxtr can fail under the rules of one engine. Its error then stands in
# the place of what it decided there, until that is needed.
robots_stop_failed <- function(decided) {
  if (inherits(decided, "condition")) {
    stop(decided)
  }
}

# Several `parts` of the decisions on `urls` as one, in their order.
robots_join_decisions <- function(parts, urls) {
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
  urls <- sub("robots\\.txt$", "", sites)
  asked <- robots_decide_fetched(urls, robots_contexts(context))
  evidence <- robots_rules_keep(context$rules, asked)
  if (is.null(evidence)) {
    stop(asked[[1L]])
  }
  robots_note_asked(context, evidence)
  robots_own_copy(evidence, context)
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
  error <- robots_engine_decisions(urls, list(none))$results$error_class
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

# What robotstxtr says of `urls` under each of `contexts`, one after the other,
# with one request per site for all of them. They share their settings. Without
# any, it fetches as it does by default, at "strict" and with no range reopened.
robots_engine_decisions <- function(urls, contexts) {
  axis <- function(name) {
    rep(vapply(contexts, `[[`, "", name), each = length(urls))
  }
  rlang::exec(
    robotstxtr::robots_evaluate_url_v1,
    rep(urls, length(contexts)),
    robots_product_token = robots_engine_product_token(axis("product_token")),
    robots_policy_ruleset = axis("policy_ruleset"),
    matcher_backend = axis("matcher_backend"),
    !!!contexts[[1L]]$settings
  )
}

# Decide under each of `contexts` with a request to each origin. robotstxtr
# numbers the sources of each evaluation from 1, so they are named by the
# address of the robots.txt here. If it fails, each context asks on its own, so
# that only those lose their decisions under which it fails.
robots_decide_fetched <- function(urls, contexts) {
  decisions <- catch_error(
    robots_engine_decisions(urls, contexts),
    function(cnd) cnd
  )
  if (inherits(decisions, "condition")) {
    if (length(contexts) == 1L) {
      return(list(decisions))
    }
    alone <- lapply(contexts, function(context) {
      robots_decide_fetched(urls, list(context))[[1L]]
    })
    return(unname(alone))
  }
  evidence <- decisions$evidence
  id <- evidence$requested_url
  results <- decisions$results
  results$source_id <- id[match(results$source_id, evidence$source_id)]
  evidence$source_id <- id
  lapply(seq_along(contexts), function(i) {
    own <- results[(i - 1L) * length(urls) + seq_along(urls), , drop = FALSE]
    rownames(own) <- NULL
    list(results = own, evidence = evidence)
  })
}

# Put the robots.txt text of `origin` that the caller supplied among the rules,
# as if it had been requested there.
robots_rules_supply <- function(context, origin, text) {
  id <- robots_txt_url(origin)
  each <- lapply(robots_contexts(context), function(context) {
    catch_error(
      robots_engine_text(text, paste0(origin, "/"), context, id),
      function(cnd) cnd
    )
  })
  if (is.null(robots_rules_keep(context$rules, each))) {
    context$rules[[id]] <- list(results = each)
  }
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

# Remember what an evaluation got from each origin: its row of evidence, the
# body as text, and one row of results for each context, in the order of `each`,
# the decisions of all of them. A body with a NUL byte cannot be text and stays
# raw, which robotstxtr reads as it reads the same bytes from a site. Returns
# the evidence, or NULL if robotstxtr failed under all of them.
robots_rules_keep <- function(rules, each) {
  failed <- vapply(each, inherits, NA, "condition")
  if (all(failed)) {
    return(NULL)
  }
  evidence <- each[!failed][[1L]]$evidence
  for (i in seq_len(nrow(evidence))) {
    body <- as.raw(evidence$body[[i]])
    id <- evidence$source_id[[i]]
    if (!any(body == as.raw(0L))) {
      body <- rawToChar(body)
      Encoding(body) <- "bytes"
    }
    rules[[id]] <- list(
      evidence = evidence[i, , drop = FALSE],
      results = lapply(each, function(decisions) {
        if (inherits(decisions, "condition")) {
          return(decisions)
        }
        results <- decisions$results
        results[match(id, results$source_id), , drop = FALSE]
      }),
      text = body
    )
  }
  invisible(evidence)
}

# Decide with `known`, what `rules` has on the origin of these URLs, under
# `context`, which is number `i` of the call's.
robots_decide_known <- function(urls, known, context, i) {
  results <- known$results[[i]]
  robots_stop_failed(results)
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
  robots_evaluate_each(locs, context)[[1L]]
}

# The facts under each of robots_contexts(), by its name.
robots_evaluate_each <- function(locs, context) {
  contexts <- robots_contexts(context)
  testable <- robots_testable_locs(locs)
  all <- length(testable)
  if (isFALSE(context$asks)) {
    testable <- robots_supplied_locs(testable, context)
  }
  unasked <- length(testable) < all
  if (length(testable) == 0L) {
    return(lapply(contexts, robots_facts_empty, unasked = unasked))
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
    function(cnd) rep(list(cnd), length(contexts))
  )
  failed <- vapply(decisions, inherits, NA, "condition")
  said <- vapply(decisions[failed], conditionMessage, "")
  for (cnd in decisions[failed][!duplicated(said)]) {
    robots_engine_failed_warn(cnd)
  }
  Map(
    function(context, decisions, failed) {
      if (failed) {
        return(robots_facts_empty(context))
      }
      robots_facts(context, decisions, unasked)
    },
    contexts,
    decisions,
    failed
  )
}

robots_facts <- function(context, decisions, unasked) {
  results <- decisions$results
  evidence <- decisions$evidence
  view <- robots_findings_view(results, evidence)
  structure(
    list(
      context = context,
      urls = results$url,
      decision = robots_decision_trichotomy(results, evidence),
      group = view$group,
      decisions = decisions,
      view = view,
      unasked = unasked
    ),
    class = "sitemapr_robots_facts"
  )
}

# The `locs` on a site whose robots.txt the caller supplied: the only ones that
# can be decided without a request.
robots_supplied_locs <- function(locs, context) {
  at <- robots_sites(robots_engine_urls(locs), names(context$rules))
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
  group <- unlist(lapply(parts, function(p) p$group), use.names = FALSE)
  keep <- !duplicated(urls)
  structure(
    list(
      context = parts[[1L]]$context,
      urls = urls[keep],
      decision = decision[keep],
      group = group[keep],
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

# The group of robots.txt whose rules decided `url`, or NA.
robots_group_for <- function(facts, url) {
  facts$group[match(as.character(url), facts$urls)]
}

# Is a consultable robots decision available at all? The §7 gate: the synthesis
# may only run when robots evaluation was both ENABLED (check_robots = TRUE, so
# a facts object exists) and AVAILABLE (robotstxtr present, so it holds rows).
robots_facts_consultable <- function(facts) {
  !is.null(facts) && length(facts$urls) > 0L
}
