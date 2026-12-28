# Engine-neutral page-inspection selection + budget orchestration (Layer E,
# Contract A budget; E.1s).
#
# Internal only. PURE ORCHESTRATION MECHANICS: given a list of advertised page
# `locs` and a page-inspection budget, it dedups by canonical loc identity,
# deterministically selects a sample, and drives page_fetch() (E.1a) over the
# selection under an aggregate budget, isolating per-URL failures. It returns a
# `page_inspection_run` object: the deduped->selected artifacts (keyed by
# canonical loc) plus coverage/budget bookkeeping. It emits NO findings, adds NO
# PAGE_* codes, maps NO outcome to a code, and sets NO finding precedence — that
# is E.1f. It does not modify page_fetch()/fetch_source(); it consumes them.
#
# Governing contracts (conform, do not restate):
#   docs/design/layer-e-page-inspection.md  §3.3 (aggregate budget), §0.1
#     (engine-neutral mechanics), §6.2 (coverage shape E.1f derives from)
#   docs/decisions/ADR-008-*.md  (deterministic reproducibility contract)
#   docs/decisions/ADR-003-*.md  §3 (all caps caller-overridable, safe
#     defaults, no hard floor)
#
# Batch budgeting decision (spec §3.3 open item): this orchestrator enforces ONE
# budget over the loc set handed to it. `validate_sitemaps*()` therefore gets a
# BATCH-WIDE budget by wiring E.1f to pass the union of every sitemap's deduped
# locs in a single run() call (the safe default: it bounds total network
# expansion regardless of how many sitemaps a batch spans). A per-sitemap budget
# is available to E.1f by calling run() once per sitemap instead. Choosing which
# loc set to pass is E.1f's; the mechanics here are identical either way.

#' Limits of a page inspection
#'
#' How much `inspect_pages = TRUE` may read, for the `page_limits` argument of
#' [validate_sitemap()] and its relatives. One set of limits holds for the whole
#' call, whatever the number of sitemaps. The first that is reached ends the
#' inspection, and an `info` finding then names it, with the number of pages
#' that were read and of those that should have been.
#'
#' @param max_pages Pages to read, 50 by default.
#' @param max_requests Requests to send, 250 by default. A page behind two
#'   redirects takes three. The number is checked before each page, so the
#'   redirects of the last one can go past it. A request that is sent again
#'   after a failure ([request_retry()]) counts once.
#' @param max_bytes Bytes of all pages together, 50 MB by default.
#' @param max_page_bytes Bytes of one page, 1 MB by default. The rest of a
#'   longer page is not looked at. The tags that are checked stand near its
#'   start.
#' @param max_seconds Time for the whole inspection, 300 seconds by default.
#' @return A named list of the limits. Each is a number of 1 or more, and all
#'   but `max_page_bytes` can be `Inf`, for no limit.
#' @seealso [fetch_limits()], which holds for each single request, and
#'   [index_limits()].
#' @export
#' @examples
#' page_limits()
#'
#' # Up to 500 pages, for a site that answers quickly.
#' page_limits(max_pages = 500, max_requests = 2500)
page_limits <- function(
  max_pages = 50,
  max_requests = 250,
  max_bytes = 50 * 1024^2,
  max_page_bytes = 1024^2,
  max_seconds = 300
) {
  check_limit(max_pages, "max_pages", allow_inf = TRUE, least = 1)
  check_limit(max_requests, "max_requests", allow_inf = TRUE, least = 1)
  check_limit(max_bytes, "max_bytes", allow_inf = TRUE, least = 1)
  check_limit(max_page_bytes, "max_page_bytes", least = 1)
  check_limit(max_seconds, "max_seconds", allow_inf = TRUE, least = 1)
  list(
    max_pages = max_pages,
    max_requests = max_requests,
    max_bytes = max_bytes,
    max_page_bytes = max_page_bytes,
    max_seconds = max_seconds
  )
}

# The settings of the page inspection that a validate function was called with,
# or NULL when it was not asked for: list(mode, sample, limits, user_agent). A
# setting without the inspection is refused, but not one that is the default.
# Without limits of the caller's, a larger sample raises them, by one page and
# five requests each.
page_settings <- function(inspect, sample, mode, limits, user_agent) {
  check_switch(inspect, "inspect_pages")
  sampled <- !(is.numeric(sample) && isTRUE(all.equal(sample, 50)))
  if (!inspect) {
    refuse_unused_any(
      "`inspect_pages = TRUE`",
      page_sample = sampled,
      page_mode = !identical(mode, "sample"),
      page_limits = !is.null(limits),
      page_user_agent = !is.null(user_agent)
    )
    return(NULL)
  }
  if (sampled && !identical(mode, "sample")) {
    refuse_unused("page_sample", "`page_mode = \"sample\"`")
  }
  check_limit(sample, "page_sample", least = 1)
  if (is.null(limits)) {
    most <- if (identical(mode, "sample")) max(50, ceiling(sample)) else 50
    limits <- page_limits(max_pages = most, max_requests = 5 * most)
  } else {
    limits <- check_limits_arg(limits, "page_limits", page_limits)
  }
  if (!is.null(user_agent)) {
    user_agent <- check_user_agent_arg(user_agent, "page_user_agent")
  }
  list(mode = mode, sample = sample, limits = limits, user_agent = user_agent)
}

# These settings for the run manifest, without the user agent (run_settings()).
page_setting_list <- function(pages) {
  if (is.null(pages)) {
    return(FALSE)
  }
  sample <- if (identical(pages$mode, "sample")) pages$sample
  c(list(page_mode = pages$mode), page_sample = sample, pages$limits)
}

# Dedup advertised `locs` by fetch key. A URL advertised by several sitemaps
# resolves to one fetch without grouping a refused URL with a clean one.
# Only absolute http(s) locs that
# parsed cleanly are eligible; anything else is dropped from inspection (a
# non-http scheme, an unparseable string, or an empty/NA entry is never
# fetched). Returns the per-key entries in first-seen order -- each entry keeps
# every raw advertised loc that mapped to it, so E.1f can still anchor a finding
# to each advertising subject_ref -- plus the pre-dedup eligible count.
# `origins`, parallel to `locs` when given, collects each entry's advertising
# entry URLs (see page_entry_policy()).
page_inspection_dedup <- function(locs, origins = NULL) {
  locs <- as.character(locs)
  parsed <- parse_url_adapter(locs)
  scheme <- ascii_lower(as.character(parsed$scheme))
  status <- as.character(parsed$parse_status)
  keys <- build_fetch_key(parsed)
  eligible <- loc_absoluteness(locs) == "http(s)" &
    url_parse_usable(status) &
    scheme %in% c("http", "https")

  keys <- keys[eligible]
  urls <- unique(keys)
  # By position, so that the time grows with the number of addresses, and not
  # with its square (#148).
  at <- match(keys, urls)
  by_url <- function(x) unname(split(x, at))
  entries <- if (is.null(origins)) {
    Map(
      function(url, locs) list(fetch_url = url, advertised = locs),
      urls,
      by_url(locs[eligible])
    )
  } else {
    Map(
      function(url, locs, origins) {
        list(fetch_url = url, advertised = locs, origins = unique(origins))
      },
      urls,
      by_url(locs[eligible]),
      by_url(origins[eligible])
    )
  }
  list(entries = entries, eligible = length(keys))
}

# Deterministically select which deduped keys to fetch. Ordering is a STABLE
# hash order over the keys (rlang::hash of the canonical key string -- an md5
# digest, stable across sessions and platforms), with the key itself as the
# tie-break. Because the order is a property of the key SET, not of input order,
# re-running the same input picks the SAME sample in the SAME order (ADR-008's
# reproducibility contract). `full` mode returns every key in that order;
# `sample` mode returns its first `sample_size`. Both the selection AND the
# emitted order are deterministic.
page_inspection_select <- function(keys, sample_size, mode) {
  if (length(keys) == 0L) {
    return(character(0))
  }
  digests <- vapply(keys, rlang::hash, character(1), USE.NAMES = FALSE)
  ordered <- keys[order(digests, keys)]
  if (identical(mode, "full")) {
    return(ordered)
  }
  ordered[seq_len(as.integer(min(sample_size, length(ordered))))]
}

# Which run-wide cap (if any) is already reached BEFORE the next fetch starts.
# Checked in a fixed order so priority is deterministic; the first cap reached
# stops the run. A cap is only ever consulted while a selected key still remains
# to fetch, so exhausting the selection naturally (nothing left) never records a
# cap -- a fully-covered run is not "partial". Returns NA when no cap bit.
#
# This pre-fetch check on CUMULATIVE state is why the loop below is sequential
# and stays that way (ADR-008 amendment, SITE-rjhmkqnd). `max_pages` and
# `max_requests` are counts and could be reserved before dispatch the way
# ADR-008 §3 reserves the traversal budgets; `max_bytes` and `max_seconds`
# cannot, because a page's byte cost is known only after it is fetched. Under
# concurrency the byte/time caps would therefore cut the sample at a different
# point -- and since PAGE_* findings are emitted per sampled URL, the findings
# tibble itself would depend on completion order. Over-fetching a wave and
# discarding the excess would restore that determinism while still issuing the
# discarded requests against the inspected site, which is what these budgets
# exist to bound. Sequential is the deliberate choice, not unfinished work.
page_inspection_cap_hit <- function(st, budget, clock, start) {
  if (st$attempted >= budget$max_pages) {
    return("max_pages")
  }
  if (st$requests >= budget$max_requests) {
    return("max_requests")
  }
  if (st$bytes >= budget$max_bytes) {
    return("max_bytes")
  }
  if ((as.numeric(clock()) - start) >= budget$max_seconds) {
    return("max_seconds")
  }
  NA_character_
}

# Fetch one page with failure isolation. page_fetch() already captures
# safety_refused / transport_fail / http_status / redirect_over_budget etc. as a
# per-URL artifact WITHOUT throwing, so the loop continues on any such outcome.
# Another known failure (R/source-failures.R) gives a transport_fail artifact
# here. An unforeseen error ends the call.
page_inspection_fetch_one <- function(
  url,
  budget,
  limits,
  user_agent,
  policy,
  throttle_state,
  fetch
) {
  page <- catch_source_failure(with_phase(
    "fetch",
    url,
    fetch(
      url,
      page_body_cap = budget$max_page_bytes,
      limits = limits,
      user_agent = user_agent,
      policy = policy,
      throttle_state = throttle_state
    )
  ))
  if (!inherits(page, "condition")) {
    return(page)
  }
  page_fetch_artifact(
    requested_url = url,
    outcome = "transport_fail",
    request_user_agent = user_agent
  )
}

# The policy for one page: pinned to the advertising source's entry URL that
# shares the page's origin, else to the first, so a page no source's origin
# vouches for gets the headers in `carry` alone (ADR-003 §2). A page a local
# file advertised (origin NA), or a run that recorded no origins, keeps
# `policy`.
page_entry_policy <- function(policy, entry) {
  origins <- entry$origins
  if (is.null(origins) || anyNA(origins)) {
    return(policy)
  }
  same <- vapply(origins, fetch_same_origin, logical(1), url = entry$fetch_url)
  policy$origin_url <- if (any(same)) origins[same][[1L]] else origins[[1L]]
  policy
}

# Fold one artifact's contribution into the running budget/coverage tallies.
# `completed` counts a usable_body or partial outcome (a usable head region);
# every other outcome is a `failed` fetch; `partial` is also counted on its own.
page_inspection_tally <- function(st, art) {
  st$attempted <- st$attempted + 1L
  st$requests <- st$requests + length(art$hops)
  st$bytes <- st$bytes + length(art$body)
  if (art$outcome %in% c("usable_body", "partial")) {
    st$completed <- st$completed + 1L
  } else {
    st$failed <- st$failed + 1L
  }
  if (identical(art$outcome, "partial")) {
    st$partial <- st$partial + 1L
  }
  invisible(st)
}

# Drive page_fetch over the selected keys under the aggregate budget. Threads
# ONE shared throttle_state across every fetch (so per-host pacing works over
# the whole run) and reads the injected clock for wall-time capping. Stops at
# the first cap reached, recording which cap bit; otherwise runs the full
# selection. Accumulates artifacts (keyed by canonical key) + tallies in a
# mutable state env.
page_inspection_fetch_loop <- function(
  selected,
  entries,
  budget,
  limits,
  user_agent,
  policy,
  throttle_state,
  clock,
  fetch
) {
  start <- as.numeric(clock())
  st <- new.env(parent = emptyenv())
  st$artifacts <- list()
  st$attempted <- 0L
  st$completed <- 0L
  st$partial <- 0L
  st$failed <- 0L
  st$requests <- 0L
  st$bytes <- 0L
  st$caps_hit <- character(0)

  for (key in selected) {
    cap <- page_inspection_cap_hit(st, budget, clock, start)
    if (!is.na(cap)) {
      st$caps_hit <- cap
      break
    }
    entry <- entries[[key]]
    entry_policy <- page_entry_policy(policy, entry)
    art <- page_inspection_fetch_one(
      entry$fetch_url,
      budget,
      limits,
      user_agent,
      entry_policy,
      throttle_state,
      fetch
    )
    st$artifacts[[key]] <- list(
      fetch_url = entry$fetch_url,
      advertised = entry$advertised,
      artifact = art
    )
    page_inspection_tally(st, art)
  }

  st$elapsed <- as.numeric(clock()) - start
  st
}

# Run one page-inspection pass over `locs`: dedup -> deterministic select ->
# budgeted, failure-isolated fetch. Returns a `page_inspection_run` -- the
# per-key artifacts plus a `coverage` list shaped so E.1f can derive its
# coverage metadata (§6.2) and its transport findings.
#
# @param locs Character vector of advertised page URLs.
# @param origins Optional character vector parallel to `locs`: the entry URL
#   of the source that advertised each, NA for a local file. NULL keeps
#   `policy` for every page.
# @param budget A page_limits() list.
# @param sample_size Default sample N (caller-overridable); ignored in `full`.
# @param mode "sample" (default N) or "full" (all deduped locs, subject to the
#   caps).
# @param limits fetch_limits() forwarded to page_fetch (timeout, redirect cap,
#   500 MB per-resource ceiling).
# @param user_agent HTTP User-Agent forwarded to page_fetch.
# @param policy request_policy() forwarded to page_fetch; its `throttle` seeds
#   the shared throttle_state when one is not supplied.
# @param throttle_state Optional pre-built shared per-host throttle state; NULL
#   builds one from `policy$throttle` using the injected clock so pacing and
#   wall-time capping share one clock.
# @param clock Injectable time source (defaults to Sys.time) so wall-time
#   capping is testable offline.
# @param fetch The acquisition primitive; defaults to page_fetch (injectable).
page_inspection_run <- function(
  locs,
  origins = NULL,
  budget = page_limits(),
  sample_size = 50L,
  mode = c("sample", "full"),
  limits = fetch_limits(),
  user_agent = default_user_agent(),
  policy = request_policy(),
  throttle_state = NULL,
  clock = Sys.time,
  fetch = page_fetch
) {
  mode <- check_choice(mode)
  dedup <- page_inspection_dedup(locs, origins)
  entries <- dedup$entries
  selected <- page_inspection_select(names(entries), sample_size, mode)

  if (is.null(throttle_state)) {
    throttle_state <- throttle_state_new(policy$throttle, now = clock)
  }

  st <- page_inspection_fetch_loop(
    selected,
    entries,
    budget,
    limits,
    user_agent,
    policy,
    throttle_state,
    clock,
    fetch
  )

  coverage <- list(
    eligible = dedup$eligible,
    deduplicated = length(entries),
    selected = length(selected),
    attempted = st$attempted,
    completed = st$completed,
    partial = st$partial,
    failed = st$failed,
    skipped = length(selected) - st$attempted,
    requests = st$requests,
    bytes = st$bytes,
    elapsed = st$elapsed,
    mode = mode,
    caps_hit = st$caps_hit,
    partial_run = length(st$caps_hit) > 0L
  )

  unread <- setdiff(names(entries), names(st$artifacts))
  locs <- lapply(unname(entries[unread]), `[[`, "advertised")
  reason <- ifelse(
    unread %in% selected,
    sprintf("The page inspection limit was reached (%s)", st$caps_hit[1L]),
    "Not in the sample of pages"
  )
  structure(
    list(
      artifacts = st$artifacts,
      coverage = coverage,
      # The pages nobody fetched, and why, for the run manifest.
      unread = data.frame(
        loc = as.character(unlist(locs)),
        reason = as.character(rep(reason, lengths(locs)))
      )
    ),
    class = "page_inspection_run"
  )
}
