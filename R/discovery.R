# Sitemap discovery from a site root (Discovery slice; docs/sitemap-spec.md §9).
#
# Builds the ordered, deduplicated set of candidate sitemap URLs to try against
# a site root from the enabled discovery sources: robots.txt `Sitemap:`
# directives (R/robots.R; ADR-006) and the guessed-path catalog
# (R/discovery-catalog.R), each toggled by `use_robots` / `use_known_paths`.
# robots directives take precedence over catalog guesses on dedup. This file
# owns candidate-URL assembly, full-URL deduplication, the candidate-count cap,
# and classification of candidates into accepted/rejected rows.
#
# Reused internals (do NOT reimplement here):
#   create_source_records()  R/input.R  root -> normalized origin (as = "site")
#   parse_url_adapter()       R/url.R    canonical URL component parse
#   build_fetch_key()         R/url.R    preserve refusals during dedup
#   discovery_catalog()       R/discovery-catalog.R  ordered guess catalog

#' Default limits for discovery
#'
#' Returns the configurable limits applied while discovering candidates. The
#' candidate cap bounds how many distinct guessed-path candidates are evaluated
#' against a single site root (after deduplication), so a large catalog can
#' never trigger an unbounded burst of requests.
#'
#' @param max_candidates Maximum number of distinct candidates to evaluate.
#'   Resolves from the argument, then `getOption("sitemapr.max_candidates")`,
#'   then the default of 50.
#' @return A named list of limits with coerced types.
#' @seealso [fetch_limits()] and [index_limits()] for the other bound
#'   constructors, and [sitemap_tree()] which accepts discovery limits.
#' @export
#' @examples
#' discovery_limits()
#' discovery_limits(max_candidates = 10)
discovery_limits <- function(
  max_candidates = getOption("sitemapr.max_candidates", 50L)
) {
  list(max_candidates = count_limit(max_candidates, "max_candidates"))
}

#' Build the ordered, deduplicated candidate set for a site root
#'
#' Joins each guessed-path catalog entry to the normalized origin of `root`,
#' producing absolute candidate URLs in catalog order (every generic guess
#' first, then CMS guesses). Candidates are deduplicated on the full-URL
#' identity key — keeping the first (catalog-order) occurrence — so a CMS entry
#' whose URL equals a generic one (Shopify's `/sitemap.xml`) yields a single
#' candidate and a single request. The candidate cap then truncates the list.
#'
#' The root is normalized through the shared site-entrypoint policy
#' (`create_source_records(as = "site")`): a schemeless root gets `https://`,
#' the host is IDNA/lower-cased, and any path/query/fragment is dropped to the
#' bare `scheme://host[:port]` origin before the catalog paths are appended.
#'
#' @param root A single site-root URL (character). A bare host is accepted.
#' @param catalog The guess catalog, as from `discovery_catalog()`.
#' @param limits Discovery limits, as from `discovery_limits()`.
#' @return A tibble with columns `candidate_url`, `catalog_path`, `kind`,
#'   `source`, and `loc_key`, ordered by catalog precedence, deduplicated on
#'   `loc_key`, and truncated to the candidate cap. A root that cannot be
#'   parsed raises the underlying `create_source_records()` classed error.
#' @keywords internal
#' @noRd
discovery_candidates <- function(
  root,
  catalog = discovery_catalog(),
  limits = discovery_limits()
) {
  if (
    !is.character(root) || length(root) != 1L || is.na(root) || !nzchar(root)
  ) {
    abort(
      "`root` must be a single non-empty site-root URL.",
      class = "sitemapr_bad_input"
    )
  }

  root_rec <- create_source_records(root, as = "site")
  origin <- root_rec$normalized_url[[1L]]

  # Build the fetch URLs from the normalized origin + catalog paths. The origin
  # retains any explicit port; `rurl::clean_url` would drop a non-default port,
  # so the fetch key, which keeps the port, drives dedup.
  candidate_url <- paste0(origin, catalog$path)
  cand <- tibble::tibble(
    candidate_url = candidate_url,
    catalog_path = catalog$path,
    kind = catalog$kind,
    source = catalog$source,
    loc_key = build_fetch_key(parse_url_adapter(candidate_url))
  )

  # Dedup on the full-URL identity, keeping the first (catalog-order) hit, THEN
  # enforce the candidate cap — mirroring create_source_records()' ordering.
  cand <- cand[!duplicated(cand$loc_key), , drop = FALSE]
  if (nrow(cand) > limits$max_candidates) {
    cand <- cand[seq_len(limits$max_candidates), , drop = FALSE]
  }

  tibble::as_tibble(cand)
}

# Classify one candidate's fetch outcome into (status, reason, http_status).
# Accepted on a 2xx; otherwise rejected with a reason that distinguishes a
# missing guess (`not-found`) from other HTTP and transport outcomes. A 404 is
# an ordinary rejected candidate, NEVER a finding (docs/sitemap-spec.md §9). The
# accepted reason records how the candidate was discovered: `robots` for a
# robots.txt `Sitemap:` directive, else the catalog basis.
classify_candidate <- function(kind, source, rec, provenance = "guessed-path") {
  ok_reason <- if (identical(provenance, "robots")) {
    "robots"
  } else if (identical(kind, "cms")) {
    paste0("catalog-", source)
  } else {
    "catalog-generic"
  }

  if (is.na(rec$error_class)) {
    return(list(
      status = "accepted",
      reason = ok_reason,
      http_status = as.integer(rec$status)
    ))
  }

  status <- as.integer(rec$status)
  reason <- if (!is.na(status) && status == 404L) {
    "not-found"
  } else if (!is.na(status)) {
    paste0("http-", status)
  } else {
    "unreachable"
  }
  list(status = "rejected", reason = reason, http_status = status)
}

# One fetch of discovery's, without the warning on a non-2xx status: a missing
# guessed path or robots.txt is normal. `url` is a URL or a source record.
# Returns the fetch record, or the condition of the fetch that failed.
try_discovery_fetch <- function(url, ...) {
  catch_source_failure(with_phase(
    "fetch",
    if (is.data.frame(url)) url$normalized_url[[1L]] else url,
    withCallingHandlers(
      fetch_source(url, ...),
      sitemapr_http_warning = function(w) invokeRestart("muffleWarning")
    )
  ))
}

# The word for an address that a fetch ending in the condition `cnd` got
# nothing from.
unread_reason <- function(cnd) {
  if (fetch_policy_refusal(cnd)) {
    "blocked"
  } else if (inherits(cnd, "sitemapr_content_coding")) {
    "undecodable"
  } else {
    "unreachable"
  }
}

# Fetch one candidate, and turn a transport/SSRF/timeout ABORT into a rejected
# outcome instead of letting it fail the whole discovery.
# Returns list(rec, status, reason, reason_code, http_status, final_url, cnd);
# `rec` is the fetch record (carrying the body attribute) for an evaluated
# response, else NULL, and `cnd` the aborting condition (a timeout, a refusal)
# or NULL.
fetch_candidate <- function(
  candidate_url,
  kind,
  source,
  user_agent,
  limits,
  policy = request_policy(),
  provenance = "guessed-path",
  throttle_state = NULL
) {
  rec <- try_discovery_fetch(
    candidate_url,
    user_agent = user_agent,
    limits = limits,
    policy = policy,
    throttle_state = throttle_state
  )

  if (inherits(rec, "condition")) {
    return(list(
      rec = NULL,
      status = "rejected",
      reason = unread_reason(rec),
      reason_code = fetch_reason_code(rec),
      http_status = NA_integer_,
      final_url = NA_character_,
      cnd = rec
    ))
  }

  cls <- classify_candidate(kind, source, rec, provenance = provenance)
  list(
    rec = rec,
    status = cls$status,
    reason = cls$reason,
    reason_code = NA_character_,
    http_status = cls$http_status,
    final_url = as.character(rec$final_url),
    cnd = NULL
  )
}

# Build the robots.txt `Sitemap:` candidate frame for a normalized origin, in
# the same column shape as `discovery_candidates()` plus a `provenance` column.
# Returns a 0-row frame when robots discovery is off or yields no directives.
robots_candidates <- function(
  origin,
  user_agent,
  net_limits,
  policy,
  throttle_state = NULL,
  robots_txt = NULL,
  evidence = NULL
) {
  urls <- discover_robots_sitemaps(
    origin,
    user_agent = user_agent,
    net_limits = net_limits,
    policy = policy,
    throttle_state = throttle_state,
    robots_txt = robots_txt,
    evidence = evidence
  )
  if (length(urls) == 0L) {
    return(NULL)
  }
  # The robots.txt the directives were read from, after any redirect (NA for
  # supplied text): a root audit names it and compares hosts against it.
  robots_url <- attr(urls, "robots_url", exact = TRUE)
  if (is.null(robots_url)) {
    robots_url <- NA_character_
  }
  data.frame(
    candidate_url = as.character(urls),
    catalog_path = NA_character_,
    kind = "robots",
    source = NA_character_,
    provenance = "robots",
    robots_url = robots_url,
    loc_key = vapply(
      urls,
      function(u) build_fetch_key(parse_url_adapter(u)),
      character(1L),
      USE.NAMES = FALSE
    ),
    stringsAsFactors = FALSE
  )
}

empty_discovery_candidates <- function(root) {
  # Validate `root` even when both sources are off, for a consistent contract.
  create_source_records(root, as = "site")
  tibble::tibble(
    candidate_url = character(0),
    catalog_path = character(0),
    kind = character(0),
    source = character(0),
    provenance = character(0),
    robots_url = character(0),
    loc_key = character(0)
  )
}

guessed_path_candidates <- function(root, catalog, limits) {
  g <- discovery_candidates(root, catalog = catalog, limits = limits)
  data.frame(
    candidate_url = g$candidate_url,
    catalog_path = g$catalog_path,
    kind = g$kind,
    source = g$source,
    provenance = rep("guessed-path", nrow(g)),
    robots_url = rep(NA_character_, nrow(g)),
    loc_key = g$loc_key,
    stringsAsFactors = FALSE
  )
}

# Assemble the ordered, deduplicated candidate set for `root` from the enabled
# discovery sources: robots.txt `Sitemap:` directives first (authoritative),
# then the guessed-path catalog. Deduplication on the full-URL identity key
# keeps the first (robots-then-catalog order) occurrence, so a URL listed in
# both robots.txt and the catalog is a single `robots` candidate; the candidate
# cap then applies to the combined set. Returns a tibble with `provenance`.
assemble_candidates <- function(
  root,
  catalog,
  limits,
  user_agent,
  net_limits,
  policy,
  use_known_paths,
  use_robots,
  throttle_state = NULL,
  robots_txt = NULL,
  evidence = NULL
) {
  parts <- list()

  if (isTRUE(use_robots)) {
    origin <- create_source_records(root, as = "site")$normalized_url[[1L]]
    parts[[length(parts) + 1L]] <- robots_candidates(
      origin,
      user_agent,
      net_limits,
      policy,
      throttle_state,
      robots_txt,
      evidence
    )
  }

  if (isTRUE(use_known_paths)) {
    parts[[length(parts) + 1L]] <- guessed_path_candidates(
      root,
      catalog,
      limits
    )
  }

  parts <- Filter(Negate(is.null), parts)
  if (length(parts) == 0L) {
    return(empty_discovery_candidates(root))
  }

  cand <- do.call(rbind, parts)
  cand <- cand[!duplicated(cand$loc_key), , drop = FALSE]
  if (nrow(cand) > limits$max_candidates) {
    cand <- cand[seq_len(limits$max_candidates), , drop = FALSE]
  }
  tibble::as_tibble(cand)
}

#' Evaluate discovery candidates against a site root
#'
#' Assembles the candidate set for `root` from the enabled discovery sources
#' (`assemble_candidates()`) and fetches each one, classifying it as `accepted`
#' (a 2xx response) or `rejected` (a 404 becomes reason `not-found`; other
#' non-2xx become `http-<status>`; a refused request becomes `blocked`;
#' an answer whose body cannot be decoded becomes `undecodable`; a timeout,
#' another transport failure or an address that cannot be read becomes
#' `unreachable`). A missing guess is a rejected
#' candidate, never a finding, and one unreachable guess never fails discovery.
#'
#' Two sources feed the candidate set: robots.txt `Sitemap:` directives
#' (provenance `robots`) and the guessed-path catalog (provenance
#' `guessed-path`), each toggled by `use_robots` / `use_known_paths`. robots.txt
#' is fetched only
#' for its `Sitemap:` directives, and not at all when `robots_txt` supplies its
#' text; robots rules (`Disallow`/`Allow`) are never
#' applied (ADR-006).
#'
#' The fetch record for each evaluated response (carrying the body attribute) is
#' returned in the `records` attribute, parallel to the result rows, so the
#' `sitemap_tree()` assembler can populate page-count/gzip for accepted
#' candidates without a second fetch.
#'
#' @param root A single site-root URL (character). A bare host is accepted.
#' @param catalog The guess catalog, as from `discovery_catalog()`.
#' @inheritParams sitemap_tree
#' @param evidence Optional environment for audit coverage evidence.
#' @return A tibble with one row per evaluated candidate and columns
#'   `candidate_url`, `catalog_path`, `kind`, `source`, `provenance`, `status`,
#'   `reason`, `reason_code`, `http_status`, `final_url` and `robots_url` (the
#'   robots.txt a `robots` candidate was read from, after redirects; NA
#'   otherwise). The
#'   `records` attribute holds the parallel list of fetch records and the
#'   `conditions` attribute the aborting condition of each, or NULL.
#' @keywords internal
#' @noRd
discover_candidates <- function(
  root,
  catalog = discovery_catalog(),
  limits = discovery_limits(),
  user_agent = default_user_agent(),
  net_limits = fetch_limits(),
  policy = request_policy(),
  use_known_paths = TRUE,
  use_robots = TRUE,
  throttle_state = NULL,
  robots_txt = NULL,
  evidence = NULL
) {
  # Entry points pin first; this is the backstop for one that forgets.
  policy <- request_policy_pin(policy, create_source_records(root, as = "site"))
  # One per-host throttle state shared across robots + every candidate fetch of
  # this discovery pass. A NULL policy throttle yields a NULL state (no pacing).
  if (is.null(throttle_state)) {
    throttle_state <- throttle_state_new(policy$throttle)
  }

  cand <- assemble_candidates(
    root,
    catalog = catalog,
    limits = limits,
    user_agent = user_agent,
    net_limits = net_limits,
    policy = policy,
    use_known_paths = use_known_paths,
    use_robots = use_robots,
    throttle_state = throttle_state,
    robots_txt = robots_txt,
    evidence = evidence
  )

  outcomes <- lapply(seq_len(nrow(cand)), function(i) {
    fetch_candidate(
      cand$candidate_url[[i]],
      cand$kind[[i]],
      cand$source[[i]],
      user_agent = user_agent,
      limits = net_limits,
      policy = policy,
      provenance = cand$provenance[[i]],
      throttle_state = throttle_state
    )
  })

  result <- tibble::tibble(
    candidate_url = cand$candidate_url,
    catalog_path = cand$catalog_path,
    kind = cand$kind,
    source = cand$source,
    provenance = cand$provenance,
    status = vapply(outcomes, `[[`, character(1L), "status"),
    reason = vapply(outcomes, `[[`, character(1L), "reason"),
    reason_code = vapply(outcomes, `[[`, character(1L), "reason_code"),
    http_status = vapply(outcomes, `[[`, integer(1L), "http_status"),
    final_url = vapply(outcomes, `[[`, character(1L), "final_url"),
    robots_url = as.character(cand$robots_url)
  )
  attr(result, "records") <- lapply(outcomes, `[[`, "rec")
  attr(result, "conditions") <- lapply(outcomes, `[[`, "cnd")
  result
}
