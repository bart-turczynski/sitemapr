# sitemap_tree(): the discovery/index structure (architecture.md §7).
#
# Public entry point from a site root to the discovery tree: one row per
# evaluated guessed-path candidate, accepted or rejected, with enough columns
# to explain discovery (depth, parent, URL, page count, gzip, status, reason,
# provenance). Accepted candidates have page_count/gzip populated from the body
# already fetched during discovery (no second request); rejected candidates
# carry their rejection reason. An accepted candidate that is a sitemapindex is
# expanded recursively by the index-expansion engine, which adds deeper,
# parented rows (depth >= 1, provenance "child-of-index") to this structure.
#
# Reused internals (do NOT reimplement here):
#   discover_candidates()  R/discovery.R        candidate fetch + classification
#   decode_document()      R/decode.R           body bytes -> decoded document
#   parse_dispatch()       R/decode.R           its content, or an error
#   expand_index()         R/index-expansion.R  recursive bounded expansion

# The tree row-schema column contract, in documented order.
sitemap_tree_cols <- function() {
  c(
    "depth",
    "parent_sitemap",
    "sitemap_url",
    "page_count",
    "gzip",
    "status",
    "reason",
    "reason_code",
    "provenance"
  )
}

# Construct the tree tibble with the stable 9-column contract and coerced types.
# Vectorized; scalar arguments recycle to the `sitemap_url` row count.
# `reason_code` is ssrfr's code for a row whose request was refused
# (R/refusal.R).
sitemap_tree_rows <- function(
  depth,
  parent_sitemap,
  sitemap_url,
  page_count,
  gzip,
  status,
  reason,
  provenance,
  reason_code = NA_character_
) {
  rows <- tibble::tibble(
    depth = as.integer(depth),
    parent_sitemap = as.character(parent_sitemap),
    sitemap_url = as.character(sitemap_url),
    page_count = as.integer(page_count),
    gzip = as.logical(gzip),
    status = as.character(status),
    reason = as.character(reason),
    reason_code = rep_len(as.character(reason_code), length(sitemap_url)),
    provenance = as.character(provenance)
  )
  rows[sitemap_tree_cols()]
}

# A 0-row tree tibble carrying the column contract and types.
empty_sitemap_tree <- function() {
  sitemap_tree_rows(
    depth = integer(0),
    parent_sitemap = character(0),
    sitemap_url = character(0),
    page_count = integer(0),
    gzip = logical(0),
    status = character(0),
    reason = character(0),
    provenance = character(0)
  )
}

# Count the pages a parsed document represents: the URL count for a urlset/text
# sitemap, or the child-sitemap count for an index.
count_pages <- function(parsed) {
  if (identical(parsed$kind, "sitemapindex")) {
    nrow(parsed$children)
  } else {
    nrow(parsed$rows)
  }
}

# The content of a candidate's or a seed's `body`, or NULL when it is no sitemap
# that can be read. Any other error is a bug, and ends the call (#108). `record`
# is the source_metadata() of the response.
parse_candidate <- function(body, url, record = NULL) {
  parsed <- catch_source_failure(with_phase(
    "decode",
    url,
    parse_dispatch(decode_document(body, url, record))
  ))
  if (!inherits(parsed, "condition")) parsed
}

# An index is expanded under the URL it was read from, so that one that lists
# itself is a cycle. A tree names a candidate by the URL it was found at. So the
# direct children of a redirected one get that URL as their parent.
reparent_tree <- function(tree, final_url, candidate_url) {
  if (nrow(tree) == 0L || is.na(final_url) || final_url == candidate_url) {
    return(tree)
  }
  moved <- tree$depth == 1L & tree$parent_sitemap %in% final_url
  tree$parent_sitemap[moved] <- candidate_url
  tree
}

sitemap_tree_expansions <- function(
  disc,
  records,
  user_agent,
  net_limits,
  index_limits,
  policy,
  throttle_state = NULL
) {
  n <- nrow(disc)
  page_count <- rep(NA_integer_, n)
  gzip <- rep(NA, n)
  expansion_parts <- list()

  for (i in seq_len(n)) {
    rec <- records[[i]]
    if (is.null(rec)) {
      next
    }
    gzip[i] <- identical(as.character(rec$format), "gzip")
    if (!identical(disc$status[[i]], "accepted")) {
      next
    }

    candidate_url <- disc$candidate_url[[i]]
    parsed <- parse_candidate(attr(rec, "body"), candidate_url, rec)
    if (is.null(parsed)) {
      next
    }
    page_count[i] <- count_pages(parsed)

    if (identical(parsed$kind, "sitemapindex")) {
      final_url <- rec$final_url[[1L]]
      ex <- with_phase(
        "expand",
        candidate_url,
        expand_index(
          final_url,
          followed_children(parsed),
          depth = 0L,
          user_agent = user_agent,
          limits = index_limits,
          net_limits = net_limits,
          policy = policy,
          throttle_state = throttle_state,
          redirects = unlist(rec$redirect_chain)
        )
      )
      part <- reparent_tree(ex$tree, final_url, candidate_url)
      expansion_parts[[length(expansion_parts) + 1L]] <- part
    }
  }

  list(page_count = page_count, gzip = gzip, expansion_parts = expansion_parts)
}

sitemap_tree_from_root <- function(
  x,
  use_robots,
  use_known_paths,
  user_agent,
  limits,
  net_limits,
  index_limits,
  policy,
  throttle_state = NULL,
  robots_txt = NULL
) {
  # ADR-008 §6: one per-host throttle store for the WHOLE walk, so discovery and
  # every same-host index expansion share a single per-host bucket rather than
  # each phase pacing from its own reset state. NULL (throttle unset) stays a
  # no-op -> byte-identical default. The state is injectable so a clock-driven
  # test can prove the store is shared across phases (the default builds one).
  if (is.null(throttle_state)) {
    throttle_state <- throttle_state_new(policy$throttle)
  }
  # Credentials stay on the site's origin, through discovery and every
  # expansion of what it finds.
  site <- create_source_records(x, as = "site")
  policy <- request_policy_pin(policy, site)
  disc <- with_phase(
    "discover",
    site$normalized_url[[1L]],
    discover_candidates(
      x,
      limits = limits,
      user_agent = user_agent,
      net_limits = net_limits,
      policy = policy,
      use_known_paths = use_known_paths,
      use_robots = use_robots,
      throttle_state = throttle_state,
      robots_txt = robots_txt
    )
  )
  records <- attr(disc, "records")
  expanded <- sitemap_tree_expansions(
    disc,
    records,
    user_agent,
    net_limits,
    index_limits,
    policy,
    throttle_state
  )

  base <- sitemap_tree_rows(
    depth = 0L,
    parent_sitemap = NA_character_,
    sitemap_url = disc$candidate_url,
    page_count = expanded$page_count,
    gzip = expanded$gzip,
    status = disc$status,
    reason = disc$reason,
    reason_code = disc$reason_code,
    provenance = disc$provenance
  )

  if (length(expanded$expansion_parts) > 0L) {
    do.call(rbind, c(list(base), expanded$expansion_parts))
  } else {
    base
  }
}

#' Discover a site's sitemaps as a tree
#'
#' Discovers a site's sitemaps and returns them as a tree: one row per evaluated
#' sitemap, `accepted` or `rejected`, with the columns needed to explain the
#' result. Two input modes select what `x` is:
#'
#' \describe{
#'   \item{`from = "root"` (default)}{`x` is a site-root URL. `sitemap_tree()`
#'     reads robots.txt `Sitemap:` directives (provenance `"robots"`) and tries
#'     the guessed-path catalog (every generic guess first, then
#'     WordPress/Shopify), classifying each candidate. A guessed path that 404s
#'     is a `rejected` `not-found` row, never a validation finding, and a single
#'     unreachable guess never fails the call. Robots rules (`Disallow`/`Allow`)
#'     are never applied — only the `Sitemap:` directive is read (ADR-006). Turn
#'     either source off with `use_robots` / `use_known_paths`. To check the
#'     sitemaps a robots.txt you hold declares (a draft not yet deployed, or a
#'     body you fetched yourself), pass its text as `robots_txt`.}
#'   \item{`from = "sitemap"`}{`x` is the exact URL of a sitemap or a
#'     sitemapindex, or a file with one. `sitemap_tree()` reads that one (no
#'     catalog, no guessing) and, if it is a `sitemapindex`, expands it. The
#'     root row carries provenance `"seed"`. A URL that cannot be fetched, or a
#'     document that cannot be read, yields a single `rejected` seed row. A file
#'     that is missing or cannot be opened is an error.}
#' }
#'
#' In both modes each accepted candidate's page count and gzip flag come from
#' the body fetched during discovery, so no source is requested twice, and an
#' accepted `sitemapindex` is expanded recursively (cycle-safe, depth- and
#' count-capped), contributing deeper rows parented to the index with provenance
#' `"child-of-index"`. To discover from sitemap bytes you already fetched
#' yourself (no network for the root), use [sitemap_tree_from_bytes()].
#'
#' @param x A single URL (character). With `from = "root"` a site-root URL (a
#'   bare host is accepted and normalized to `https://` via the shared
#'   site-entrypoint policy); with `from = "sitemap"` an exact sitemap URL, or
#'   the path of a file.
#' @param from Input mode: `"root"` (default) treats `x` as a site root and
#'   runs discovery; `"sitemap"` treats `x` as an exact sitemap and reads only
#'   that.
#' @param use_robots When `from = "root"`, fetch robots.txt and add every
#'   `Sitemap:` directive it lists (provenance `"robots"`), deduplicated against
#'   the guessed paths. Default `TRUE`. Robots rules (`Disallow`/`Allow`) are
#'   never applied — only the `Sitemap:` directive is read.
#' @param robots_txt Optional robots.txt text (a string, or a character vector
#'   of lines) to read in place of fetching `<origin>/robots.txt`. Its
#'   `Sitemap:` directives become the `"robots"` rows, each fetched and expanded
#'   exactly as those of a fetched robots.txt would be; `x` names the site.
#'   Combine with `use_known_paths = FALSE` for one row per declared sitemap
#'   (plus any index children). Requires `from = "root"` and `use_robots =
#'   TRUE`. Default `NULL` fetches robots.txt.
#' @param use_known_paths When `from = "root"`, try the guessed-path catalog
#'   (provenance `"guessed-path"`). Default `TRUE`. Set both `use_robots` and
#'   `use_known_paths` to `FALSE` for an empty tree.
#' @param limits Discovery limits (the candidate cap), as from
#'   `discovery_limits()`. Used only when `from = "root"`.
#' @param net_limits Network limits for the per-candidate fetches, as from
#'   `fetch_limits()`.
#' @inheritParams read_sitemap
#' @section Errors:
#' A sitemap that cannot be fetched or read is a `rejected` row, or one without
#' a page count. A file that cannot be opened is an error. Any error has the
#' class `sitemapr_error`, and [sitemapr_conditions] lists the classes below it.
#' An error that sitemapr did not foresee, a `sitemapr_internal_error`, is a bug
#' in the package: it ends the call, and no tree is returned.
#' @return A tibble with one row per evaluated sitemap (and per expanded index
#'   child) and columns `depth`, `parent_sitemap`, `sitemap_url`, `page_count`,
#'   `gzip`, `status`, `reason`, `reason_code`, and `provenance`. Accepted rows
#'   carry a `page_count`/`gzip`; rejected rows carry their rejection `reason`
#'   and `NA` page count. `reason_code` says why a request was refused, or that
#'   an address cannot be read, and is `NA` otherwise (see [request_policy()]).
#'   [problems()] of it lists the headers of `policy` that were held
#'   back from a site, if any (see [request_policy()]).
#' @seealso [sitemap_tree_from_bytes()] to discover from already-fetched bytes.
#' @export
#' @examples
#' # Discover a site's sitemaps from its root URL as a tree of candidates.
#' # sitemap_tree("https://example.com")
#'
#' # A bare host is accepted and normalized to https://.
#' # sitemap_tree("example.com")
#'
#' # Fetch and expand one exact sitemap URL, skipping the guessed-path catalog.
#' # sitemap_tree("https://example.com/sitemap_index.xml", from = "sitemap")
#'
#' # Check the sitemaps a draft robots.txt declares, before deploying it.
#' # sitemap_tree(
#' #   "https://example.com",
#' #   robots_txt = "Sitemap: https://example.com/news.xml",
#' #   use_known_paths = FALSE
#' # )
sitemap_tree <- function(
  x,
  from = c("root", "sitemap"),
  use_robots = TRUE,
  use_known_paths = TRUE,
  user_agent = default_user_agent(),
  limits = discovery_limits(),
  net_limits = fetch_limits(),
  index_limits = NULL,
  policy = request_policy(),
  max_active = NULL,
  robots_txt = NULL
) {
  user_agent <- check_user_agent_arg(user_agent, "user_agent")
  from <- check_choice(from)
  check_switch(use_robots, "use_robots")
  check_switch(use_known_paths, "use_known_paths")
  robots_txt <- check_robots_txt_call(robots_txt, from, use_robots)
  # Refuse a bad cap before any fetch.
  findings_per_code_cap()
  limits <- check_limits_arg(limits, "limits", discovery_limits)
  net_limits <- check_limits_arg(net_limits, "net_limits", fetch_limits)
  index_limits <- resolve_index_limits(index_limits)
  policy <- policy_set_max_active(check_policy_arg(policy), max_active)
  policy <- held_back_log(policy)
  check_tree_source(x)

  with_phase("combine", NA, {
    tree <- if (identical(from, "sitemap")) {
      seed_tree_from_input(
        x,
        user_agent = user_agent,
        net_limits = net_limits,
        index_limits = index_limits,
        policy = policy
      )
    } else {
      sitemap_tree_from_root(
        x,
        use_robots,
        use_known_paths,
        user_agent,
        limits,
        net_limits,
        index_limits,
        policy,
        robots_txt = robots_txt
      )
    }
    tree_with_problems(tree, policy)
  })
}

# Nothing else checks `x`. It is looked at before the work starts, so that an
# error in the caller's own argument is not called an internal one.
check_tree_source <- function(x) {
  if (length(x) > 1L) {
    abort("`x` must be a single URL.", class = "sitemapr_bad_input")
  }
  if (length(x) == 1L && is.na(x)) {
    abort("`x` must not be NA.", class = "sitemapr_bad_input")
  }
}
