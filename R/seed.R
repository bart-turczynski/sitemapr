# Explicit-seed discovery (SITE-roktqpyi).
#
# Build a discovery tree from a single explicit seed instead of the guessed-path
# catalog: either an exact sitemap/sitemapindex URL (fetched once, no catalog)
# or already-fetched sitemap bytes (parsed in memory). A sitemapindex seed is
# expanded RECURSIVELY over the network with the same bounds as
# `discover_sitemaps()` and `read_sitemap()` (cycle-safe, depth- and
# child-count-capped). Every seed root row carries provenance `"seed"`; children
# keep `"child-of-index"`.
#
# Reused internals (do NOT reimplement here):
#   create_source_records()  R/input.R           input -> normalized record
#   fetch_candidate()        R/discovery.R       fetch -> record, status, reason
#   parse_candidate()        R/sitemap-tree.R    body bytes -> content, or NULL
#   expand_index()           R/index-expansion.R recursive bounded expansion
#   count_pages()            R/sitemap-tree.R    parsed doc -> page/child count
#   sniff_format()           R/sniff.R           raw bytes -> format string

# The depth-0 seed root row (accepted) plus its recursive expansion. An index
# seed contributes deeper `child-of-index` rows; a urlset/text seed is a single
# row. `root_url` is the seed's own URL (redirect-resolved for a fetched URL,
# the caller-supplied source URL for bytes) and seeds the expansion cycle set,
# as do the `redirects` that led to it.
seed_accepted_tree <- function(
  parsed,
  root_url,
  gzip,
  user_agent,
  index_limits,
  net_limits,
  policy,
  redirects = NULL,
  throttle_state = NULL,
  from_file = FALSE
) {
  root_row <- sitemap_tree_rows(
    depth = 0L,
    parent_sitemap = NA_character_,
    sitemap_url = root_url,
    page_count = count_pages(parsed),
    gzip = gzip,
    status = "accepted",
    reason = NA_character_,
    provenance = "seed"
  )
  if (!identical(parsed$kind, "sitemapindex")) {
    return(root_row)
  }
  ex <- with_phase(
    "expand",
    root_url,
    expand_index(
      root_url,
      followed_children(parsed),
      depth = 0L,
      user_agent = user_agent,
      limits = index_limits,
      net_limits = net_limits,
      policy = policy,
      throttle_state = throttle_state,
      redirects = redirects,
      from_file = from_file
    )
  )
  log_left_children(policy, ex)
  rbind(root_row, ex$tree)
}

# A single rejected depth-0 seed row: the seed could not be fetched or parsed.
# Keeps the tree contract (a tibble is always returned) rather than erroring on
# a content/transport failure, mirroring `discover_sitemaps()`'s candidate
# handling.
seed_rejected_tree <- function(
  root_url,
  reason,
  reason_code = NA_character_
) {
  sitemap_tree_rows(
    depth = 0L,
    parent_sitemap = NA_character_,
    sitemap_url = root_url,
    page_count = NA_integer_,
    gzip = NA,
    status = "rejected",
    reason = reason,
    reason_code = reason_code,
    provenance = "seed"
  )
}

# Build a seed tree from one sitemap or sitemapindex, a URL or a file.
seed_tree_from_input <- function(
  x,
  user_agent,
  net_limits,
  index_limits,
  policy = request_policy()
) {
  if (!is.character(x) || length(x) != 1L || is.na(x) || !nzchar(x)) {
    abort(
      "`x` must be a single non-empty sitemap URL when `from = \"sitemap\"`.",
      class = "sitemapr_bad_input"
    )
  }

  rec_row <- create_source_records(x, as = "sitemap")
  policy <- request_policy_pin(policy, rec_row)
  seed_tree <- if (is_local_source(rec_row)) {
    seed_tree_from_file
  } else {
    seed_tree_from_url
  }
  seed_tree(rec_row, user_agent, net_limits, index_limits, policy)
}

# Fetch the sitemap once (no catalog), parse the body, and expand a
# sitemapindex. A fetch/HTTP/parse failure yields a single rejected seed row.
seed_tree_from_url <- function(
  rec_row,
  user_agent,
  net_limits,
  index_limits,
  policy
) {
  # The seed and what it lists share the wait between requests (ADR-008 §6).
  throttle_state <- throttle_state_new(policy$throttle)

  fetched <- fetch_candidate(
    rec_row,
    "generic",
    NA_character_,
    user_agent,
    net_limits,
    policy,
    throttle_state = throttle_state
  )
  if (identical(fetched$status, "rejected")) {
    return(seed_rejected_tree(
      rec_row$normalized_url[[1L]],
      fetched$reason,
      fetched$reason_code
    ))
  }

  rec <- fetched$rec
  parsed <- parse_candidate(attr(rec, "body"), rec$final_url, rec)
  if (is.null(parsed)) {
    return(seed_rejected_tree(rec$final_url, "unparseable"))
  }

  gzip <- identical(as.character(rec$format), "gzip")
  seed_accepted_tree(
    parsed,
    rec$final_url,
    gzip,
    user_agent,
    index_limits,
    net_limits,
    policy,
    redirects = unlist(rec$redirect_chain),
    throttle_state = throttle_state
  )
}

# The same for a file. One that can't be read is an error: there is no address
# that a rejected row could be about.
seed_tree_from_file <- function(
  source,
  user_agent,
  net_limits,
  index_limits,
  policy
) {
  read <- for_one_source(source, read_local_source(source, policy))
  parsed <- parse_candidate(read$bytes, read$base)
  if (is.null(parsed)) {
    return(seed_rejected_tree(read$base, "unparseable"))
  }
  seed_accepted_tree(
    parsed,
    read$base,
    identical(read$meta$format, "gzip"),
    user_agent,
    index_limits,
    net_limits,
    policy,
    from_file = TRUE
  )
}

# The bytes of a text. Where R knows its encoding, the characters count and not
# what the XML declaration says, which was about the file: they go out as UTF-8
# with a byte-order mark, which wins over the declaration (RFC 7303 §3.2).
seed_text_bytes <- function(text) {
  if (Encoding(text) == "unknown") {
    return(charToRaw(text))
  }
  mark <- "\ufeff"
  text <- enc2utf8(text)
  charToRaw(if (startsWith(text, mark)) text else paste0(mark, text))
}

seed_bytes_input <- function(bytes) {
  if (is.character(bytes) && length(bytes) == 1L && !is.na(bytes)) {
    return(seed_text_bytes(bytes))
  }
  if (is.raw(bytes)) {
    return(bytes)
  }
  abort(
    "`bytes` must be a raw vector or a length-1 character string.",
    class = "sitemapr_bad_input"
  )
}

seed_source_url_input <- function(source_url) {
  if (
    is.character(source_url) &&
      length(source_url) == 1L &&
      !is.na(source_url) &&
      nzchar(source_url)
  ) {
    class <- "sitemapr_input_parse_error"
    source_url <- check_readable(source_url, "source_url", class = class)
    if (is_local_file_input(source_url)) {
      return(source_url)
    }
    # A slip in the scheme names another site, whose children would get the
    # headers of `policy`. Any other text serves as a name.
    if (scheme_mistyped(source_url)) {
      parse_input_url(source_url)
    }
    if (seed_names_host(source_url)) {
      source_url <- seed_site_url(source_url)
    }
    return(hide_login(source_url))
  }
  abort(
    "`source_url` must be a single non-empty URL.",
    class = "sitemapr_bad_input"
  )
}

# Is `source_url` an address that only lacks its scheme, as "a.test/ix.xml"?
# With the scheme it is known again where an index lists it. A host with a dot
# and a slash behind it tell it from a name such as "sitemap.xml".
seed_names_host <- function(source_url) {
  if (
    has_explicit_scheme(source_url) ||
      !grepl("^[^/?#@[:space:]]+[.][^/?#@[:space:]]+/", source_url)
  ) {
    return(FALSE)
  }
  parsed <- parse_url_adapter(seed_site_url(source_url))
  url_parse_usable(parsed$parse_status[[1L]])
}

# The URL whose site gets what `policy` adds: `source_url`, with the scheme it
# may lack, as in every other call. It never names a file, as the bytes are
# here.
seed_site_url <- function(source_url) {
  if (has_explicit_scheme(source_url)) {
    return(source_url)
  }
  paste0("https://", source_url)
}

#' Discover a site's sitemaps from already-fetched bytes
#'
#' Builds the same discovery tree as [discover_sitemaps()], but from sitemap
#' bytes you have already fetched yourself rather than from a site root. This is
#' the explicit-seed entry point for sources `discover_sitemaps()` cannot fetch
#' directly — for example a site behind a TLS-fingerprint bot wall, whose
#' sitemap you retrieved through a browser or proxy. The root document is parsed
#' in memory (no network request for it); if it is a `sitemapindex`, its child
#' sitemaps are still fetched and expanded over the network, cycle-safe and
#' depth- and count-capped, exactly as [discover_sitemaps()] and
#' [read_sitemap()] do.
#'
#' A leaf `urlset`/text seed performs no network access at all. The root row
#' carries `provenance = "seed"`; expansion children carry `"child-of-index"`.
#' Content that cannot be parsed yields a single `rejected` seed row rather than
#' an error.
#'
#' @param bytes The raw sitemap document: a raw vector, or a length-1 character
#'   string of the sitemap text. Transparent gzip is inflated automatically.
#' @param source_url The URL the bytes came from (length-1 character). Used as
#'   the root row's `sitemap_url`, as the cycle-detection identity for
#'   expansion, and as the parent attribution for expanded children. An address
#'   without a scheme, such as `"example.com/sitemap.xml"`, gets `https://`.
#' @param user_agent The User-Agent header for the child fetches an index seed
#'   triggers. Defaults to the package User-Agent.
#' @param ... Not used. All arguments after it need their name.
#' @param limits Network limits for the child fetches, as from
#'   `fetch_limits()`.
#' @param index_limits Sitemapindex-expansion bounds, as from `index_limits()`.
#'   Defaults to `index_limits()`.
#' @param policy A request policy applied to every index-child HTTP hop.
#'   Defaults to the no-op policy.
#' @inheritSection discover_sitemaps Errors
#' @return A tibble with the same 9-column contract as [discover_sitemaps()]:
#'   `depth`, `parent_sitemap`, `sitemap_url`, `page_count`, `gzip`, `status`,
#'   `reason`, `reason_code` and `provenance`, and the same
#'   [sitemap_problems()].
#' @seealso [discover_sitemaps()] for discovery from a site root or an exact
#'   URL.
#' @export
#' @examples
#' # Parse an already-fetched leaf sitemap with no network access.
#' xml <- paste0(
#'   '<urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">',
#'   "<url><loc>https://example.com/</loc></url>",
#'   "<url><loc>https://example.com/about</loc></url>",
#'   "</urlset>"
#' )
#' discover_sitemaps_from_bytes(xml, "https://example.com/sitemap.xml")
discover_sitemaps_from_bytes <- function(
  bytes,
  source_url,
  ...,
  user_agent = default_user_agent(),
  limits = fetch_limits(),
  index_limits = NULL,
  policy = request_policy()
) {
  check_dots(...)
  findings_per_code_cap()
  user_agent <- check_user_agent_arg(user_agent, "user_agent")
  bytes <- seed_bytes_input(bytes)
  source_url <- seed_source_url_input(source_url)
  net_limits <- check_limits_arg(limits, "limits", fetch_limits)
  index_limits <- resolve_index_limits(index_limits)
  policy <- held_back_log(check_policy_arg(policy))
  policy <- request_policy_pin(policy, seed_site_url(source_url))

  with_phase("combine", NA, {
    parsed <- parse_candidate(bytes, source_url)
    tree <- if (is.null(parsed)) {
      seed_rejected_tree(source_url, "unparseable")
    } else {
      seed_accepted_tree(
        parsed,
        source_url,
        gzip = identical(sniff_format(bytes), "gzip"),
        user_agent,
        index_limits,
        net_limits,
        policy
      )
    }
    tree_with_problems(tree, policy)
  })
}
