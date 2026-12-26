# robots.txt Sitemap: directive discovery (SITE-stxkwfbq; revisits ADR-002).
#
# The `Sitemap:` directive is GROUP-INDEPENDENT: unlike `Disallow`/`Allow`, it
# is not scoped to any `User-agent` group and applies to the whole file. Sitemap
# discovery therefore needs only a focused directive extractor, NOT a full
# robots.txt grammar with User-agent group parsing. (ADR-002's objection to a
# "thin" parser concerned User-agent scoping for `Disallow`/`Allow` rules, which
# does not apply to the `Sitemap:` directive; see ADR-006.)
#
# This engine never applies robots rules (`Disallow`/`Allow`) — that remains out
# of scope. It only harvests `Sitemap:` URLs to feed the discovery pipeline.
#
# Reused internals (do NOT reimplement here):
#   fetch_source()       R/fetch.R   bounded, SSRF-safe fetch
#   parse_url_adapter()  R/url.R     canonical URL component parse
#   build_fetch_key()    R/url.R     full-URL fetch identity for dedup

# Build the robots.txt URL for a normalized origin (`scheme://host[:port]`).
robots_txt_url <- function(origin) {
  file.path(origin, "robots.txt")
}

# Is `url` an absolute http(s) URL with a parseable host? A `Sitemap:` directive
# must be an absolute URL (sitemaps.org / robots.txt spec); a relative or
# non-http value, or one that does not parse (an invalid port), is not a usable
# sitemap location.
robots_is_http_url <- function(url) {
  if (!grepl("^https?://", url, ignore.case = TRUE)) {
    return(FALSE)
  }
  parsed <- parse_url_adapter(url)
  # As create_source_records() has it: an audit reads the address again.
  !scheme_mistyped(url) &&
    url_parse_usable(parsed$parse_status[[1L]]) &&
    !is.na(parsed$host[[1L]]) &&
    nzchar(parsed$host[[1L]])
}

# Extract sitemap URLs from robots.txt text. The `Sitemap:` directive is matched
# per line, case-insensitively and tolerant of the `site-map` misspelling. Order
# is preserved; duplicates are removed on the full-URL identity key. A directive
# whose value is not an absolute http(s) URL is skipped with a warning (never an
# error), so a single malformed line cannot fail discovery.
parse_robots_sitemaps <- function(text) {
  lines <- split_lines(text)
  pat <- "(?i)^\\s*site-?map\\s*:\\s*(\\S.*?)\\s*$"
  hits <- grepl(pat, lines, perl = TRUE)
  if (!any(hits)) {
    return(character(0))
  }
  vals <- sub(pat, "\\1", lines[hits], perl = TRUE)

  valid <- vapply(vals, robots_is_http_url, logical(1L), USE.NAMES = FALSE)
  if (!all(valid)) {
    # As text of the server's, which goes to the terminal.
    shown <- vapply(vals[!valid], hide_login, "", USE.NAMES = FALSE)
    from_caller(rlang::warn(
      sprintf(
        paste(
          "Skipped %d Sitemap: directive(s) in robots.txt that are not usable",
          "absolute http(s) URLs: %s"
        ),
        sum(!valid),
        toString(shown_value(escape_controls(shown)))
      ),
      class = "sitemapr_robots_bad_directive"
    ))
  }

  good <- vals[valid]
  if (length(good) == 0L) {
    return(character(0))
  }
  keys <- vapply(
    good,
    function(u) build_fetch_key(parse_url_adapter(u)),
    character(1L),
    USE.NAMES = FALSE
  )
  good[!duplicated(keys)]
}

# Check a caller-supplied robots.txt body (`sitemap_tree(robots_txt = )`): NULL
# (fetch `<origin>/robots.txt` as usual) or a character vector with no NA,
# whose elements are joined as lines. Returns the text, or NULL.
check_robots_txt <- function(robots_txt) {
  if (is.null(robots_txt)) {
    return(NULL)
  }
  if (!is.character(robots_txt) || anyNA(robots_txt)) {
    rlang::abort(
      "`robots_txt` must be NULL or a character vector of robots.txt text.",
      class = "sitemapr_bad_input"
    )
  }
  # Declared-latin1 text converts; a line that is not readable would be NA from
  # split_lines() and its directive silently lost.
  robots_txt <- check_readable(robots_txt, "robots_txt")
  # A leading byte-order mark is not whitespace and would hide a first-line
  # directive, as it would in a fetched body (text_as_string() strips it).
  sub("^\ufeff", "", paste(robots_txt, collapse = "\n"))
}

# Check `robots_txt` and that it fits the call: it replaces robots discovery,
# so it needs `from = "root"` and `use_robots = TRUE`. Returns the checked
# text, or NULL. Shared by sitemap_tree() and audit_sitemap().
check_robots_txt_call <- function(robots_txt, from, use_robots) {
  robots_txt <- check_robots_txt(robots_txt)
  if (
    !is.null(robots_txt) && !(identical(from, "root") && isTRUE(use_robots))
  ) {
    rlang::abort(
      "`robots_txt` needs `from = \"root\"` and `use_robots = TRUE`.",
      class = "sitemapr_bad_input"
    )
  }
  robots_txt
}

# parse_robots_sitemaps(), noting on `evidence` that it left out a line: one
# that is not a usable URL names a sitemap nobody reads.
robots_declared <- function(text, evidence) {
  withCallingHandlers(
    parse_robots_sitemaps(text),
    sitemapr_robots_bad_directive = function(w) {
      evidence$robots <- c(evidence$robots, "skipped")
    }
  )
}

# The fetch record of a robots.txt, or the condition that ended its fetch.
robots_record <- function(url, limits, ...) {
  limits$max_redirects <- min(limits$max_redirects, robots_max_redirects)
  try_discovery_fetch(url, limits = limits, ...)
}

# The word for a robots.txt that gave no text (discovery_evidence()).
robots_no_text <- function(rec) {
  gone <- !inherits(rec, "condition") && rec$status %in% c(404L, 410L)
  if (gone) "absent" else "failed"
}

# Fetch and harvest `Sitemap:` URLs from an origin's robots.txt. Fetch failures
# are swallowed gracefully (an SSRF block, transport failure, or non-2xx status
# yields no URLs, never an error), mirroring discovery's candidate handling — a
# missing or unreachable robots.txt simply contributes nothing. Returns an
# ordered, deduplicated character vector of sitemap URLs (possibly empty).
# `robots_txt`, already checked by check_robots_txt(), replaces the fetch. A
# fetched file's URLs carry the file's final URL as `attr(, "robots_url")`. What
# became of the file goes on the environment `evidence`: `robots`, a word
# (discovery_evidence()), and `robots_read`, the answer (R/robots-login.R).
discover_robots_sitemaps <- function(
  origin,
  user_agent = default_user_agent(),
  net_limits = fetch_limits(),
  policy = request_policy(),
  throttle_state = NULL,
  robots_txt = NULL,
  evidence = NULL
) {
  if (is.null(evidence)) {
    evidence <- new.env(parent = emptyenv())
  }
  note <- function(outcome) evidence$robots <- outcome
  # Supplied text stands in for the fetched file: no request is made, and the
  # declared URLs then go through the same candidate fetch as discovery's.
  if (!is.null(robots_txt)) {
    note("read")
    return(robots_declared(robots_txt, evidence))
  }
  url <- robots_txt_url(origin)
  rec <- robots_record(
    url,
    user_agent = user_agent,
    limits = net_limits,
    policy = policy,
    throttle_state = throttle_state
  )
  answered <- function(text = NULL) {
    evidence$robots_read <- discovery_robots_read(
      rec,
      url,
      origin,
      policy,
      text
    )
  }
  if (inherits(rec, "condition") || !is.na(rec$error_class)) {
    answered()
    note(robots_no_text(rec))
    log_refused_robots(policy, url, rec)
    return(character(0))
  }
  robots_url <- as.character(rec$final_url)
  cut <- isTRUE(rec$status == 206L)
  note(if (cut) "cut" else "read")
  if (cut) {
    evidence$discovery <- "partial"
  }
  body <- attr(rec, "body")
  # Best-effort decode: a binary or otherwise undecodable body carries no
  # recoverable directive, so it degrades to "none found" like every other
  # failure in this function rather than aborting the caller's tree walk.
  text <- if (length(body) == 0L) "" else decode_text_or_null(body)
  answered(text)
  if (is.null(text)) {
    note("failed")
    return(character(0))
  }
  urls <- robots_declared(text, evidence)
  if (length(urls) > 0L) {
    attr(urls, "robots_url") <- robots_url
  }
  urls
}
