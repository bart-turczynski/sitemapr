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

# The addresses of the `Sitemap:` lines in robots.txt text, in order and each
# once, by full-URL identity. A line is matched case-insensitively, also with
# the `site-map` misspelling, and its value ends at a `#`, which starts a
# comment (RFC 9309 §2.2). A value that is no absolute http(s) URL with a host
# is skipped with a warning (never an error), so a single malformed line cannot
# fail discovery. All addresses are parsed in one call: a file can have many
# thousands, and one call for each takes minutes (#151).
parse_robots_sitemaps <- function(text) {
  lines <- split_lines(text)
  cut <- sub("#.*$", "", lines, perl = TRUE)
  pat <- "(?i)^\\s*site-?map\\s*:\\s*(\\S.*?)\\s*$"
  hits <- grepl(pat, cut, perl = TRUE)
  if (!any(hits)) {
    return(character(0))
  }
  vals <- sub(pat, "\\1", cut[hits], perl = TRUE)
  first <- !duplicated(vals)
  vals <- vals[first]
  parsed <- parse_url_adapter(vals)
  usable <- grepl("^https?://", vals, ignore.case = TRUE) &
    url_parse_usable(parsed$parse_status) &
    !is.na(parsed$host) &
    nzchar(parsed$host) &
    # As create_source_records() has it: an audit reads the address again.
    !vapply(vals, scheme_mistyped, logical(1L), USE.NAMES = FALSE)
  if (!all(usable)) {
    # With the comment, as a "#" can be part of a password (hide_login()).
    whole <- sub(pat, "\\1", lines[hits], perl = TRUE)[first]
    warn_bad_directives(whole[!usable])
  }
  good <- vals[usable]
  if (length(good) == 0L) {
    return(character(0))
  }
  good[!duplicated(build_fetch_key(parsed[usable, , drop = FALSE]))]
}

# Name the first few of the `Sitemap:` values that cannot be used. They are text
# of the server's, which goes to the terminal.
warn_bad_directives <- function(vals) {
  shown <- utils::head(vals, 5L)
  shown <- vapply(shown, hide_login, "", USE.NAMES = FALSE)
  more <- length(vals) - length(shown)
  from_caller(warn(
    paste0(
      sprintf(
        paste(
          "Skipped %d Sitemap: directive(s) in robots.txt that are not usable",
          "absolute http(s) URLs: %s"
        ),
        length(vals),
        toString(shown_value(escape_controls(shown)))
      ),
      if (more > 0L) sprintf(" and %d more", more)
    ),
    class = "sitemapr_robots_bad_directive"
  ))
}

# Check a caller-supplied robots.txt body (`discover_sitemaps(robots_txt = )`):
# NULL (fetch `<origin>/robots.txt` as usual) or a character vector with no NA,
# whose elements are joined as lines. Returns the text, or NULL.
check_robots_txt <- function(robots_txt) {
  if (is.null(robots_txt)) {
    return(NULL)
  }
  if (!is.character(robots_txt) || anyNA(robots_txt)) {
    abort(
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

# Check the settings of a search from the root of a site, and that they fit the
# call. `robots_txt` replaces robots discovery, so it needs `from = "root"` and
# `use_robots = TRUE`. Returns the checked text, or NULL. Shared by
# discover_sitemaps() and audit_sitemap().
check_root_call <- function(robots_txt, from, use_robots, use_known_paths) {
  check_switch(use_robots, "use_robots")
  check_switch(use_known_paths, "use_known_paths")
  if (!identical(from, "root")) {
    refuse_unused_any(
      "`from = \"root\"`",
      use_robots = !use_robots,
      use_known_paths = !use_known_paths
    )
  }
  robots_txt <- check_robots_txt(robots_txt)
  if (
    !is.null(robots_txt) && !(identical(from, "root") && isTRUE(use_robots))
  ) {
    abort(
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
# (discovery_evidence()), `robots_read`, the answer (R/robots-login.R),
# `answered`, whether there was one, and `origin`, where the site answered.
# `scheme_inferred` is whether the caller named a bare host, which may answer
# over http alone.
discover_robots_sitemaps <- function(
  origin,
  user_agent = default_user_agent(),
  net_limits = fetch_limits(),
  policy = request_policy(),
  throttle_state = NULL,
  robots_txt = NULL,
  evidence = new.env(parent = emptyenv()),
  scheme_inferred = FALSE
) {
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
    throttle_state = throttle_state,
    scheme_inferred = scheme_inferred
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
  first <- first_answered(rec)
  evidence$origin <- answered_origin(origin, first)
  evidence$answered <- !is.null(first)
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
