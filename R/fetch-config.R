# Shared limit-constructor input validation (fetch_limits / index_limits /
# discovery_limits). One classed condition covers all three so a caller can
# catch a single class.

# Raise the shared invalid-limits abort, mirroring request_policy_reject(). One
# classed condition (`sitemapr_invalid_limits`) covers every limit constructor.
# `allow_inf` tailors the message for the aggregate budgets that accept a
# positive-infinite ceiling.
limits_reject <- function(name, allow_inf) {
  suffix <- if (isTRUE(allow_inf)) " (or Inf)" else ""
  rlang::abort(
    sprintf("`%s` must be a single non-negative number%s.", name, suffix),
    class = "sitemapr_invalid_limits"
  )
}

# Validate one numeric limit and return it unchanged. A limit is a single
# non-negative number, finite unless `allow_inf` permits a positive-infinite
# budget (the traversal-wide index budgets). Factored to one flat guarded helper
# so each constructor's complexity stays low (mirrors request_retry_check_*).
check_limit <- function(value, name, allow_inf = FALSE) {
  if (!is.numeric(value) || length(value) != 1L) {
    limits_reject(name, allow_inf)
  }
  finite_ok <- isTRUE(allow_inf) || is.finite(value)
  if (is.na(value) || value < 0 || !finite_ok) {
    limits_reject(name, allow_inf)
  }
  invisible(value)
}

# A limit that is kept as an integer.
count_limit <- function(value, name) {
  check_limit(value, name)
  if (value > .Machine$integer.max) {
    rlang::abort(
      sprintf("`%s` must be below 2^31.", name),
      class = "sitemapr_invalid_limits"
    )
  }
  as.integer(value)
}

# The limits a call was given as `arg`, checked before its first source: later,
# a bad one would look like a source that can't be fetched (#104). They have the
# fields of their constructor, which checks each of them again.
check_limits_arg <- function(value, arg, constructor) {
  fields <- names(formals(constructor))
  if (!is.list(value) || !all(fields %in% names(value))) {
    rlang::abort(
      sprintf(
        "`%s` must be a list with %s.",
        arg,
        toString(sprintf("`%s`", fields))
      ),
      class = "sitemapr_invalid_limits"
    )
  }
  do.call(constructor, value[fields])
}

#' Default limits for a bounded HTTP fetch
#'
#' Returns the configurable network limits the fetch engine applies to each
#' fetch. Each limit resolves from the matching argument, falling back to a
#' `getOption("sitemapr.*")` value, then to the ADR-003 default. No limit is a
#' non-overridable hard cap: a caller may raise any of them by passing an
#' argument or setting the option.
#'
#' Defaults (ADR-003 §3): timeout 30 s, max redirects 20, per-resource safety
#' ceiling 500 MB. The 50 MB sitemap-protocol size limit is NOT enforced
#' here — it is a non-fatal validation finding (`PROTOCOL_SIZE_EXCEEDED`); the
#' fetch layer only records body size and guards memory with the ceiling.
#'
#' @param timeout Seconds allowed for the whole redirect chain of one fetch,
#'   every hop included, as curl's `--max-time` (ADR-013 §4); it also bounds
#'   each connection attempt. It is rounded up to a whole number of at least 1
#'   second. Under a [request_retry()] policy a retry starts only while at
#'   least a second of it is left; a retried first hop gets only what is left,
#'   but a retried redirect hop's attempt is bounded by ssrfr's clock for the
#'   chain, which does not count the failed attempts or the waits.
#' @param max_redirects Maximum number of redirects to follow (integer). The
#'   default of 20 is where browsers give up. Google follows 10, so a check
#'   reports an error above that, also for a URL that was reached. A robots.txt
#'   file gets 5 at most (RFC 9309).
#' @param max_bytes Per-resource safety ceiling in bytes: the hard cap on the
#'   body read into memory. Exceeding it discards the body and raises a
#'   `sitemapr_body_ceiling` condition. Default 500 MB.
#' @return A named list of limits with coerced types.
#' @seealso [index_limits()] and [discovery_limits()] for the other bound
#'   constructors, and [read_sitemap()] which accepts `limits`.
#' @export
#' @examples
#' fetch_limits()
#' fetch_limits(timeout = 10, max_redirects = 3, max_bytes = 1024^2)
fetch_limits <- function(
  timeout = getOption("sitemapr.timeout", 30),
  max_redirects = getOption(
    "sitemapr.max_redirects",
    20L
  ),
  max_bytes = getOption(
    "sitemapr.max_bytes",
    500L * 1024L^2
  )
) {
  check_limit(timeout, "timeout")
  check_limit(max_bytes, "max_bytes")
  list(
    timeout = as.numeric(timeout),
    max_redirects = count_limit(max_redirects, "max_redirects"),
    max_bytes = floor(as.numeric(max_bytes))
  )
}

# How many redirects Google's crawlers follow for a page or a sitemap ("up to 10
# redirect hops"): more than that is an error, whether or not we got there
# (#81).
# See "How HTTP status codes, and network and DNS errors affect Google Search":
# developers.google.com/search/docs/crawling-indexing/http-network-errors
crawler_max_redirects <- 10L

# How many a robots.txt gets at most, whatever the limit of the call: crawlers
# "SHOULD follow at least five consecutive redirects" (RFC 9309 section
# 2.3.1.2).
robots_max_redirects <- 5L

# Why a chain of redirects was not followed to its end: `limit` is the
# `max_redirects` it exceeded, `urls` are the addresses it went through. Under a
# limit below Google's, nobody knows whether Google would get there.
redirect_limit_reason <- function(limit, urls = character()) {
  sprintf(
    "it redirects more than %d time%s%s (%s)",
    limit,
    if (limit == 1L) "" else "s",
    if (anyDuplicated(urls) > 0L) ", in a loop" else "",
    if (limit < crawler_max_redirects) {
      "the `max_redirects` of this call"
    } else {
      sprintf("Google follows %d at most", crawler_max_redirects)
    }
  )
}

# What is wrong with a URL that was reached after more redirects than Google
# follows.
redirect_chain_reason <- function(n) {
  sprintf(
    "is reached after %d redirects; Google follows %d at most",
    n,
    crawler_max_redirects
  )
}

#' Build the default User-Agent string
#'
#' Assembles `sitemapr/<version> (+<contact-url>)` at runtime. `<version>`
#' comes from the installed package version and `<contact-url>` from the
#' package `URL` field (its GitLab repository entry, else its first entry), so
#' no contact URL literal appears in package source (ADR-003 §5). Callers may
#' override the UA via a `user_agent` argument to the public entrypoints; this
#' function supplies the value used when they do not.
#'
#' If the `URL` field is unavailable (`NA`, missing or empty), the
#' `(+<contact-url>)` suffix is omitted and the bare `sitemapr/<version>` string
#' is returned.
#'
#' @return A length-1 character User-Agent string.
#' @keywords internal
#' @noRd
default_user_agent <- function() {
  version <- as.character(utils::packageVersion("sitemapr"))
  url <- utils::packageDescription("sitemapr")$URL

  # The URL field lists several URLs (comma/whitespace separated). The contact
  # URL is the GitLab repository, so a site operator lands on the README and
  # the issue tracker. The fleet standard puts the documentation site first in
  # `URL:`, so the repository is picked by host, not by position; the first
  # entry is the fallback.
  urls <- if (is.null(url) || is.na(url)) character() else trim_space(url)
  urls <- unlist(strsplit(urls, "[,[:space:]]+"))
  urls <- urls[nzchar(urls)]
  if (!length(urls)) {
    return(sprintf("sitemapr/%s", version))
  }
  repo <- urls[startsWith(urls, "https://gitlab.com/")]
  contact <- if (length(repo)) repo[[1L]] else urls[[1L]]
  sprintf("sitemapr/%s (+%s)", version, contact)
}

#' Construct a one-row source-metadata record for a fetch
#'
#' Builds the fetch metadata record attached to each source. Every argument
#' defaults to `NA` (or an empty list for the list-columns) so the fetch engine
#' can construct the record incrementally as a request progresses. The
#' downstream-populated fields (`root`, `namespaces`, `profile_id`) come from
#' the parse/schema slices and default to empty here by design.
#'
#' Column order and types are part of the fetch-metadata contract
#' (`docs/findings-contract.md`, PRD §2): 13 columns, `redirect_chain` and
#' `namespaces` are list-columns holding variable-length vectors.
#'
#' @param requested_url,final_url,content_type,charset Character scalars
#'   (default `NA`).
#' @param error_class,format,root,profile_id Character scalars (default `NA`);
#'   `root`, `namespaces`, and `profile_id` are populated by downstream slices.
#' @param status,bytes Integer scalars (default `NA`).
#' @param timing Numeric elapsed seconds (default `NA`).
#' @param redirect_chain,namespaces List-columns of variable-length vectors
#'   (default empty list).
#' @return A one-row data.frame with the 13 contract columns.
#' @keywords internal
#' @noRd
source_metadata <- function(
  requested_url = NA_character_,
  final_url = NA_character_,
  status = NA_integer_,
  redirect_chain = list(),
  content_type = NA_character_,
  charset = NA_character_,
  bytes = NA_integer_,
  timing = NA_real_,
  error_class = NA_character_,
  format = NA_character_,
  root = NA_character_,
  namespaces = list(),
  profile_id = NA_character_
) {
  data.frame(
    requested_url = as.character(requested_url),
    final_url = as.character(final_url),
    status = as.integer(status),
    redirect_chain = I(list(redirect_chain)),
    content_type = as.character(content_type),
    charset = as.character(charset),
    bytes = as.integer(bytes),
    timing = as.numeric(timing),
    error_class = as.character(error_class),
    format = as.character(format),
    root = as.character(root),
    namespaces = I(list(namespaces)),
    profile_id = as.character(profile_id),
    stringsAsFactors = FALSE
  )
}
