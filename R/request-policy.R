# What a caller sets for the requests of a call: request_policy() with its
# headers, credentials, retries and throttle, how each setting is checked, and
# the waits that retries and the throttle ask for. R/fetch.R applies them.

# ---- request policy (fetch-boundary extension seam) --------------------------

#' Construct a request-policy for the fetch boundary
#'
#' A request-policy customizes the requests sitemapr makes for one call: root,
#' redirect, discovery, robots, index-child and inspected-page requests. It
#' carries custom HTTP headers, authentication, retry, throttling, the
#' concurrency cap and the safety settings. The defaults change nothing: no
#' header, no auth, one attempt per hop, no pacing, the `"strict"` safety level
#' and no reopened range.
#'
#' Every request goes through the `ssrfr` guard: the URL of each hop
#' is checked, resolved once and pinned before sitemapr connects, so a policy
#' cannot reach a private address unless `fetch_allow_ranges` lists its range,
#' and never reaches a cloud provider's metadata address. There is no proxy, no
#' TLS option and no request hook.
#'
#' **The robots check follows the policy too.** `check_robots`, and `"robots"`
#' in the `checks` of [audit_sitemap()], ask for robots.txt through the
#' `robotstxtr` package. These requests use the `safety_level`, the
#' `fetch_allow_ranges` and the User-Agent of the call. They do not use `auth`,
#' `headers`, `carry`, `retry`, `throttle` or the limits in [fetch_limits()].
#' The check asks every site that a sitemap lists, however many there are.
#'
#' @section Requests that are refused:
#' A refused request says nothing about the sitemap. It is reported as refused,
#' and not as a sitemap that is missing or invalid:
#'
#' * a sitemap: the finding `FETCH_SSRF_BLOCKED`, and in a tree the reason
#'   `"blocked"`. The functions that take a single source, such as
#'   [read_sitemap()], stop with an error of class `sitemapr_ssrf_blocked`
#'   instead;
#' * a robots.txt that is read to find sitemaps: a row of [sitemap_problems()],
#'   as the sitemaps it names stay unknown;
#' * an inspected page: the finding `PAGE_SSRF_BLOCKED`;
#' * a robots.txt that the robots check asks for: the finding
#'   `ROBOTS_INDETERMINATE`, which says "refused".
#'
#' A code says why, such as `"private"` or `"loopback"` for an internal address,
#' `"cloud-metadata"`, `"downgrade"` for a redirect from `https` to `http`, or
#' `"userinfo"` for a login in the URL.
#' `ssrfr::ssrf_vocabulary("reason_codes")` lists them all. A finding has the
#' code as `reason_code` in its `evidence`, and its `remediation_hint` says what
#' you can do. [discover_sitemaps()], [audit_tree()] and [sitemap_problems()]
#' have a column `reason_code`, [probe_url()] a field of that name, and the
#' error a field `reason`.
#'
#' The message also names the host that was refused, which after a redirect is
#' not the one you typed, and its address, so you can see what to list in
#' `fetch_allow_ranges`. A finding of the robots check names the host only: call
#' [probe_url()] on that robots.txt with the same policy to see the address.
#'
#' `"parse"` and `"malformed-address"` are for an address that cannot be read.
#' That is reported as a failed request, with the code.
#'
#' If you run sitemapr as a service that checks URLs for other people:
#'
#' * Accept only input that starts with `http://` or `https://`. Anything else
#'   is read as a file on your server.
#' * Do not let them set `fetch_allow_ranges`, `auth`, `headers` or `carry`.
#' * Leave the robots check out, or limit the number of sites first.
#' * Do not show them why a request was refused. A code such as `"private"`, the
#'   host or its address tells a stranger what is on your network. Answer with
#'   one fixed sentence, the same for a refused request as for one that failed,
#'   and do not pass on the tables or the report.
#'
#' @section Where headers and credentials go:
#' **What you add goes to the site you named.** `auth` and `headers` are sent to
#' the origin (scheme, host and port) of the URL you passed. Any other origin
#' gets only the headers you name in `carry`, and never your credentials:
#' `auth` and the `Authorization`, `Proxy-Authorization` and `Cookie` headers.
#' A same-host move from `http` to `https`, or to another port, counts as
#' another origin. This holds for everything the call leads to: a redirect, a
#' child of a sitemap index, a robots.txt `Sitemap:` URL, the `http` retry of a
#' URL given without a scheme, and a page fetched for page inspection
#' (`inspect_pages = TRUE`). The origin is the URL you passed, not where its
#' redirects end. Of several URLs, each is the site you named for what it leads
#' to, and a page needs to share the origin of one whose sitemap, or a sitemap
#' below that index, lists the page.
#'
#' Once a redirect chain has left the first origin, the rest of the chain goes
#' without, even when it returns: a login flow that bounces through
#' another origin loses its auth. A `401` or `407` response at the end of such a
#' chain says so in its `sitemapr_http_error`.
#'
#' The result says which headers were held back, by name and site:
#' [sitemap_problems()] of a read, an audit or a tree, and the `problems` of a
#' [probe_url()], have a row for each, and validation and audits have a
#' `FETCH_HEADER_HELD_BACK` finding. The error or warning about the status of a
#' request that went without one names it too. Credentials are held back without
#' being listed, as `carry` cannot send them.
#'
#' **The robots check asks as a crawler does**, without any of your headers and
#' credentials, since a crawler has none. Its answer is the result, with one
#' exception: when the site answers `401` or `403`, and an audit with
#' `from = "root"` has read that robots.txt with what you added, the check uses
#' that text. Where sitemapr's own requests to a site carry something of yours,
#' the finding `ROBOTS_HEADER_HELD_BACK` names it, and says when the two got a
#' different answer. For a site behind a login, use
#' [audit_sitemap()] with the site, `from = "root"` and `checks = "robots"`: it
#' reads robots.txt both ways. This takes care of a `401` or `403` only. If
#' strangers get a login page instead, also after a redirect, the check finds no
#' rules in it and reports no URL as disallowed. Then download robots.txt while
#' you are logged in and pass its text as `robots_txt`. A redirect that ends at
#' another robots.txt counts: the check applies the rules there.
#'
#' A crawler follows a redirect from `https` to `http`. Under
#' `safety_level = "strict"` such a robots.txt is refused, so the check cannot
#' tell what is allowed there.
#'
#' **A file names no site**, so what you add can only be meant for what the file
#' lists: every site listed in a file receives all of it, credentials included.
#' These are the sitemaps that a local sitemap index lists, and with
#' `inspect_pages = TRUE` the pages that a local sitemap or a local `.tar.gz`
#' archive lists. Use a policy with credentials or secret headers only with a
#' file you trust. Each address in the file is then the site you named for what
#' it leads to: its redirects, and the sitemaps and pages that an online index
#' there lists, follow the rule above. A sitemap that several of
#' these addresses lead to is read once for each site that you are taken to have
#' named, as each of these requests can carry something else.
#'
#' @section Printing a policy:
#' `print()`, `format()` and `as.character()`, and so `paste()` and `message()`,
#' show what is set, and `<hidden>` for a user name, a password, a token and the
#' value of each header. Everything else can show them, such as `str()`,
#' `dput()`, `$`, `[`, `unclass()`, a data frame with the policy in a cell, and
#' a file that you save it to.
#'
#' @param headers Optional named list or named character vector of HTTP
#'   headers to send. A `User-Agent` here replaces the `user_agent` argument.
#'   Names must be HTTP tokens, and values must not be `NA` or contain a CR or
#'   LF; a value with several elements is sent joined by commas. Fields the
#'   transport owns (`Host`, `Connection`, `Content-Length`,
#'   `Accept-Encoding`, `Transfer-Encoding` and the like) and cloud
#'   metadata-service request markers (such as `Metadata-Flavor`) are
#'   refused, as is a `User-Agent` that is empty, holds a control character,
#'   or starts or ends with whitespace. Each is an error when the policy is
#'   built.
#' @param auth Optional authentication object from [request_auth_basic()] or
#'   [request_auth_bearer()], sent as an `Authorization` header.
#' @param carry Names of fields in `headers` that carry no credential, which
#'   other origins may get too: after a redirect, as a sitemap that an index or
#'   a robots.txt lists, or as an inspected page. Every other header is held
#'   back there. `Authorization`, `Proxy-Authorization` and `Cookie` can never
#'   be named, nor can `User-Agent`, which every request sends anyway. A server
#'   can answer a request without such a header in another way. So a sitemap of
#'   your site that another site leads to as well is read twice, once with and
#'   once without it.
#' @param throttle Optional [request_throttle()] object enabling host-aware
#'   request pacing. `NULL` (the default) means no pacing. When set, requests
#'   are keyed by canonical host:port, so different origins pace independently
#'   and a redirect onto another host pays that host's pace, not the origin's.
#' @param retry Optional [request_retry()] object enabling bounded retry with
#'   exponential backoff. `NULL` (the default) means a single attempt per hop.
#'   When set, only TRANSIENT failures retry: the retryable HTTP status set
#'   (default `429, 500, 502, 503, 504`) and, when `retry_on_failure = TRUE`,
#'   transient transport errors. Each retry prepares the hop again, so its
#'   name is resolved and checked again, and it never consumes the redirect
#'   budget. Refused URLs and resource-ceiling failures are never retried. A
#'   `Retry-After` header in seconds is followed, up to the maximum backoff. One
#'   with a date (RFC 9110 §10.2.3) is not.
#' @param max_active How many of the sitemaps that an index lists may be fetched
#'   at once, at most 100: a higher value counts as 100. `NULL`, the default,
#'   and `1` fetch one at a time. The result is the same whatever the value,
#'   as long as the servers answer a repeated request the same way
#'   and keep up: one that gets too many requests at once may answer some too
#'   late or turn them down. `throttle` still spaces the requests to one host,
#'   so with it a value above 1 helps only when the sitemaps are on several
#'   hosts.
#'
#'   Sitemaps are fetched ahead of their turn, up to four times `max_active`,
#'   and are kept in memory until then. When a limit in [index_limits()] stops
#'   the reading, some have been fetched for nothing, and a sitemap that another
#'   one redirects to can be requested twice. Each fetch needs about four open
#'   files, so a high value can reach the limit of the R process (`ulimit -n`).
#' @param safety_level A single string: what a fetch may do on the network.
#'   `"strict"`, the default, refuses an `https` to `http` redirect and every
#'   address the guard refuses. `"crawler"` fetches as a public crawler does:
#'   it follows an `https` to `http` redirect as an ordinary hop within the
#'   redirect budget, and still refuses every address the guard refuses. The
#'   `http` hop is another origin, so it carries no credentials. Any other
#'   value is an error when the policy is built. This has nothing to do with
#'   `mode = "strict"` of [validate_sitemap()], which is about how a sitemap is
#'   judged.
#' @param fetch_allow_ranges A character vector of CIDR ranges, such as
#'   `"10.0.0.0/8"` or `"fd00::/8"`, whose addresses are fetched although the
#'   guard would refuse them, at either safety level: for example to read the
#'   sitemaps of a staging host on a private network. Defaults to
#'   `character()`, which reopens nothing.
#'
#'   A listed range is open to every request the call leads to, not only to
#'   yours. Any site that a sitemap lists or redirects to can send sitemapr to
#'   any path and port on an address in the range, and so can the robots.txt of
#'   each listed site with the robots check. Such a request is a `GET` and
#'   carries nothing you added, except the headers in `carry`. Parts of the
#'   answer can get into the result, such as the rule of a robots.txt that
#'   disallows a URL. So list the
#'   smallest range that works, such as `"10.20.0.7/32"` for one host. For a
#'   server on your own machine, list `c("127.0.0.0/8", "::1/128")`, as
#'   `localhost` usually has both addresses.
#'
#'   Each entry is an address and a prefix length with no host bits set. The
#'   metadata addresses and host names of cloud providers are never reopened,
#'   and an entry naming exactly one of them (such as `"169.254.169.254/32"`) is
#'   an error, as is `NA`, an empty string or any other entry the guard cannot
#'   read.
#' @return An object of class `sitemapr_request_policy`.
#' @examples
#' # (1) A custom header (e.g. to satisfy a staging gateway).
#' request_policy(headers = list("X-Env" = "staging"))
#'
#' # (2) A header that other origins may get too, such as a CDN that serves
#' # the sitemaps of an index.
#' request_policy(headers = list("X-Env" = "staging"), carry = "X-Env")
#'
#' # (3) Basic and bearer authentication.
#' request_policy(auth = request_auth_basic("user", "secret"))
#' request_policy(auth = request_auth_bearer("a-token"))
#'
#' # (4) Polite pacing and retry.
#' request_policy(
#'   throttle = request_throttle(min_interval = 1),
#'   retry = request_retry(max_tries = 3L)
#' )
#'
#' # (5) Follow https -> http redirects as a crawler does, and reach one
#' # internal range.
#' request_policy(safety_level = "crawler")
#' request_policy(fetch_allow_ranges = "10.20.0.0/16")
#'
#' # (6) Reach a server on this machine.
#' request_policy(fetch_allow_ranges = c("127.0.0.0/8", "::1/128"))
#' @family request-policy
#' @export
request_policy <- function(
  headers = NULL,
  auth = NULL,
  retry = NULL,
  throttle = NULL,
  max_active = NULL,
  carry = character(),
  safety_level = "strict",
  fetch_allow_ranges = character()
) {
  request_policy_check_auth(auth)
  headers <- request_policy_check_headers(headers)
  structure(
    list(
      headers = headers,
      auth = auth,
      carry = request_policy_check_carry(carry, headers),
      retry = request_policy_check_retry(retry),
      throttle = request_policy_check_throttle(throttle),
      max_active = policy_check_max_active(max_active),
      safety_level = request_policy_check_safety_level(safety_level),
      fetch_allow_ranges = request_policy_check_fetch_allow_ranges(
        fetch_allow_ranges
      )
    ),
    class = "sitemapr_request_policy"
  )
}

# Raise the shared invalid-policy abort. Factored out so each field validator
# stays a single small guarded block (keeps the constructor's complexity low).
request_policy_reject <- function(message) {
  abort(message, class = "sitemapr_invalid_request_policy")
}

# Header fields the transport owns: ssrfr refuses them in a request plan
# (`ssrf_prepare_hop()`), so the policy refuses them when it is built.
# `User-Agent` is not here: it becomes ssrfr's `user_agent`.
transport_owned_headers <- c(
  "host",
  "connection",
  "proxy-connection",
  "keep-alive",
  "transfer-encoding",
  "te",
  "trailer",
  "upgrade",
  "content-length",
  "accept-encoding",
  "expect"
)

# RFC 9110 §5.6.2 token: the syntax ssrfr requires of a field name.
http_token_re <- "^[!#$%&'*+.^_`|~0-9A-Za-z-]+$"

# Check `headers` by the rules ssrfr applies to a request plan
# (`ssrf_prepare_hop()`, ssrfr R/request.R), so a bad field is an error when
# the policy is built rather than an unreachable source later. Values are
# coerced to character; a value with several elements is sent joined by commas
# (as httr2 sent it), and an empty one is not sent. A `User-Agent` must also
# pass ssrfr's `user_agent` rule, since it becomes the policy's `user_agent`.
request_policy_check_headers <- function(headers) {
  if (is.null(headers)) {
    return(NULL)
  }
  headers <- as.list(headers)
  if (length(headers) == 0L) {
    return(NULL)
  }
  nms <- names(headers)
  if (!is.null(nms)) {
    nms <- readable_text(nms)
  }
  if (is.null(nms) || anyNA(nms) || !all(nzchar(nms))) {
    request_policy_reject(paste(
      "`headers` must be a named list or character vector of header values,",
      "and the names valid UTF-8 text."
    ))
  }
  headers <- lapply(headers, function(x) readable_text(as.character(x)))
  names(headers) <- nms
  for (i in seq_along(headers)) {
    request_policy_check_header(nms[[i]], headers[[i]], i)
  }
  headers
}

# An error repeats no name but one from our own lists: a name that the caller
# gave can be an address with a login. So it says which field it is about.
request_policy_check_header <- function(name, value, position) {
  lower <- ascii_lower(name)
  if (!grepl(http_token_re, name)) {
    request_policy_reject(sprintf(
      paste(
        "The name of field %d of `headers` is not a valid HTTP field name",
        "(RFC 9110 \u00a75.1)."
      ),
      position
    ))
  }
  if (lower %in% transport_owned_headers) {
    request_policy_reject(sprintf(
      "`headers` may not set `%s`: the transport owns that field.",
      name
    ))
  }
  if (anyNA(value) || any(grepl("[\r\n]", value))) {
    request_policy_reject(sprintf(
      paste(
        "Field %d of `headers` has an NA value, one with a CR or LF, or one",
        "that is not valid UTF-8 text."
      ),
      position
    ))
  }
  if (lower %in% ascii_lower(fetch_metadata_headers())) {
    request_policy_reject(sprintf(
      "`headers` may not set `%s`: it is a cloud metadata-service marker.",
      name
    ))
  }
  if (identical(lower, "user-agent")) {
    request_policy_check_user_agent(value)
  }
  invisible()
}

# The metadata-service request markers ssrfr refuses in a request plan.
fetch_metadata_headers <- function() {
  ssrfr::ssrf_vocabulary("metadata_headers")$header
}

# ssrfr's `user_agent` rule: one non-empty value of visible characters, spaces
# and tabs, with no whitespace at either end.
user_agent_ok <- function(value) {
  if (!is.character(value) || length(value) != 1L) {
    return(FALSE)
  }
  value <- readable_text(value)
  if (is.na(value)) {
    return(FALSE)
  }
  bytes <- as.integer(charToRaw(enc2utf8(value)))
  n <- length(bytes)
  n > 0L &&
    all(bytes == 0x09L | (bytes >= 0x20L & bytes != 0x7FL)) &&
    !any(bytes[c(1L, n)] %in% c(0x09L, 0x20L))
}

# A public entry point's `user_agent` or `page_user_agent`, checked up front
# by the same rule, so ssrfr never refuses it mid-run, where a batch or a
# discovery step would read the refusal as an unreachable source.
check_user_agent_arg <- function(value, arg) {
  if (!user_agent_ok(value)) {
    abort(
      sprintf(
        paste(
          "`%s` must be one non-empty string of valid UTF-8 text with no",
          "control character and no whitespace at either end."
        ),
        arg
      ),
      class = "sitemapr_bad_input"
    )
  }
  readable_text(value)
}

request_policy_check_user_agent <- function(value) {
  if (!user_agent_ok(value)) {
    request_policy_reject(paste(
      "A `User-Agent` in `headers` must be one non-empty value of valid UTF-8",
      "text with no control character and no whitespace at either end."
    ))
  }
  invisible()
}

# `carry` names fields of `headers` a cross-origin redirect may keep. ssrfr
# refuses the credential fields and a name the plan does not hold; sitemapr
# also refuses `User-Agent`, which leaves the plan for the ssrfr policy.
request_policy_check_carry <- function(carry, headers) {
  if (is.null(carry) || length(carry) == 0L) {
    return(character())
  }
  carry <- if (is.character(carry)) readable_text(carry) else NA
  if (anyNA(carry)) {
    request_policy_reject(
      "`carry` must be a character vector of header names, in valid UTF-8 text."
    )
  }
  lower <- ascii_lower(carry)
  bad <- carry[lower %in% c(credential_headers, "user-agent")]
  if (length(bad)) {
    request_policy_reject(sprintf(
      "`carry` may not name `%s`: it never crosses an origin.",
      bad[[1L]]
    ))
  }
  missing <- carry[!lower %in% ascii_lower(names(headers))]
  if (length(missing)) {
    request_policy_reject(sprintf(
      "`carry` has a name that `headers` does not set: number %d.",
      match(missing[[1L]], carry)
    ))
  }
  unique(carry)
}

request_policy_check_auth <- function(auth) {
  if (is.null(auth)) {
    return(invisible(auth))
  }
  if (!inherits(auth, "sitemapr_request_auth")) {
    request_policy_reject(
      "`auth` must be NULL, request_auth_basic(), or request_auth_bearer()."
    )
  }
  fields <- if (identical(auth$scheme, "bearer")) {
    list(auth$token)
  } else {
    list(auth$username, auth$password)
  }
  ok <- vapply(
    fields,
    function(x) {
      is.character(x) && length(x) == 1L && !is.na(readable_text(x))
    },
    logical(1)
  )
  if (!all(ok) || grepl("[\r\n]", request_auth_value(auth))) {
    request_policy_reject(paste(
      "`auth` credentials must be single strings of valid UTF-8 text with no",
      "CR or LF."
    ))
  }
  invisible(auth)
}

request_policy_check_retry <- function(retry) {
  if (is.null(retry)) {
    return(NULL)
  }
  if (!inherits(retry, "sitemapr_request_retry")) {
    request_policy_reject("`retry` must be NULL or a request_retry() object.")
  }
  rebuild_setting(retry, request_retry)
}

request_policy_check_throttle <- function(throttle) {
  if (is.null(throttle)) {
    return(NULL)
  }
  if (!inherits(throttle, "sitemapr_request_throttle")) {
    request_policy_reject(
      "`throttle` must be NULL or a request_throttle() object."
    )
  }
  rebuild_setting(throttle, request_throttle)
}

# `max_active` is the ADR-008 global worker cap. NULL (default) means
# sequential expansion. When set it must be a single positive whole number; it
# is normalized to an integer so `expand_index()` gets a clean worker cap, which
# it takes as `max_active_limit` at the most.
policy_check_max_active <- function(max_active) {
  if (is.null(max_active)) {
    return(NULL)
  }
  ok <- is.numeric(max_active) &&
    length(max_active) == 1L &&
    isTRUE(max_active >= 1 && max_active <= .Machine$integer.max) &&
    max_active == trunc(max_active)
  if (!ok) {
    request_policy_reject(
      "`max_active` must be NULL or a single positive whole number below 2^31."
    )
  }
  as.integer(max_active)
}

# Resolve a policy's worker cap to the integer `expand_index()` expects. An
# unset (NULL) cap means sequential expansion (`1L`), so the concurrency surface
# is the single funnel through which `policy$max_active` reaches the scheduler
# and every public entry point carrying a policy threads it free (ADR-008 §1).
policy_max_active <- function(policy) {
  m <- policy$max_active
  if (is.null(m)) 1L else m
}

# Fold a public function's top-level `max_active` argument into the policy it
# passes down. A `NULL` argument (the default) leaves the policy untouched, so
# the concurrency surface stays a single field on the policy while callers who
# have no exported policy constructor can still opt in via the top-level arg. A
# supplied value is validated and overrides any value the policy already
# carries (explicit caller intent wins).
policy_set_max_active <- function(policy, max_active) {
  if (is.null(max_active)) {
    return(policy)
  }
  policy <- check_policy_arg(policy)
  policy$max_active <- policy_check_max_active(max_active)
  policy
}

# The policy a call was given, checked before its first source, as
# check_limits_arg() does.
check_policy_arg <- function(policy) {
  if (!inherits(policy, "sitemapr_request_policy")) {
    request_policy_refuse()
  }
  rebuild_setting(policy, request_policy)
}

# `x` built again from its fields by `constructor`, which checks them: a setting
# can be edited after it was built. The call has the names of the fields and not
# their values, which a traceback would print.
rebuild_setting <- function(x, constructor) {
  fields <- intersect(names(formals(constructor)), names(x))
  values <- list2env(unclass(x)[fields], parent = emptyenv())
  args <- lapply(stats::setNames(nm = fields), as.name)
  do.call(constructor, args, envir = values)
}

#' Basic-authentication credentials for a request-policy
#'
#' @param username,password Credential strings, sent as an
#'   `Authorization: Basic` header.
#' @return A `sitemapr_request_auth` object for `request_policy(auth = )`. It
#'   prints without the user name and the password, but `str()` and `$` show
#'   them.
#' @family request-policy
#' @export
#' @examples
#' request_policy(auth = request_auth_basic("user", "secret"))
request_auth_basic <- function(username, password) {
  structure(
    list(scheme = "basic", username = username, password = password),
    class = "sitemapr_request_auth"
  )
}

#' Bearer-token authentication for a request-policy
#'
#' @param token Bearer token string, sent as an `Authorization: Bearer`
#'   header.
#' @return A `sitemapr_request_auth` object for `request_policy(auth = )`. It
#'   prints without the token, but `str()` and `$` show it.
#' @family request-policy
#' @export
#' @examples
#' request_policy(auth = request_auth_bearer("a-token"))
request_auth_bearer <- function(token) {
  structure(
    list(scheme = "bearer", token = token),
    class = "sitemapr_request_auth"
  )
}

#' Retry-and-backoff settings for a request-policy
#'
#' Configures bounded retry with exponential backoff for a request-policy. Pass
#' the result as `request_policy(retry = )`. Only TRANSIENT failures retry: the
#' retryable HTTP `statuses` set, plus transient transport errors (a refused or
#' timed-out connection, a name that did not resolve) when
#' `retry_on_failure = TRUE`. Deterministic failures (a refused URL, malformed
#' input, resource-ceiling aborts) are never retried. Each retry prepares the
#' hop again, so its name is resolved and checked again.
#'
#' @param max_tries Total attempts per hop (>= 1). `1` means no retry.
#' @param statuses Integer vector of retryable HTTP statuses. Defaults to the
#'   transient set `429, 500, 502, 503, 504`.
#' @param backoff_min,backoff_max Lower/upper bounds (seconds) for the
#'   exponential backoff between attempts. The delay for attempt `i` is
#'   `backoff_min * 2^(i - 1)`, clamped to `backoff_max`. A `Retry-After` header
#'   in seconds goes before that, but is likewise bounded by `backoff_max`. One
#'   with a date is ignored.
#' @param retry_on_failure When `TRUE`, transient transport errors are also
#'   retried. Defaults to `FALSE` (status-driven retry only).
#' @return A `sitemapr_request_retry` object for `request_policy(retry = )`.
#' @family request-policy
#' @export
#' @examples
#' # Up to 4 attempts per hop, retrying the transient status set.
#' request_policy(retry = request_retry(max_tries = 4L))
request_retry <- function(
  max_tries = 3L,
  statuses = c(429L, 500L, 502L, 503L, 504L),
  backoff_min = 1,
  backoff_max = 30,
  retry_on_failure = FALSE
) {
  request_retry_check_tries(max_tries)
  request_retry_check_statuses(statuses)
  if (!rlang::is_bool(retry_on_failure)) {
    request_policy_reject("`retry_on_failure` must be TRUE or FALSE.")
  }
  backoff_min <- request_retry_check_backoff(backoff_min, "backoff_min")
  backoff_max <- request_retry_check_backoff(backoff_max, "backoff_max")
  if (backoff_min > backoff_max) {
    request_policy_reject("`backoff_min` must not be above `backoff_max`.")
  }
  structure(
    list(
      max_tries = as.integer(max_tries)[[1L]],
      statuses = as.integer(statuses),
      backoff_min = backoff_min,
      backoff_max = backoff_max,
      retry_on_failure = retry_on_failure
    ),
    class = "sitemapr_request_retry"
  )
}

request_retry_check_tries <- function(max_tries) {
  ok <- is.numeric(max_tries) &&
    length(max_tries) == 1L &&
    isTRUE(max_tries >= 1 && max_tries <= .Machine$integer.max)
  if (!ok) {
    request_policy_reject(
      "`max_tries` must be a single number >= 1 and below 2^31."
    )
  }
  invisible(max_tries)
}

# Seconds: one finite number of 0 or more.
request_retry_check_backoff <- function(value, name) {
  ok <- is.numeric(value) &&
    is.null(dim(value)) &&
    !is.object(value) &&
    length(value) == 1L &&
    isTRUE(is.finite(value) && value >= 0)
  if (!ok) {
    request_policy_reject(sprintf(
      "`%s` must be a single finite number of seconds, 0 or more.",
      name
    ))
  }
  as.numeric(value)
}

request_retry_check_statuses <- function(statuses) {
  ok <- is.numeric(statuses) &&
    !is.object(statuses) &&
    length(statuses) > 0L &&
    isTRUE(all(statuses %in% 100:599))
  if (!ok) {
    request_policy_reject(
      "`statuses` must be HTTP status codes: whole numbers from 100 to 599."
    )
  }
  invisible(statuses)
}

#' Host-aware request-throttle settings for a request-policy
#'
#' Configures per-host request pacing for a request-policy. Pass the result as
#' `request_policy(throttle = )`. Requests are keyed by canonical host:port, so
#' different origins pace independently and a redirect onto another host pays
#' that host's pace, not the origin's. Supply EITHER a minimum interval between
#' consecutive requests to one host (`min_interval`, seconds) OR a request
#' budget per time window (`requests` per `window` seconds, evenly paced at
#' `window / requests`). The interval runs from the end of one request to the
#' start of the next, so a host that takes a second to answer gets its requests
#' a second further apart. Pacing is shared across every hop of one logical
#' operation (roots, redirects, a robots.txt read for its sitemaps, discovery
#' candidates, index children and inspected pages), so an index traversal's many
#' children pace against one set of host buckets. The requests of the robots
#' check are not paced. `NULL` (the default policy field) means no pacing.
#'
#' @param min_interval Minimum seconds between the end of one request to a host
#'   and the start of the next.
#' @param requests,window A request budget: at most `requests` requests per
#'   `window` seconds to one host, evenly paced (interval `window / requests`).
#'   Both must be supplied together and take precedence over `min_interval`.
#' @return A `sitemapr_request_throttle` for `request_policy(throttle = )`.
#' @examples
#' # At most one request per host every 2 seconds.
#' request_throttle(min_interval = 2)
#'
#' # A budget of 10 requests per 60 seconds per host (evenly paced).
#' request_throttle(requests = 10, window = 60)
#' @family request-policy
#' @export
request_throttle <- function(
  min_interval = NULL,
  requests = NULL,
  window = NULL
) {
  interval <- request_throttle_interval(min_interval, requests, window)
  if (!is.finite(interval)) {
    request_policy_reject("The time between two requests must be finite.")
  }
  structure(
    list(min_interval = interval),
    class = "sitemapr_request_throttle"
  )
}

# Resolve the effective per-host minimum interval (seconds). A request budget
# (`requests` per `window`) wins when supplied; else `min_interval` is used.
# Exactly one form must be given, each value a single positive number.
request_throttle_interval <- function(min_interval, requests, window) {
  if (!is.null(requests) || !is.null(window)) {
    req <- request_throttle_positive(requests, "requests")
    win <- request_throttle_positive(window, "window")
    return(win / req)
  }
  request_throttle_positive(min_interval, "min_interval")
}

request_throttle_positive <- function(value, name) {
  ok <- is.numeric(value) && length(value) == 1L && isTRUE(value > 0)
  if (!ok) {
    request_policy_reject(
      sprintf("`%s` must be a single positive number.", name)
    )
  }
  as.numeric(value)
}

# ---- retry (a consumer re-prepare loop) --------------------------------------

# Exponential backoff for retry attempt `i` (1-based), clamped to the policy's
# [backoff_min, backoff_max] window so a runaway multiplier can never sleep past
# the configured ceiling. Deterministic given `i`, so it is unit-testable.
retry_backoff_seconds <- function(i, backoff_min, backoff_max) {
  # The power is infinite from the 1,025th attempt on, and 0 times that is NaN.
  if (backoff_min == 0) {
    return(0)
  }
  base <- backoff_min * 2^max(0L, as.integer(i) - 1L)
  min(backoff_max, max(backoff_min, base))
}

# Honor a response's `Retry-After`, but BOUND it by `backoff_max` so a hostile
# or misconfigured server cannot force an unbounded sleep. `resp` is an ssrfr
# response, whose header names are lowercase. Returns `NA_real_` when the
# header is absent, negative or non-numeric (e.g. an HTTP-date form), which
# falls back to `retry_backoff_seconds()`, itself bounded.
retry_after_bounded <- function(resp, backoff_max) {
  value <- fetch_response_header(resp, "retry-after")
  if (is.na(value)) {
    return(NA_real_)
  }
  after <- suppressWarnings(as.numeric(value))
  if (is.na(after) || after < 0) {
    return(NA_real_)
  }
  min(after, backoff_max)
}

# The transport causes a retry may repeat: the connection, its deadline and
# the name lookup. A size limit, a pin mismatch, a TLS or protocol failure is
# deterministic for the same server and is not retried.
retry_transient_causes <- c("connect-failed", "timeout", "unresolvable")

# Whether one hop's `result` (an ssrfr response, refusal or failure) is retried
# on attempt `attempt` under `retry`.
retry_wanted <- function(retry, result, attempt) {
  if (is.null(retry) || attempt >= retry$max_tries) {
    return(FALSE)
  }
  if (inherits(result, "ssrfr_response")) {
    return(result$status %in% retry$statuses)
  }
  inherits(result, "ssrfr_failure") &&
    isTRUE(retry$retry_on_failure) &&
    result$cause %in% retry_transient_causes
}

# Seconds to wait before attempt `attempt + 1`: a bounded `Retry-After`, else
# the bounded exponential backoff.
retry_delay <- function(retry, result, attempt) {
  after <- if (inherits(result, "ssrfr_response")) {
    retry_after_bounded(result, retry$backoff_max)
  } else {
    NA_real_
  }
  if (!is.na(after)) {
    return(after)
  }
  retry_backoff_seconds(attempt, retry$backoff_min, retry$backoff_max)
}

# The wait between retry attempts. A function of its own so a test can replace
# it and never sleep.
retry_sleep <- function(seconds) {
  Sys.sleep(seconds)
}

# ---- host-aware request throttling -------------------------------------------

# Build the mutable per-host throttle state for one logical operation, or NULL
# when the policy configures no throttle (the default). The state is an
# environment holding the effective per-host `min_interval`, a host:port ->
# next-allowed-epoch map, and the injectable clock (`now`) and `sleep` seams.
# Production defaults are Sys.time / Sys.sleep; tests supply a virtual clock so
# the suite paces deterministically and never sleeps on the real wall clock.
throttle_state_new <- function(throttle, now = Sys.time, sleep = Sys.sleep) {
  if (is.null(throttle)) {
    return(NULL)
  }
  state <- clock_new(now, sleep)
  state$min_interval <- throttle$min_interval
  state$next_allowed <- list()
  state
}

# A clock that never goes back, from `now`, the machine's, which can be set
# back, and `sleep`. By the machine's, a slot taken before would then lie far
# ahead, or one taken after in the past.
clock_new <- function(now = Sys.time, sleep = Sys.sleep) {
  clock <- new.env(parent = emptyenv())
  clock$now <- now
  clock$sleep <- sleep
  clock$read <- -Inf
  clock$behind <- 0
  clock
}

# The seconds by `clock`. When the machine's was set back, this one stands still
# for that reading and goes on from there.
clock_now <- function(clock) {
  read <- as.numeric(clock$now())
  clock$behind <- clock$behind + max(0, clock$read - read)
  clock$read <- read
  read + clock$behind
}

# Sleep by `clock`, which is then on by `seconds` at least, also when the
# machine's was set back meanwhile, or the sleep was a little short.
clock_sleep <- function(clock, seconds) {
  due <- clock_now(clock) + seconds
  clock$sleep(seconds)
  # Read it first: that changes `behind`.
  now <- clock_now(clock)
  clock$behind <- clock$behind + max(0, due - now)
  invisible()
}

# The throttle bucket key for a URL: its canonical host with an explicit,
# non-default port. Reuses the shared URL parse so the key matches the identity
# key's host/port canonicalization; the scheme's default port (`:80`/`:443`)
# collapses to no port, so `https://h:443/` and `https://h/` share one bucket.
throttle_host_key <- function(url) {
  parsed <- parse_url_adapter(url)
  host <- ascii_lower(as.character(parsed$host)[[1L]])
  scheme <- as.character(parsed$scheme)[[1L]]
  port <- url_port_suffix(scheme, parsed$port[[1L]])
  if (nzchar(port)) paste0(host, port) else host
}

# Wait until the host `key` (throttle_host_key()) may be asked again. Buckets
# are independent per host, so distinct origins never pace against each other
# and a redirect to another host waits on its OWN bucket.
throttle_wait <- function(state, key) {
  wait <- max(0, state$next_allowed[[key]] - clock_now(state))
  if (wait > 0) {
    clock_sleep(state, wait)
  }
  invisible()
}

# Take the slot of the host `key` for a request that ended at `now`: its next
# one can start `min_interval` seconds later.
throttle_reserve <- function(state, key, now) {
  state$next_allowed[[key]] <- now + state$min_interval
  invisible()
}
