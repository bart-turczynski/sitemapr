# Bounded HTTP fetch engine, every request through ssrfr (Layer A; ADR-003,
# ADR-013).
#
# Internal only. `fetch_source()` fetches one source and returns its 13-column
# fetch-metadata record. Each hop of a redirect chain is prepared with
# `ssrfr::ssrf_prepare_hop()` and fetched with `ssrfr::ssrf_fetch()`, which own
# the SSRF guard (resolve once, pin the address, refuse private and metadata
# targets), the per-hop revalidation, the credential stripping across origins
# and the transport limits (ADR-013 §1). sitemapr keeps the loop: it counts
# redirects, records the chain, applies the request policy's retry and
# throttle, and re-raises ssrfr's refusals and failures as the classed
# conditions its callers already handle. There is no other network path
# (ADR-013 §2).
#
# The two ssrfr calls go through `fetch_prepare_hop()` and `fetch_hop()`, and
# the ssrfr policy through `fetch_ssrf_policy()`, so a test can replace them
# (tests/testthat/helper-fake-ssrfr.R).
#
# The 50 MB sitemap-protocol limit is not a fetch abort: it is a downstream
# validation finding, and the record only carries the body size (`bytes`).
#
# Classed conditions raised (all carry structured data fields):
#   sitemapr_ssrf_blocked     abort  reason, url, hop
#   sitemapr_scheme_downgrade abort  url, from_url, to_url (also
#                                    sitemapr_ssrf_blocked, reason "downgrade")
#   sitemapr_redirect_limit   abort  url, max_redirects, redirect_chain
#   sitemapr_body_ceiling     abort  max_bytes, bytes_read
#   sitemapr_timeout          abort  url, timeout, cause
#   sitemapr_transport_error  abort  url, cause
#   sitemapr_header_ceiling   abort  url, cause, limit (also
#                                    sitemapr_transport_error)
#   sitemapr_http_error       warn   status, url, error_class (non-abort)

# ---- the ssrfr boundary ------------------------------------------------------

# The two ssrfr calls every hop makes. Kept as sitemapr functions so a test can
# replace them with a scripted server (helper-fake-ssrfr.R); production code
# calls nothing else of ssrfr's on the network path.
fetch_prepare_hop <- function(url, policy, request = NULL, from = NULL) {
  ssrfr::ssrf_prepare_hop(url, policy, request = request, from = from)
}

fetch_hop <- function(binding) {
  ssrfr::ssrf_fetch(binding)
}

# A response whose header values are all text. ssrfr marks one that is not UTF-8
# as "bytes", and chartr(), sprintf() and others refuse such a string. HTTP once
# allowed Latin-1 (RFC 9110 section 5.5), which reads any byte.
fetch_text_headers <- function(result) {
  odd <- Encoding(as.character(result$headers)) == "bytes"
  if (any(odd)) {
    result$headers[odd] <- iconv(
      result$headers[odd],
      "latin1",
      "UTF-8",
      sub = "byte"
    )
  }
  result
}

# ssrfr policies already built, by their settings. ssrf_policy() validates
# `allow_ports = 1:65535` entry by entry, which costs tens of milliseconds, and
# an index expansion builds the same policy for every child.
fetch_ssrf_cache <- new.env(parent = emptyenv())

# The ssrfr policy for a fetch under `limits` (SITE-nqjznbyx, Mapping). ssrfr
# counts redirects as sitemapr's limit plus one, so the over-budget 3xx still
# arrives as a response with its Location and sitemapr raises
# `sitemapr_redirect_limit` with the chain intact. Every port is allowed, as
# sitemaps.org's `http://www.example.com:100/` needs (ADR-013 §2). The chain
# timeout also bounds each connection attempt, as httr2's request timeout did
# (ADR-013 §4). `total` is the chain's budget in whole seconds: the whole
# `timeout` for a new chain, what is left of it for a retried first hop.
# `policy`, the request policy, brings its safety settings (ADR-013 §3):
# `safety_level = "crawler"` is ssrfr's `allow_downgrade = TRUE`, and
# `fetch_allow_ranges` its `allow_ranges` (R/fetch-safety.R).
fetch_ssrf_policy <- function(
  limits,
  user_agent,
  total = fetch_total_timeout(limits$timeout),
  policy = NULL
) {
  redirects <- min(limits$max_redirects, .Machine$integer.max - 1L) + 1L
  size <- max(1, as.numeric(limits$max_bytes))
  # Checked again here, not only in request_policy(): a policy edited after it
  # was built must not take an unchecked value to ssrfr.
  level <- request_policy_check_safety_level(policy_safety_level(policy))
  downgrade <- identical(level, "crawler")
  ranges <- fetch_checked_allow_ranges(policy_allow_ranges(policy))
  # Hashed, for a name in an environment may not exceed 10,000 bytes.
  key <- rlang::hash(
    list(user_agent, redirects, total, size, downgrade, ranges)
  )
  hit <- fetch_ssrf_cache[[key]]
  if (!is.null(hit)) {
    return(hit)
  }
  args <- list(
    allow_ports = 1:65535,
    max_redirects = redirects,
    connect_timeout = total,
    total_timeout = total,
    max_response_size = size,
    user_agent = user_agent,
    allow_downgrade = downgrade
  )
  if (length(ranges)) {
    args$allow_ranges <- ranges
  }
  ssrf <- do.call(ssrfr::ssrf_policy, args)
  assign(key, ssrf, envir = fetch_ssrf_cache)
  ssrf
}

# `fetch_limits(timeout)` covers the whole redirect chain, and ssrfr takes a
# whole number of seconds of at least 1 (ADR-013 §4).
fetch_total_timeout <- function(timeout) {
  max(1, ceiling(as.numeric(timeout)))
}

# ---- the request plan --------------------------------------------------------

# Credential-bearing request headers, lower-cased. They never leave the origin
# the caller named, so `carry` may not name them (ADR-003 §2, ADR-013 §6).
credential_headers <- c("authorization", "proxy-authorization", "cookie")

# The policy a chain off the pinned origin starts with: no `auth`, and only the
# headers named in `carry`, which is what ssrfr keeps on a redirect to another
# origin (#115). Header names compare case-insensitively.
request_policy_cross_origin <- function(policy) {
  kept <- ascii_lower(names(policy$headers)) %in% ascii_lower(policy$carry)
  policy$auth <- NULL
  policy["headers"] <- list(if (any(kept)) policy$headers[kept])
  policy
}

# Pin `policy` to the origin of the URL the caller passed, so every chain the
# call starts (an index child, a robots.txt `Sitemap:` line) carries its
# credentials and headers on that origin only, but for those in `carry`. A
# policy already pinned keeps its origin, so a nested step never moves it. A
# local file has no origin: "" is none that a URL can have. Each address the
# file names is pinned to itself where it is fetched (child_home(),
# page_origin()); whatever is not gets `carry` alone.
request_policy_pin <- function(policy, source) {
  if (!is.null(policy) && !is.list(policy)) {
    request_policy_refuse()
  }
  if (is.null(policy$origin_url)) {
    policy$origin_url <- if (is.list(source) && is_local_source(source)) {
      ""
    } else {
      fetch_source_input(source, FALSE)$url
    }
  }
  policy
}

request_policy_refuse <- function() {
  request_policy_reject(
    "`policy` must be a sitemapr_request_policy (see request_policy())."
  )
}

# `x` without its elements named (case-insensitively) in `drop`; NULL when
# nothing is left, so an emptied field stays the no-op NULL.
drop_named <- function(x, drop) {
  if (is.null(x)) {
    return(NULL)
  }
  x <- x[!ascii_lower(names(x)) %in% drop]
  if (length(x) == 0L) NULL else x
}

# TRUE when two URLs share an origin (`url_origin()`), which decides whether
# credentials travel. A URL without a scheme or host shares none but its own.
fetch_same_origin <- function(url, origin_url) {
  if (identical(url, origin_url)) {
    return(TRUE)
  }
  parsed <- parse_url_adapter(c(url, origin_url))
  origin <- ascii_lower(url_origin(parsed))
  !anyNA(c(parsed$scheme, parsed$host)) &&
    identical(origin[[1L]], origin[[2L]])
}

# The User-Agent a fetch sends: a `User-Agent` in the policy's headers wins
# over the `user_agent` argument, as it did when headers were applied after
# it. ssrfr takes it as the policy's `user_agent` and refuses it in a plan.
fetch_user_agent <- function(policy, user_agent) {
  hit <- which(ascii_lower(names(policy$headers)) == "user-agent")
  if (!length(hit)) {
    return(user_agent)
  }
  as.character(policy$headers[[hit[[1L]]]])[[1L]]
}

# The `Authorization` value of a request_auth_basic() or request_auth_bearer().
request_auth_value <- function(auth) {
  if (identical(auth$scheme, "bearer")) {
    return(paste("Bearer", auth$token))
  }
  paste("Basic", base64_encode(paste0(auth$username, ":", auth$password)))
}

base64_alphabet <- c(LETTERS, letters, 0:9, "+", "/")

# RFC 4648 §4 base64 of a string's UTF-8 bytes, for the Basic credentials
# (RFC 7617 §2).
base64_encode <- function(text) {
  bytes <- as.integer(charToRaw(enc2utf8(text)))
  pad <- (3L - length(bytes) %% 3L) %% 3L
  m <- matrix(c(bytes, rep(0L, pad)), nrow = 3L)
  v <- m[1L, ] * 65536L + m[2L, ] * 256L + m[3L, ]
  idx <- rbind(
    v %/% 262144L,
    (v %/% 4096L) %% 64L,
    (v %/% 64L) %% 64L,
    v %% 64L
  )
  out <- base64_alphabet[as.vector(idx) + 1L]
  if (pad > 0L) {
    out[seq.int(length(out) - pad + 1L, length(out))] <- "="
  }
  paste(out, collapse = "")
}

# The ssrfr request plan for the first hop of a chain starting at `url`. A
# chain that starts on another origin than its own first URL (`origin_url`,
# the https URL of an http retry) or than the URL the call was given
# (`policy$origin_url`) gets the headers in `carry` alone. Later hops inherit
# the plan inside ssrfr, which strips it to those on every cross-origin hop and
# never restores it (ADR-013 §6). `auth` replaces any `Authorization` header.
fetch_request_plan <- function(policy, url, origin_url = url) {
  pinned <- policy$origin_url
  cross_origin <- !fetch_same_origin(url, origin_url) ||
    (!is.null(pinned) && !fetch_same_origin(url, pinned))
  if (cross_origin) {
    policy <- request_policy_cross_origin(policy)
  }
  headers <- drop_named(policy$headers, "user-agent")
  if (!is.null(policy$auth)) {
    headers <- c(
      drop_named(headers, "authorization"),
      list(Authorization = request_auth_value(policy$auth))
    )
  }
  if (is.null(headers)) {
    return(list())
  }
  values <- vapply(headers, paste, character(1), collapse = ",")
  values <- values[lengths(headers) > 0L]
  if (!length(values)) {
    return(list())
  }
  plan <- list(headers = values)
  sent <- ascii_lower(names(values))
  carry <- policy$carry[ascii_lower(policy$carry) %in% sent]
  if (length(carry)) {
    plan$carry <- carry
  }
  plan
}

# TRUE when a plan carries a credential-bearing header.
fetch_plan_has_credentials <- function(request) {
  any(ascii_lower(names(request$headers)) %in% credential_headers)
}

# ---- the redirect chain ------------------------------------------------------

# The statuses ssrfr follows as a redirect, with exactly one Location field:
# the Fetch Standard's. Any other response, a 3xx without Location included,
# ends the chain.
fetch_followed_statuses <- c(301L, 302L, 303L, 307L, 308L)

# The value of a response header, by lowercase name; NA when absent. An ssrfr
# response names its headers in lowercase.
fetch_response_header <- function(resp, name) {
  hit <- resp$headers[names(resp$headers) == name]
  if (length(hit)) as.character(hit[[1L]]) else NA_character_
}

# The media type of a Content-Type value, without its parameters; NA when there
# is none.
fetch_media_type <- function(value) {
  if (is.na(value)) {
    return(NA_character_)
  }
  type <- trim_space(strsplit(value, ";", fixed = TRUE)[[1L]][1L])
  if (is.na(type) || !nzchar(type)) NA_character_ else type
}

# The redirect target of a hop's `result`, resolved against `base`, or
# NA_character_ when the result is not a followed redirect.
fetch_redirect_target <- function(result, binding, base) {
  if (!inherits(result, "ssrfr_response")) {
    return(NA_character_)
  }
  if (!result$status %in% fetch_followed_statuses) {
    return(NA_character_)
  }
  state <- binding$state
  location <- state$location
  if (!identical(state$location_count, 1L) || !is.character(location)) {
    return(NA_character_)
  }
  resolved <- tryCatch(
    rurl::resolve_url(
      location,
      base,
      url_standard = "whatwg",
      output = "serialized"
    ),
    error = function(e) NA_character_
  )
  target <- resolved
  if (length(resolved) != 1L || is.na(resolved)) {
    target <- location
  } else {
    # A malformed query escape keeps its case as the Location wrote it, under
    # any rurl (SITE-ufnqdmck).
    target <- url_serialized_keep_malformed(resolved, location, base)
  }
  # The URL ssrfr requests: the fragment is never sent.
  sub("#.*$", "", target)
}

# Does a redirect step the scheme DOWN from https to http? ssrfr refuses it
# under the strict default (`allow_downgrade = FALSE`); the loop only reads it
# to order that refusal before the redirect cap (safety outranks resource
# limits, ADR-010 §3).
fetch_is_downgrade <- function(from_url, to_url) {
  startsWith(ascii_lower(from_url), "https://") &&
    startsWith(ascii_lower(to_url), "http://")
}

# Prepare and fetch one hop: the first hop from `url` and the plan, a redirect
# hop from the previous binding `from`. Under a `retry` policy a transient
# result prepares the hop again, which resolves and checks the name again,
# after a bounded wait; retries never count as redirects. A retry starts only
# when at least a second of the chain's `deadline` is left after the wait, and
# a retried first hop gets only what is left. A redirect hop keeps the chain's
# ssrfr budget (ssrfr refuses a change), which does not count the failed
# attempts. Returns the binding (NULL when prepare refused or failed), the
# hop's result, and the ssrfr policy the chain continues under.
fetch_chain_hop <- function(
  url,
  ssrf,
  request,
  from,
  retry,
  throttle_state,
  deadline = NULL,
  limits = NULL,
  user_agent = NULL,
  policy = NULL
) {
  attempt <- 1L
  repeat {
    binding <- if (is.null(from)) {
      fetch_prepare_hop(url, ssrf, request = request)
    } else {
      fetch_prepare_hop(from$state$location, ssrf, from = from)
    }
    result <- binding
    if (inherits(binding, "ssrfr_binding")) {
      throttle_before_request(throttle_state, url)
      result <- fetch_text_headers(fetch_hop(binding))
    } else {
      binding <- NULL
    }
    if (!retry_wanted(retry, result, attempt)) {
      return(list(binding = binding, result = result, ssrf = ssrf))
    }
    delay <- retry_delay(retry, result, attempt)
    left <- retry_time_left(deadline, delay)
    if (left < 1) {
      return(list(binding = binding, result = result, ssrf = ssrf))
    }
    retry_sleep(delay)
    if (is.null(from) && !is.null(limits)) {
      ssrf <- fetch_ssrf_policy(
        limits,
        user_agent,
        total = floor(left),
        policy = policy
      )
    }
    attempt <- attempt + 1L
  }
}

# Seconds of the chain's `deadline` left once a retry has waited `delay`; Inf
# with no deadline.
retry_time_left <- function(deadline, delay) {
  if (is.null(deadline)) {
    return(Inf)
  }
  as.numeric(difftime(deadline, Sys.time(), units = "secs")) - delay
}

fetch_abort_redirect_limit <- function(url, limits, redirect_chain) {
  rlang::abort(
    sprintf(
      "Exceeded the redirect limit while fetching %s: %s.",
      url,
      redirect_limit_reason(limits$max_redirects, redirect_chain)
    ),
    class = "sitemapr_redirect_limit",
    url = url,
    max_redirects = limits$max_redirects,
    redirect_chain = redirect_chain
  )
}

# Re-raise an ssrfr refusal as sitemapr's condition (SITE-nqjznbyx, Mapping):
# `downgrade` as `sitemapr_scheme_downgrade`, which is also an
# `sitemapr_ssrf_blocked` so every handler reports it as refused (ADR-013 §1),
# `redirect-limit` as `sitemapr_redirect_limit`, and every other reason code
# as `sitemapr_ssrf_blocked` with that code as `reason`.
fetch_abort_refusal <- function(refusal, chain, limits) {
  code <- refusal$code
  if (identical(code, "downgrade")) {
    from_url <- utils::tail(chain$chain, 1L)
    rlang::abort(
      sprintf(
        "Refused an HTTPS to HTTP downgrade redirect from %s to %s.",
        from_url,
        chain$current
      ),
      class = c("sitemapr_scheme_downgrade", "sitemapr_ssrf_blocked"),
      reason = code,
      url = chain$url,
      from_url = from_url,
      to_url = chain$current,
      hop = refusal$hop
    )
  }
  if (identical(code, "redirect-limit")) {
    urls <- c(chain$chain, chain$current)
    fetch_abort_redirect_limit(chain$url, limits, urls)
  }
  url <- refusal$url
  if (!is.character(url) || length(url) != 1L || is.na(url)) {
    url <- chain$current
  }
  rlang::abort(
    sprintf("SSRF guard blocked %s (%s).", url, code),
    class = "sitemapr_ssrf_blocked",
    reason = code,
    url = url,
    hop = refusal$hop
  )
}

fetch_abort_body_ceiling <- function(limits, observed) {
  rlang::abort(
    sprintf(
      "Body exceeded the %.0f-byte per-resource safety ceiling; discarded.",
      as.numeric(limits$max_bytes)
    ),
    class = "sitemapr_body_ceiling",
    max_bytes = as.numeric(limits$max_bytes),
    bytes_read = if (is.numeric(observed)) as.numeric(observed) else NA_real_
  )
}

# Re-raise an ssrfr failure (SITE-nqjznbyx, Mapping): a body over
# `max_response_size` as `sitemapr_body_ceiling`, a header section over
# ssrfr's limits (its field count or bytes) as `sitemapr_header_ceiling`, the
# `timeout` cause as `sitemapr_timeout` (FETCH_TIMEOUT), and every other cause
# as `sitemapr_transport_error` (FETCH_FAILED, as is the header ceiling).
fetch_abort_failure <- function(failure, chain, limits) {
  cause <- failure$cause
  detail <- failure$detail
  if (identical(cause, "response-too-large")) {
    if (!identical(detail$check, "header")) {
      fetch_abort_body_ceiling(limits, detail$observed_bytes)
    }
    limit <- if (is.character(detail$limit)) detail$limit else NA_character_
    rlang::abort(
      sprintf(
        "The response from %s exceeded the header limit (%s); refused.",
        chain$url,
        limit
      ),
      class = c("sitemapr_header_ceiling", "sitemapr_transport_error"),
      url = chain$url,
      cause = cause,
      limit = limit
    )
  }
  if (identical(cause, "timeout")) {
    rlang::abort(
      sprintf(
        "Request to %s timed out after %s s.",
        chain$url,
        format(limits$timeout)
      ),
      class = "sitemapr_timeout",
      url = chain$url,
      timeout = limits$timeout,
      cause = cause
    )
  }
  rlang::abort(
    sprintf(
      "Request to %s failed at the connection level (%s).",
      chain$url,
      cause
    ),
    class = "sitemapr_transport_error",
    url = chain$url,
    cause = cause
  )
}

fetch_chain_raise <- function(result, chain, limits) {
  if (inherits(result, "ssrfr_refusal")) {
    fetch_abort_refusal(result, chain, limits)
  }
  if (inherits(result, "ssrfr_failure")) {
    fetch_abort_failure(result, chain, limits)
  }
  invisible()
}

# Follow one redirect chain from `url` through ssrfr. Returns the terminal
# response with the chain's facts: `final_url` (the last hop's URL),
# `redirect_chain` (every URL before it), `elapsed`, `crossed` (TRUE when a hop
# left the first origin, which strips the plan for good) and `held_back` (the
# names of the caller's headers it went without, R/held-back.R). Refusals and
# failures surface as the classed aborts above. A `capture` environment, when
# given, accumulates one page_hop_record() per hop fetched, so the hops survive
# an abort (page inspection).
fetch_chain <- function(
  url,
  limits,
  user_agent,
  policy = request_policy(),
  throttle_state = NULL,
  origin_url = url,
  capture = NULL
) {
  if (!inherits(policy, "sitemapr_request_policy")) {
    request_policy_refuse()
  }
  start <- Sys.time()
  user_agent <- fetch_user_agent(policy, user_agent)
  ssrf <- fetch_ssrf_policy(limits, user_agent, policy = policy)
  deadline <- start + fetch_total_timeout(limits$timeout)
  request <- fetch_request_plan(policy, url, origin_url)
  chain <- list(url = url, current = url, chain = character(0), crossed = FALSE)
  held_back <- character()
  from <- NULL
  hops <- 0L
  repeat {
    hop <- fetch_chain_hop(
      chain$current,
      ssrf,
      request,
      from,
      policy$retry,
      throttle_state,
      deadline = deadline,
      limits = limits,
      user_agent = user_agent,
      policy = policy
    )
    ssrf <- hop$ssrf
    if (!is.null(capture)) {
      fetch_capture_oversized(capture, hop$result, chain$current)
    }
    fetch_chain_raise(hop$result, chain, limits)
    held_back <- union(
      held_back,
      note_held_back(policy, chain$current, home = origin_url)
    )
    res <- hop$result
    next_url <- fetch_redirect_target(res, hop$binding, chain$current)
    if (!is.null(capture)) {
      capture$hops[[length(capture$hops) + 1L]] <- page_hop_record(
        chain$current,
        res$status,
        next_url
      )
    }
    if (is.na(next_url)) {
      # ssrfr takes at least one byte; a smaller `max_bytes` is checked here.
      if (length(res$body) > limits$max_bytes) {
        fetch_abort_body_ceiling(limits, length(res$body))
      }
      return(list(
        response = res,
        final_url = chain$current,
        redirect_chain = chain$chain,
        elapsed = as.numeric(difftime(Sys.time(), start, units = "secs")),
        crossed = chain$crossed,
        credentials = fetch_plan_has_credentials(request),
        held_back = held_back
      ))
    }
    hops <- hops + 1L
    over <- hops > limits$max_redirects
    if (over) {
      fetch_chain_over_budget(hop$binding, next_url, ssrf, chain, limits)
    }
    chain$crossed <- chain$crossed || !fetch_same_origin(next_url, url)
    chain$chain <- c(chain$chain, chain$current)
    chain$current <- next_url
    from <- hop$binding
  }
}

# A terminal hop whose body went over `max_bytes` still arrived: record it in
# `capture` before the abort, with the status ssrfr observed, as the page loop
# did before ssrfr.
fetch_capture_oversized <- function(capture, result, url) {
  if (!inherits(result, "ssrfr_failure")) {
    return(invisible())
  }
  detail <- result$detail
  too_large <- identical(result$cause, "response-too-large") &&
    !identical(detail$check, "header")
  if (!too_large) {
    return(invisible())
  }
  status <- if (is.numeric(detail$status)) detail$status else NA_integer_
  capture$hops[[length(capture$hops) + 1L]] <- page_hop_record(
    url,
    status,
    NA_character_
  )
  invisible()
}

# The redirect past sitemapr's budget. A downgrade is refused first, by ssrfr,
# since safety outranks the cap; any other target is never prepared, and the
# chain aborts with the over-budget target last in `redirect_chain`.
fetch_chain_over_budget <- function(binding, next_url, ssrf, chain, limits) {
  if (fetch_is_downgrade(chain$current, next_url)) {
    refused <- fetch_prepare_hop(binding$state$location, ssrf, from = binding)
    if (!inherits(refused, "ssrfr_binding")) {
      chain$chain <- c(chain$chain, chain$current)
      chain$current <- next_url
      fetch_chain_raise(refused, chain, limits)
    }
  }
  fetch_abort_redirect_limit(
    chain$url,
    limits,
    c(chain$chain, chain$current, next_url)
  )
}

# ---- one source --------------------------------------------------------------

fetch_source_input <- function(url, scheme_inferred) {
  if (!(is.data.frame(url) || is.list(url))) {
    return(list(
      url = as.character(url)[[1L]],
      scheme_inferred = scheme_inferred
    ))
  }

  rec <- url
  if (!is.null(rec$normalized_url)) {
    url_str <- as.character(rec$normalized_url)[[1L]]
  } else {
    url_str <- as.character(rec$url)[[1L]]
  }
  if (!is.null(rec$scheme_inferred)) {
    scheme_inferred <- isTRUE(as.logical(rec$scheme_inferred)[[1L]])
  }
  list(url = url_str, scheme_inferred = scheme_inferred)
}

# A connection-level failure of an inferred-https URL, or its redirect down to
# http, starts a new chain on http. Its origin stays the https URL, so the
# cleartext retry carries no credentials. A header ceiling is re-raised: a
# response arrived. Any other failure, and any failure of an explicit https
# URL, is re-raised.
fetch_connection_failure <- function(
  cnd,
  url_str,
  scheme_inferred,
  limits,
  user_agent,
  policy = request_policy(),
  throttle_state = NULL
) {
  inferred <- isTRUE(scheme_inferred) &&
    startsWith(ascii_lower(url_str), "https://")
  if (inferred && !inherits(cnd, "sitemapr_header_ceiling")) {
    http_url <- sub("^https://", "http://", url_str, ignore.case = TRUE)
    return(fetch_follow(
      url = http_url,
      limits = limits,
      user_agent = user_agent,
      policy = policy,
      throttle_state = throttle_state,
      origin_url = url_str
    ))
  }
  stop(cnd)
}

#' Fetch one source through the ssrfr guard
#'
#' Performs one bounded HTTP fetch for one source and returns a one-row
#' fetch-metadata record (the 13-column contract from `source_metadata()`).
#' Redirects are followed hop by hop up to `limits$max_redirects`, each hop
#' prepared and fetched through ssrfr. A body over the per-resource safety
#' ceiling (`limits$max_bytes`) is discarded and raises
#' `sitemapr_body_ceiling`. The 50 MB sitemap-protocol limit is not enforced
#' here — it is a downstream validation finding; this record only carries the
#' body size in `bytes`.
#'
#' @param url The source URL to fetch (length-1 character). May also be supplied
#'   as a one-row source record carrying `normalized_url`/`url` plus a
#'   `scheme_inferred` logical column; the record form is detected
#'   automatically.
#' @param scheme_inferred Logical; `TRUE` when the scheme was inferred (a bare
#'   host upgraded to `https://`). Only an inferred-https request may fall back
#'   to http, on a connection failure or a redirect down to http. Ignored
#'   when `url` is a record carrying its own `scheme_inferred`.
#' @param limits Network limits, as from `fetch_limits()`.
#' @param user_agent User-Agent header string; defaults to
#'   `default_user_agent()`.
#' @param policy A `request_policy()` object. Defaults to the no-op policy.
#' @param throttle_state Internal per-host throttle state (an environment from
#'   `throttle_state_new()`) shared across the requests of one operation.
#'   `NULL` (the default) builds a fresh state from `policy$throttle`, so a
#'   single fetch and its redirect hops share one set of host buckets.
#' @return A one-row data.frame from `source_metadata()`. The raw response body
#'   is attached as a `"body"` attribute (a raw vector; off the 13-column
#'   contract) so the parse entry point can dispatch on it without re-fetching.
#' @keywords internal
#' @noRd
fetch_source <- function(
  url,
  scheme_inferred = FALSE,
  limits = fetch_limits(),
  user_agent = default_user_agent(),
  policy = request_policy(),
  throttle_state = NULL
) {
  input <- fetch_source_input(url, scheme_inferred)
  url_str <- input$url
  scheme_inferred <- input$scheme_inferred
  requested_url <- url_str
  if (is.null(throttle_state)) {
    throttle_state <- throttle_state_new(policy$throttle)
  }
  fallback <- function(cnd) {
    fetch_connection_failure(
      cnd,
      url_str,
      scheme_inferred,
      limits,
      user_agent,
      policy,
      throttle_state
    )
  }

  result <- tryCatch(
    fetch_follow(
      url = url_str,
      limits = limits,
      user_agent = user_agent,
      policy = policy,
      throttle_state = throttle_state
    ),
    sitemapr_timeout = fallback,
    sitemapr_transport_error = fallback,
    sitemapr_scheme_downgrade = fallback
  )

  body <- attr(result, "body")
  result$requested_url <- requested_url
  attr(result, "body") <- body
  result
}

# One chain from `url`, as its terminal fetch-metadata record.
fetch_follow <- function(
  url,
  limits,
  user_agent,
  policy = request_policy(),
  throttle_state = NULL,
  origin_url = url
) {
  out <- fetch_chain(
    url,
    limits,
    user_agent,
    policy = policy,
    throttle_state = throttle_state,
    origin_url = origin_url
  )
  fetch_terminal_record(out, url)
}

# The warning a non-2xx terminal status raises. A 401 or 407 at the end of a
# chain that left its first origin with credentials says that they were not
# sent there (ADR-013 §6), and any status names the caller's other headers that
# were held back (`held_back`), without claiming that is why it failed.
fetch_http_error_message <- function(
  status,
  final_url,
  credentials_dropped,
  held_back = character()
) {
  paste(
    c(
      sprintf("HTTP %d while fetching %s.", status, final_url),
      if (credentials_dropped) {
        paste(
          "The request policy's credentials were not sent with it: a redirect",
          "chain that leaves its first origin drops them for good",
          "(ADR-013 \u00a76)."
        )
      },
      if (length(held_back) > 0L) {
        sprintf(
          paste(
            "Held back from it, as another site led there: %s. To send a",
            "header there as well, name it in `carry` of request_policy()."
          ),
          paste0("'", held_back, "'", collapse = ", ")
        )
      }
    ),
    collapse = " "
  )
}

# Build the terminal one-row source_metadata() record from a chain's terminal
# response. A non-2xx status additionally raises a `sitemapr_http_error`
# warning (the record still carries the status and error_class). The raw
# `body` rides along as a "body" attribute (off the 13-column contract) so the
# parse entry point (R/read-sitemap.R) can dispatch without a second fetch. An
# empty body on a 2xx response still sniffs (to "empty"); on a non-2xx it
# stays NA.
fetch_terminal_record <- function(out, url) {
  resp <- out$response
  status <- as.integer(resp$status)
  final_url <- out$final_url
  body <- resp$body
  if (!is.raw(body)) {
    body <- raw()
  }
  ctype <- fetch_response_header(resp, "content-type")
  # The charset the response ACTUALLY named. The encoding-conflict diagnostics
  # (R/encoding-facts.R) compare it against the BOM and the XML declaration,
  # so a fabricated signal there would be a fabricated finding.
  charset <- content_type_charset(ctype)
  is_2xx <- status >= 200L && status < 300L
  error_class <- if (is_2xx) NA_character_ else "sitemapr_http_error"
  if (!is_2xx) {
    dropped <- isTRUE(out$crossed) &&
      isTRUE(out$credentials) &&
      status %in% c(401L, 407L)
    from_caller(rlang::warn(
      fetch_http_error_message(status, final_url, dropped, out$held_back),
      class = "sitemapr_http_error",
      status = status,
      url = final_url,
      error_class = error_class,
      credentials_dropped = dropped,
      held_back = out$held_back
    ))
  }
  rec <- source_metadata(
    requested_url = url,
    final_url = final_url,
    status = status,
    redirect_chain = c(out$redirect_chain, final_url),
    content_type = fetch_media_type(ctype),
    charset = charset,
    bytes = length(body),
    timing = out$elapsed,
    error_class = error_class,
    format = if (is_2xx || length(body) > 0L) {
      sniff_format(body)
    } else {
      NA_character_
    }
  )
  attr(rec, "body") <- body
  rec
}

# ---- index children under max_active (ADR-008 §2, ADR-013 §5) ---------------
#
# The batch sibling of fetch_source(), for an index's prefetched children.
# ssrfr has no concurrency yet, so `max_active` above 1 runs the children one
# at a time (ADR-013 §5): each is a plain fetch_source() call, so a child
# fetched here is indistinguishable from one fetched by the sequential path,
# and the output stays byte-identical (ADR-008 §0). Returns a list parallel to
# `urls`, each element as fetch_child_source() returns it, with the sites that
# did not get every header of the caller as its attribute `held_back`.
fetch_batch_follow <- function(
  urls,
  limits,
  user_agent,
  policy = request_policy(),
  throttle_state = NULL,
  max_active = 1L
) {
  lapply(urls, function(url) {
    inflight_probe_note(1L)
    policy <- held_back_log(policy)
    rec <- fetch_child_source(url, limits, user_agent, policy, throttle_state)
    if (length(policy$held_back$sites) > 0L) {
      attr(rec, "held_back") <- policy$held_back$sites
    }
    rec
  })
}

# One index child's fetch: a one-row source_metadata() record, or the
# condition that aborted it. A refusal by the fetch policy is reported as
# refused (ADR-013 §3); any other abort (a URL ssrfr could not parse, the
# redirect limit, a transport failure, a timeout, the body ceiling) as
# unfetchable, with the code fetch_failure_code() gives the condition
# (SITE-dmpiqaum). An internal error is returned too, and not raised: a child
# may be fetched ahead of its turn, and never be reached (ADR-008 §5).
# fetch_index_child() raises it. The caller's time limit is not about the child
# and ends the call at once.
fetch_child_source <- function(
  url,
  limits,
  user_agent,
  policy = request_policy(),
  throttle_state = NULL
) {
  tryCatch(
    with_phase(
      "fetch",
      url,
      fetch_source(
        url,
        limits = limits,
        user_agent = user_agent,
        policy = policy,
        throttle_state = throttle_state
      )
    ),
    error = function(cnd) if (is_time_limit(cnd)) stop(cnd) else cnd
  )
}

# ssrfr reason codes that say the URL could not be read, not that the policy
# refused it: a syntax failure or a host the two parsers disagree on, and an
# address that could not be decoded. They stay `sitemapr_ssrf_blocked`
# conditions, but are reported as a failed fetch, not a refused one.
fetch_unreadable_reasons <- c("parse", "malformed-address")

# TRUE when `cnd` is a refusal by the fetch policy: an address, scheme,
# downgrade, credential, port or caller rule (ADR-013 §3).
fetch_policy_refusal <- function(cnd) {
  inherits(cnd, "sitemapr_ssrf_blocked") &&
    !isTRUE(cnd$reason %in% fetch_unreadable_reasons)
}

# ---- page-inspection capture loop (Layer E, Contract A) ----------------------
#
# The page-inspection sibling of fetch_follow() (E.1a). It follows the same
# ssrfr chain (fetch_chain()) but:
#   * records EVERY hop (url + status + resolved Location) into `capture$hops`,
#     so the redirect CHAIN survives (not just a counter);
#   * keeps the terminal response's headers with REPEATED field values intact
#     (multiple X-Robots-Tag / Link lines all survive);
#   * reads the whole body under the 500 MB ceiling, then TRUNCATES-AND-RETAINS
#     it at `page_body_cap`, so head-region facts remain usable (SITE-nqjznbyx,
#     N3);
#   * classifies nothing itself — it returns raw terminal facts (or lets a
#     classed abort propagate) and page-fetch.R maps them to an evidence_status.
# `capture` is a caller-owned environment that ACCUMULATES hops as they happen,
# so even when a hop aborts (SSRF / redirect budget) the hops performed so far
# are still readable by the acquisition function's condition handlers.

# One captured hop record: the requested url, the HTTP status, and the resolved
# redirect Location (NA when the response is terminal, i.e. not a followed 3xx).
page_hop_record <- function(url, status, location) {
  list(
    url = as.character(url)[[1L]],
    status = as.integer(status)[[1L]],
    location = as.character(location)[[1L]]
  )
}

# The raw terminal facts of a page chain. The 500 MB per-resource ceiling
# (`limits$max_bytes`) is the OUTER discard backstop, which ssrfr enforces: a
# body over it aborts `sitemapr_body_ceiling` (mapped to `incomplete`). The
# per-page cap (`page_body_cap`, single-MB range) is the INNER truncate-and-
# retain bound: the prefix is kept and `truncated = TRUE` (a truncated 2xx maps
# to `partial`).
page_fetch_terminal <- function(out, page_body_cap) {
  resp <- out$response
  body <- resp$body
  if (!is.raw(body)) {
    body <- raw()
  }
  truncated <- FALSE
  if (length(body) > page_body_cap) {
    body <- body[seq_len(page_body_cap)]
    truncated <- TRUE
  }
  list(
    status = as.integer(resp$status),
    final_url = out$final_url,
    terminal_headers = as.list(resp$headers),
    body = body,
    truncated = truncated
  )
}

# The redirect loop for page inspection: fetch_chain() with a hop capture. A
# refusal aborts `sitemapr_ssrf_blocked` and a scheme downgrade
# `sitemapr_scheme_downgrade` (both mapped to `safety_refused`); the redirect
# cap aborts `sitemapr_redirect_limit` (mapped to `redirect_over_budget`);
# transport failures abort `sitemapr_timeout` or `sitemapr_transport_error`
# (mapped to `transport_fail`). The hop that ISSUED a refused Location is
# recorded first, so the captured chain shows where the refusal happened; the
# refused target itself is never requested.
page_fetch_follow <- function(
  url,
  limits,
  user_agent,
  page_body_cap,
  capture,
  policy = request_policy(),
  throttle_state = NULL
) {
  out <- fetch_chain(
    url,
    limits,
    user_agent,
    policy = policy,
    throttle_state = throttle_state,
    origin_url = url,
    capture = capture
  )
  page_fetch_terminal(out, page_body_cap)
}
