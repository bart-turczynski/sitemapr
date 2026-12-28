# Bounded HTTP fetch engine, every request through ssrfr (Layer A; ADR-003,
# ADR-013).
#
# Internal only. `fetch_source()` fetches one source and returns its 10-column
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
# The ssrfr calls go through `fetch_prepare_hop()`, `fetch_hop()` and
# `fetch_hops()`, and the ssrfr policy through `fetch_ssrf_policy()`, so a test
# can replace them (tests/testthat/helper-fake-ssrfr.R).
#
# The 50 MB sitemap-protocol limit is not a fetch abort: it is a downstream
# validation finding, and the record only carries the body size (`bytes`).
#
# Classed conditions raised (all carry structured data fields):
#   sitemapr_ssrf_blocked     abort  reason, host, address, url, hop
#   sitemapr_scheme_downgrade abort  url, from_url, to_url (also
#                                    sitemapr_ssrf_blocked, reason "downgrade")
#   sitemapr_redirect_limit   abort  url, max_redirects, redirect_chain
#   sitemapr_body_ceiling     abort  max_bytes, bytes_read
#   sitemapr_timeout          abort  url, timeout, cause
#   sitemapr_transport_error  abort  url, cause
#   sitemapr_header_ceiling   abort  url, cause, limit (also
#                                    sitemapr_transport_error)
#   sitemapr_content_coding   abort  url, cause, status (also
#                                    sitemapr_transport_error)
#   sitemapr_http_error       warn   status, url, error_class (non-abort)

# ---- the ssrfr boundary ------------------------------------------------------

# The ssrfr calls that hops make. Kept as sitemapr functions so a test can
# replace them with a scripted server (helper-fake-ssrfr.R); production code
# calls nothing else of ssrfr's on the network path.
fetch_prepare_hop <- function(url, policy, request = NULL, from = NULL) {
  ssrfr::ssrf_prepare_hop(url, policy, request = request, from = from)
}

fetch_hop <- function(binding) {
  ssrfr::ssrf_fetch(binding)
}

# Several hops, at most `max_active` of them at once. Returns their outcomes in
# the order of `hops`, when all are done.
fetch_hops <- function(hops, max_active) {
  ssrfr::ssrf_fetch_batch(hops, max_active = max_active)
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
    connect_timeout = fetch_connect_timeout(total),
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

# The seconds for each address of a host, of the `total` for all of them, so
# that one that stays silent leaves time for the next (ADR-013 §4). A connection
# that takes longer than 10 s is as good as none; ssrfr's own default is 3 s.
fetch_connect_timeout <- function(total) {
  min(total, max(3, min(10, ceiling(total / 2))))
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
  identical(url, origin_url) || at_origin(url, origin_url)
}

# The same for each of `urls`, which can be 50,000.
at_origin <- function(urls, origin_url) {
  site <- site_text(c(origin_url, urls))
  site[-1L] == site[[1L]]
}

# The origin of each of `urls` as text to compare, and the URL itself where it
# has no scheme or host.
site_text <- function(urls) {
  parsed <- parse_url_adapter(urls)
  site <- ascii_lower(url_origin(parsed))
  none <- is.na(site) | is.na(parsed$scheme) | is.na(parsed$host)
  site[none] <- as.character(urls[none])
  site[is.na(site)] <- ""
  site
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
    return(paste("Bearer", readable_text(auth$token)))
  }
  login <- readable_text(c(auth$username, auth$password))
  paste("Basic", base64_encode(paste(login, collapse = ":")))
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
  # ssrfr refuses a Location that is not valid UTF-8 ("parse"), but the record
  # of the chain has it.
  location <- escape_invalid(location)
  resolved <- catch_error(
    rurl::resolve_url(
      location,
      base,
      url_standard = "whatwg",
      output = "serialized"
    ),
    function(e) NA_character_
  )
  if (length(resolved) != 1L || is.na(resolved)) {
    # Whole, as a "#" in it can be part of a password (hide_login()).
    return(escape_controls(location))
  }
  # A malformed query escape keeps its case as the Location wrote it, under any
  # rurl (SITE-ufnqdmck).
  target <- url_serialized_keep_malformed(resolved, location, base)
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

# One redirect chain, as a list that each step below returns as it is after the
# step. Every chain keeps its own record, so several can be followed side by
# side:
#   url, current  the first URL, and the one whose turn it is
#   chain, hops   the URLs before `current`, and one page_hop_record() for each
#                 hop that was answered
#   home          an address of the site the caller named, which gets the login
#   login         whether the last hop that was answered carried the login
#   withheld      the names of the caller's headers that a hop went without,
#   sites         and the sites that did not get them (R/held-back.R)
#   sent          the names of those that each site did get, by site
#   used          the seconds the chain has taken itself: its lookups, fetches
#                 and the waits before its retries, and not the time it waited
#                 for the throttle or for another chain
#   attempt, wait how often the hop was tried, and the seconds until it may be
#                 tried again
#   before        `sites` and `sent` as they were at each redirect
#   prepared      what preparing the next hop gave; `from` is the hop before it
#   done          NULL, then the last response or the condition that ended it
fetch_chain_start <- function(
  url,
  limits,
  user_agent,
  policy = request_policy(),
  origin_url = url
) {
  if (!inherits(policy, "sitemapr_request_policy")) {
    request_policy_refuse()
  }
  user_agent <- fetch_user_agent(policy, user_agent)
  list(
    url = url,
    current = url,
    chain = character(),
    hops = list(),
    home = if (is.null(policy$origin_url)) origin_url else policy$origin_url,
    login = FALSE,
    withheld = character(),
    sites = character(),
    sent = list(),
    before = list(),
    used = 0,
    attempt = 1L,
    wait = 0,
    limits = limits,
    policy = policy,
    user_agent = user_agent,
    ssrf = fetch_ssrf_policy(limits, user_agent, policy = policy),
    request = fetch_request_plan(policy, url, origin_url)
  )
}

# Prepare the next hop: the first one from the URL and the plan, a redirect
# from the hop before it. A retried hop is prepared again too, which resolves
# and checks the name again.
fetch_chain_prepare <- function(chain) {
  started <- proc.time()[["elapsed"]]
  chain$prepared <- if (is.null(chain$from)) {
    fetch_prepare_hop(chain$url, chain$ssrf, request = chain$request)
  } else {
    fetch_prepare_hop(chain$from$state$location, chain$ssrf, from = chain$from)
  }
  chain$used <- chain$used + proc.time()[["elapsed"]] - started
  chain
}

# What fetching the prepared hop gives, or the refusal or failure that preparing
# it gave.
fetch_chain_hop <- function(chain) {
  hop <- chain$prepared
  if (inherits(hop, "ssrfr_binding")) fetch_hop(hop) else hop
}

# The seconds that ssrfr took over a hop it fetched, from its start. The budget
# has what the hops of the chain before it took.
fetch_hop_took <- function(hop) {
  hop$state$elapsed - hop$budget$elapsed
}

# Take the `result` of the prepared hop: what fetching it gave, or the refusal
# or failure that preparing it gave. The chain is then done, or its next hop
# is due: a redirect at once, a retry after `wait` seconds.
fetch_chain_settle <- function(chain, result) {
  # A caller may pass the call that fetches the hop, whose time is read below.
  force(result)
  chain$wait <- 0
  if (inherits(chain$prepared, "ssrfr_binding")) {
    chain$used <- chain$used + fetch_hop_took(chain$prepared)
    result <- fetch_text_headers(fetch_error_answer(result))
  }
  if (fetch_answered(result)) {
    # Before a retry, which may give no answer (#123).
    chain <- fetch_chain_withhold(chain)
  }
  again <- fetch_chain_retry(chain, result)
  if (!is.null(again)) {
    return(again)
  }
  chain$attempt <- 1L
  failed <- catch_source_failure(fetch_chain_raise(result, chain))
  if (!is.null(failed)) {
    chain$hops <- c(chain$hops, fetch_answered_hop(result, chain$current))
    return(fetch_chain_end(chain, failed))
  }
  next_url <- fetch_redirect_target(result, chain$prepared, chain$current)
  hop <- page_hop_record(chain$current, result$status, next_url)
  chain$hops <- c(chain$hops, list(hop))
  if (!is.na(next_url)) {
    return(fetch_chain_follow(chain, next_url))
  }
  # ssrfr takes at least one byte; a smaller `max_bytes` is checked here.
  if (length(result$body) > chain$limits$max_bytes) {
    result <- catch_source_failure(
      fetch_abort_body_ceiling(
        chain,
        chain$limits,
        result$status,
        length(result$body)
      )
    )
  }
  fetch_chain_end(chain, result)
}

# The chain with its hop due again after a bounded wait, or NULL when `result`
# stands. Retries never count as redirects. A retry starts only when at least
# a second of the timeout is left after the wait, and a retried first hop gets
# only what is left. A redirect hop keeps the chain's ssrfr budget (ssrfr
# refuses a change), which does not count the failed attempts.
fetch_chain_retry <- function(chain, result) {
  retry <- chain$policy$retry
  if (!retry_wanted(retry, result, chain$attempt)) {
    return(NULL)
  }
  delay <- retry_delay(retry, result, chain$attempt)
  chain$used <- chain$used + delay
  left <- fetch_total_timeout(chain$limits$timeout) - chain$used
  if (left < 1) {
    return(NULL)
  }
  if (is.null(chain$from)) {
    chain$ssrf <- fetch_ssrf_policy(
      chain$limits,
      chain$user_agent,
      total = floor(left),
      policy = chain$policy
    )
  }
  chain$attempt <- chain$attempt + 1L
  chain$wait <- delay
  chain
}

# The status of the answer that a fetch ended with in the condition `cnd`: one
# whose body is over the limit or cannot be decoded has it. NA for any other, and
# for an error of a local file, which has no such field.
fetch_condition_status <- function(cnd) {
  if (is.null(cnd$status)) NA_integer_ else as.integer(cnd$status)
}

fetch_answered <- function(result) {
  inherits(result, "ssrfr_response") ||
    identical(result$cause, "response-too-large") ||
    is_undecoded(result)
}

# Go on to `next_url`, or end the chain: at the redirect limit, or at an address
# that the call has read.
fetch_chain_follow <- function(chain, next_url) {
  if (length(chain$chain) >= chain$limits$max_redirects) {
    over <- catch_source_failure(fetch_chain_over_budget(chain, next_url))
    return(fetch_chain_end(chain, over))
  }
  chain$before <- c(chain$before, list(chain[c("sites", "sent")]))
  way <- c(chain$chain, chain$current, next_url)
  rest <- known_rest(chain$policy, way)
  if (!is.null(rest) && redirect_allowed(chain, next_url)) {
    return(fetch_chain_known(chain, next_url, rest))
  }
  chain$chain <- c(chain$chain, chain$current)
  chain$current <- next_url
  chain$from <- chain$prepared
  chain
}

# The addresses that follow the last one of `way` to a document that the call
# has read, none where that is the document's own, or NULL for an address that
# it does not know. The policy's internal field `known` tells, a function that
# looks in the call's register (R/site-register.R). A known address is not asked
# for again. `way` starts at the first address of the chain, which decides what
# goes along with the request.
known_rest <- function(policy, way) {
  if (!is.null(policy$known)) policy$known(way, policy)
}

# Whether ssrfr would follow the redirect to `next_url`. The rules hold for a
# known address too, and only a step down to http depends on where it is from.
redirect_allowed <- function(chain, next_url) {
  if (!fetch_is_downgrade(chain$current, next_url)) {
    return(TRUE)
  }
  hop <- fetch_prepare_hop(
    chain$prepared$state$location,
    chain$ssrf,
    from = chain$prepared
  )
  inherits(hop, "ssrfr_binding")
}

# The chain ended by its redirect to the known address `next_url`, without a
# request for it or for the `rest`. They count towards the redirect limit as if
# there had been.
fetch_chain_known <- function(chain, next_url, rest) {
  all <- c(chain$chain, chain$current, next_url, rest)
  most <- chain$limits$max_redirects
  if (length(all) - 1L > most) {
    over <- catch_source_failure(
      fetch_abort_redirect_limit(
        chain$url,
        chain$limits,
        all[seq_len(most + 2)]
      )
    )
    return(fetch_chain_end(chain, over))
  }
  chain$chain <- all[-length(all)]
  chain$current <- all[[length(all)]]
  fetch_chain_end(chain, structure(list(), class = "sitemapr_known_target"))
}

# `chain`, fetched ahead of its turn, as it would have ended now: at its first
# redirect to an address that is known by now. What later hops sent is no part
# of the result then.
fetch_chain_cut <- function(chain) {
  led_to <- c(chain$chain, chain$current)[-1L]
  if (inherits(chain$done, "condition") && fetch_policy_refusal(chain$done)) {
    led_to <- led_to[-length(led_to)]
  }
  for (at in seq_along(led_to)) {
    way <- c(chain$url, led_to[seq_len(at)])
    rest <- known_rest(chain$policy, way)
    if (!is.null(rest)) {
      chain[c("sites", "sent")] <- chain$before[[at]]
      chain$hops <- chain$hops[seq_len(at)]
      chain$current <- chain$chain[[at]]
      chain$chain <- chain$chain[seq_len(at - 1L)]
      return(fetch_chain_known(chain, led_to[[at]], rest))
    }
  }
  chain
}

# `done` is the last response, or the condition that ended the chain.
fetch_chain_end <- function(chain, done) {
  chain$done <- done
  chain$from <- NULL
  chain$prepared <- NULL
  chain
}

# Note the headers that the hop just answered went without, and those it had,
# by the request that ssrfr prepared for it.
fetch_chain_withhold <- function(chain) {
  carried <- names(chain$prepared$request$headers)
  held <- held_back_at(chain$policy, chain$current, carried)
  chain$withheld <- union(chain$withheld, held$headers)
  chain$sites <- union(chain$sites, held$site)
  chain$sent <- add_sent_headers(chain$sent, chain$current, carried)
  chain$login <- any(ascii_lower(carried) %in% credential_headers)
  chain
}

# Where a fetch failed, for the field `url` of its error, without a login: the
# last address of the chain, which is not the first after a redirect (#146).
failed_url <- function(chain) {
  refused_source_ref(chain$current)
}

# The same for its message.
failed_at <- function(chain) {
  at <- failed_url(chain)
  if (length(chain$chain) == 0L) {
    return(at)
  }
  sprintf("%s, where %s redirects to,", at, refused_source_ref(chain$url))
}

# `redirect_chain` ends with the address that was one too many.
fetch_abort_redirect_limit <- function(url, limits, redirect_chain) {
  abort(
    sprintf(
      "Exceeded the redirect limit while fetching %s: %s.",
      refused_source_ref(url),
      redirect_limit_reason(limits$max_redirects, redirect_chain)
    ),
    class = "sitemapr_redirect_limit",
    url = refused_source_ref(utils::tail(redirect_chain, 1L)),
    status = NA_integer_,
    max_redirects = limits$max_redirects,
    redirect_chain = vapply(
      redirect_chain,
      refused_source_ref,
      "",
      USE.NAMES = FALSE
    )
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
    from_url <- refused_source_ref(utils::tail(chain$chain, 1L))
    to_url <- refused_source_ref(chain$current)
    abort(
      sprintf(
        "Refused an HTTPS to HTTP downgrade redirect from %s to %s.",
        from_url,
        to_url
      ),
      class = c("sitemapr_scheme_downgrade", "sitemapr_ssrf_blocked"),
      reason = code,
      host = refused_host(chain$current),
      url = to_url,
      status = NA_integer_,
      from_url = from_url,
      to_url = to_url,
      hop = refusal$hop
    )
  }
  if (identical(code, "redirect-limit")) {
    urls <- c(chain$chain, chain$current)
    fetch_abort_redirect_limit(chain$url, limits, urls)
  }
  url <- refusal$url
  # ssrfr withholds an address that it cannot read.
  if (!rlang::is_string(url) || is.na(url) || !grepl("^[a-z]+://", url)) {
    url <- chain$current
  }
  host <- if (is.na(refusal$host)) refused_host(url) else refusal$host
  url <- refused_source_ref(url)
  shown <- if (code %in% fetch_unreadable_reasons) {
    "The address %s cannot be read (%s)."
  } else {
    "The request for %s was refused (%s)."
  }
  why <- refusal_text(code, host, refusal$address)
  abort(
    sprintf(shown, url, why),
    class = "sitemapr_ssrf_blocked",
    reason = code,
    host = host,
    address = refusal$address,
    url = url,
    status = NA_integer_,
    hop = refusal$hop
  )
}

fetch_abort_body_ceiling <- function(chain, limits, status, observed) {
  abort(
    sprintf(
      paste(
        "The body of %s is larger than the limit of %.0f bytes, and was",
        "discarded. To read more, raise `max_bytes` with fetch_limits()."
      ),
      failed_at(chain),
      as.numeric(limits$max_bytes)
    ),
    class = "sitemapr_body_ceiling",
    url = failed_url(chain),
    status = status,
    max_bytes = as.numeric(limits$max_bytes),
    bytes_read = if (is.numeric(observed)) as.numeric(observed) else NA_real_
  )
}

# What is wrong with an answer whose body ssrfr could not decode, after the
# words that name it. ssrfr reads a body that is plain or gzip (its ADR 0010),
# and does not say which of these faults it was. An ssrfr from before its #40
# gives no status, and then the text has none.
undecoded_text <- function(status) {
  sprintf(
    paste0(
      "%s cannot be decoded: its Content-Encoding header is wrong, or its ",
      "data is damaged or in a form that is not read"
    ),
    if (is.na(status)) "" else sprintf(" (HTTP %d)", status)
  )
}

# About the hop that failed, not about the address the chain started from.
fetch_abort_content_coding <- function(chain, failure) {
  url <- refused_source_ref(chain$current)
  status <- failure_status(failure)
  abort(
    sprintf("The answer for %s%s.", url, undecoded_text(status)),
    class = c("sitemapr_content_coding", "sitemapr_transport_error"),
    url = url,
    cause = failure$cause,
    status = status
  )
}

# Re-raise an ssrfr failure (SITE-nqjznbyx, Mapping): a body over
# `max_response_size` as `sitemapr_body_ceiling`, a header section over
# ssrfr's limits (its field count or bytes) as `sitemapr_header_ceiling`, the
# `timeout` cause as `sitemapr_timeout` (FETCH_TIMEOUT), a body that does not
# fit its Content-Encoding as `sitemapr_content_coding`, and every other cause
# as `sitemapr_transport_error` (FETCH_FAILED, as are the header ceiling and the
# content coding).
fetch_abort_failure <- function(failure, chain, limits) {
  cause <- failure$cause
  detail <- failure$detail
  if (identical(cause, "response-too-large")) {
    if (!identical(detail$check, "header")) {
      fetch_abort_body_ceiling(
        chain,
        limits,
        failure_status(failure),
        detail$observed_bytes
      )
    }
    limit <- if (is.character(detail$limit)) detail$limit else NA_character_
    abort(
      sprintf(
        "The response from %s exceeded the header limit (%s); refused.",
        failed_at(chain),
        limit
      ),
      class = c("sitemapr_header_ceiling", "sitemapr_transport_error"),
      url = failed_url(chain),
      status = NA_integer_,
      cause = cause,
      limit = limit
    )
  }
  if (identical(cause, "timeout")) {
    # No address of the host answered, each in its own time.
    silent <- identical(detail$check, "failover-exhausted")
    after <- if (silent) chain$ssrf$connect_timeout else limits$timeout
    abort(
      sprintf(
        if (silent) {
          "Request to %s timed out: no connection within %s s."
        } else {
          "Request to %s timed out after %s s."
        },
        failed_at(chain),
        format(after)
      ),
      class = "sitemapr_timeout",
      url = failed_url(chain),
      status = NA_integer_,
      timeout = after,
      cause = cause
    )
  }
  if (is_undecoded(failure)) {
    fetch_abort_content_coding(chain, failure)
  }
  abort(
    sprintf(
      "Request to %s failed at the connection level (%s).",
      failed_at(chain),
      cause
    ),
    class = "sitemapr_transport_error",
    url = failed_url(chain),
    status = NA_integer_,
    cause = cause
  )
}

fetch_chain_raise <- function(result, chain) {
  if (inherits(result, "ssrfr_refusal")) {
    fetch_abort_refusal(result, chain, chain$limits)
  }
  if (inherits(result, "ssrfr_failure")) {
    fetch_abort_failure(result, chain, chain$limits)
  }
  NULL
}

# Follow one redirect chain from `url` through ssrfr, one hop at a time, and
# return what fetch_chain_outcome() makes of it.
fetch_chain <- function(
  url,
  limits,
  user_agent,
  policy = request_policy(),
  throttle_state = NULL,
  origin_url = url
) {
  chain <- fetch_chain_start(url, limits, user_agent, policy, origin_url)
  while (is.null(chain$done)) {
    if (chain$wait > 0) {
      retry_sleep(chain$wait)
    }
    chain <- fetch_chain_prepare(chain)
    if (inherits(chain$prepared, "ssrfr_binding") && !is.null(throttle_state)) {
      chain$host <- throttle_host_key(chain$current)
      throttle_wait(throttle_state, chain$host)
    }
    start <- if (!is.null(throttle_state)) clock_now(throttle_state)
    result <- fetch_chain_hop(chain)
    chain_reserve(chain, start, throttle_state)
    chain <- fetch_chain_settle(chain, result)
  }
  fetch_chain_outcome(chain)
}

# The terminal response of a finished chain with the chain's facts: `final_url`
# (the last hop's URL), `redirect_chain` (every URL before it), `hops`,
# `elapsed`, whether a login of its plan was `dropped` on the way, and
# `held_back`. A refusal or failure is raised as its classed condition, with the
# `hops` that were answered before it and the addresses it went to as `way`.
# Either way the call's log gets the sites whose headers were held back.
fetch_chain_outcome <- function(chain) {
  log_chain_headers(chain$policy, chain$home, chain$sites, chain$sent)
  if (inherits(chain$done, "condition")) {
    chain$done$hops <- chain$hops
    chain$done$way <- vapply(
      c(chain$chain, chain$current),
      refused_source_ref,
      "",
      USE.NAMES = FALSE
    )
    stop(chain$done)
  }
  list(
    response = chain$done,
    final_url = chain$current,
    redirect_chain = chain$chain,
    hops = chain$hops,
    elapsed = chain$used,
    dropped = fetch_plan_has_credentials(chain$request) && !chain$login,
    held_back = chain$withheld
  )
}

# The record, in a list, of a hop whose body went over `max_bytes` or could not
# be decoded: it still arrived, with the status ssrfr observed. Any other
# failure has none, nor has a body that could not be decoded from an ssrfr that
# gives no status.
fetch_answered_hop <- function(result, url) {
  status <- failure_status(result)
  too_large <- identical(result$cause, "response-too-large") &&
    !identical(result$detail$check, "header")
  if (!too_large && (!is_undecoded(result) || is.na(status))) {
    return(list())
  }
  list(page_hop_record(url, status, NA_character_))
}

# Whether an answer arrived whose body ssrfr could not decode.
is_undecoded <- function(result) {
  inherits(result, "ssrfr_failure") &&
    identical(result$detail$check, "content-coding")
}

# The HTTP status of the answer that a failure is about, or NA.
failure_status <- function(failure) {
  status <- failure$detail$status
  if (is.numeric(status)) as.integer(status)[1L] else NA_integer_
}

# An error answer, such as a 404, whose body could not be decoded, as that
# answer without a body: nothing reads the body of an error. It has no headers
# either, as ssrfr gives none, so a retry waits as if there was no Retry-After.
# Any other `result` as it is.
fetch_error_answer <- function(result) {
  status <- failure_status(result)
  if (!is_undecoded(result) || is.na(status) || status < 400L) {
    return(result)
  }
  structure(
    list(status = status, headers = character(), body = raw()),
    class = "ssrfr_response"
  )
}

# The redirect past sitemapr's budget. A downgrade is refused first, by ssrfr,
# since safety outranks the cap; any other target is never prepared, and the
# chain aborts with the over-budget target last in `redirect_chain`.
fetch_chain_over_budget <- function(chain, next_url) {
  over <- c(chain$chain, chain$current, next_url)
  if (fetch_is_downgrade(chain$current, next_url)) {
    refused <- fetch_prepare_hop(
      chain$prepared$state$location,
      chain$ssrf,
      from = chain$prepared
    )
    if (!inherits(refused, "ssrfr_binding")) {
      chain$chain <- c(chain$chain, chain$current)
      chain$current <- next_url
      fetch_chain_raise(refused, chain)
    }
  }
  fetch_abort_redirect_limit(chain$url, chain$limits, over)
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

# Whether the first address of a fetch that ended with the condition `cnd` gave
# an answer: a redirect, or one that could not be used.
failure_answered <- function(cnd) {
  unusable <- c("sitemapr_header_ceiling", "sitemapr_content_coding")
  length(cnd$hops) > 0L || inherits(cnd, unusable)
}

# A connection-level failure of an inferred-https URL, or its redirect down to
# http, starts a new chain on http. Its origin stays the https URL, so the
# cleartext retry carries no credentials. Where a response arrived, the site
# answers over https, and the failure is re-raised: for a header ceiling, a
# content coding, and a redirect to an address that fails. So is any other
# failure, and any failure of an explicit https URL.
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
  down <- inherits(cnd, "sitemapr_scheme_downgrade")
  if (inferred && (down || !failure_answered(cnd))) {
    http_url <- sub("^https://", "http://", url_str, ignore.case = TRUE)
    rest <- known_rest(policy, http_url)
    if (!is.null(rest) && length(rest) <= limits$max_redirects) {
      return(known_target_record(url_str, c(http_url, rest)))
    }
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
#' fetch-metadata record (the 10-column contract from `source_metadata()`).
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
#'   is attached as a `"body"` attribute (a raw vector; off the 10-column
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
            "Held back from it, as another site led there: %s. If a header is",
            "no secret, you can name it in `carry` of request_policy(), which",
            "sends it to every site a call reaches."
          ),
          paste0("'", held_back, "'", collapse = ", ")
        )
      }
    ),
    collapse = " "
  )
}

# The warning about a status that is no success. It is one: the call goes on.
# Where it is about the submitted address, fetch_submitted() makes an error of
# it. An index child has its status in the result, so with `options(warn = 2)`,
# where R makes an error of the warning, the result is the same (#171).
warn_http_status <- function(status, url, out) {
  dropped <- isTRUE(out$dropped) && status %in% c(401L, 407L)
  cnd <- list(
    message = fetch_http_error_message(status, url, dropped, out$held_back),
    url = refused_source_ref(url),
    status = status,
    credentials_dropped = dropped,
    held_back = out$held_back
  )
  catch_error(
    rlang::inject(warn(!!!cnd, class = "sitemapr_http_warning")),
    function(e) NULL
  )
}

# The error for the submitted address. `cnd` is that warning.
abort_http_status <- function(cnd) {
  abort(
    cnd$message,
    class = "sitemapr_http_error",
    url = cnd$url,
    status = cnd$status,
    credentials_dropped = cnd$credentials_dropped,
    held_back = cnd$held_back
  )
}

# Build the terminal one-row source_metadata() record from a chain's terminal
# response. A non-2xx status additionally raises a `sitemapr_http_warning`
# warning (the record still carries the status and error_class). The raw
# `body` rides along as a "body" attribute (off the 10-column contract) so the
# parse entry point (R/read-sitemap.R) can dispatch without a second fetch. An
# empty body on a 2xx response still sniffs (to "empty"); on a non-2xx it
# stays NA.
#
# A chain that ended at a known address has a record without an answer, whose
# `final_url` is the document's (led_to_known()).
fetch_terminal_record <- function(out, url) {
  resp <- out$response
  if (inherits(resp, "sitemapr_known_target")) {
    chain <- c(out$redirect_chain, out$final_url)
    return(known_target_record(url, chain, out$elapsed))
  }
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
    warn_http_status(status, final_url, out)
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

# The record of a fetch of `url` that ended at a known address. `chain` is the
# way there, with the address of the document last.
known_target_record <- function(url, chain, took = 0) {
  rec <- source_metadata(
    requested_url = url,
    final_url = chain[[length(chain)]],
    redirect_chain = chain,
    timing = took
  )
  attr(rec, "known") <- TRUE
  rec
}

led_to_known <- function(rec) {
  isTRUE(attr(rec, "known"))
}

# ---- one index child ---------------------------------------------------------

# One index child's fetch: a one-row source_metadata() record, or the
# condition that aborted it. A refusal by the fetch policy is reported as
# refused (ADR-013 §3); any other abort (a URL ssrfr could not parse, the
# redirect limit, a transport failure, a timeout, the body ceiling) as
# unfetchable, with the code fetch_failure_code() gives the condition
# (SITE-dmpiqaum). fetch_index_child() raises an internal error. The caller's
# time limit is not about the child and ends the call at once.
#
# `chain` is the child's finished chain when it was fetched ahead of its turn
# (fetch_rounds()). Its warning, its record and its note come only now, as when
# the child is fetched at its turn.
fetch_child_source <- function(
  url,
  limits,
  user_agent,
  policy = request_policy(),
  throttle_state = NULL,
  chain = NULL
) {
  catch_error(
    with_phase(
      "fetch",
      url,
      if (is.null(chain)) {
        fetch_source(
          url,
          limits = limits,
          user_agent = user_agent,
          policy = policy,
          throttle_state = throttle_state
        )
      } else {
        chain <- fetch_chain_cut(chain)
        fetch_terminal_record(fetch_chain_outcome(chain), url)
      }
    ),
    identity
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
#   * returns the record of EVERY hop (url + status + resolved Location), so the
#     redirect CHAIN survives (not just a counter);
#   * keeps the terminal response's headers with REPEATED field values intact
#     (multiple X-Robots-Tag / Link lines all survive);
#   * reads the whole body under the 500 MB ceiling, then TRUNCATES-AND-RETAINS
#     it at `page_body_cap`, so head-region facts remain usable (SITE-nqjznbyx,
#     N3);
#   * classifies nothing itself — it returns raw terminal facts (or lets a
#     classed abort propagate) and page-fetch.R maps them to an evidence_status.
# When a hop aborts (SSRF / redirect budget), the condition has the hops
# performed so far in its field `hops`.

# One captured hop record: the requested url, the HTTP status, and the resolved
# redirect Location (NA when the response is terminal, i.e. not a followed 3xx),
# without a login that the server put into it, as conditions carry the record.
page_hop_record <- function(url, status, location) {
  list(
    url = as.character(url)[[1L]],
    status = as.integer(status)[[1L]],
    location = refused_source_ref(as.character(location)[[1L]])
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
    hops = out$hops,
    terminal_headers = as.list(resp$headers),
    body = body,
    truncated = truncated
  )
}

# The redirect loop for page inspection: fetch_chain() with its hops. A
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
  policy = request_policy(),
  throttle_state = NULL
) {
  out <- fetch_chain(
    url,
    limits,
    user_agent,
    policy = policy,
    throttle_state = throttle_state,
    origin_url = url
  )
  page_fetch_terminal(out, page_body_cap)
}
