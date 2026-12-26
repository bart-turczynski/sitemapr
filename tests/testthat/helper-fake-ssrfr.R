# A fake at the ssrfr boundary (SITE-xxfycdgc; pattern: robotstxtr 7d02e1c
# helper-fake-ssrfr.R). The fetch engine (R/fetch.R) reaches ssrfr only
# through fetch_prepare_hop(), fetch_hop() and fetch_hops(); setup-fake-ssrfr.R
# replaces those for the whole suite with a bridge: while an httr2 mock is
# active (httr2::local_mocked_responses()), each hop is served by that mock
# through the fake below, with no network and no DNS; with no mock, the real
# ssrfr runs. So the suite's scripted servers keep working, and a test that
# wants ssrfr's own wire behavior uses a loopback server with
# local_loopback_policy().
#
# What the fake keeps from ssrfr, so the loop sees what it would see live:
# - every hop is checked by ssrfr itself, through ssrf_inspect_url() at layer
#   L0 under the engine's real policy: scheme, userinfo, port, parse, address
#   literals, metadata names, and the downgrade of an https hop's redirect.
#   A name is not resolved, so "https://example.com/" passes.
# - a relative Location is resolved against the previous hop (WHATWG), and
#   the fragment dropped, as the binding's `url` is.
# - the request plan is inherited on a redirect; a hop to another origin keeps
#   only the header fields the plan's `carry` names, and nothing dropped is
#   restored.
# - the binding records the status, the Location and the Location count; a 3xx
#   past the policy's `max_redirects` is the "redirect-limit" refusal, and a
#   body over `max_response_size` the "response-too-large" failure with
#   `check = "decoded-bytes"`, its status and the bytes observed.
# - the binding says when the hop started, at once, as `state$started`, and what
#   it took, nothing, as `state$elapsed` less `budget$elapsed`. A test that
#   counts time sets both.
# - a mock that raises `httr2_timeout` is the "timeout" failure, and one that
#   raises any other `httr2_failure` the "connect-failed" failure.
#
# The mock sees an httr2 request for the hop's URL, carrying the policy's
# User-Agent and the hop's plan headers, so `req$url` and `req$headers` read
# as they did when httr2 performed the request.

fake_outcome <- function(token, hop, url, detail, class) {
  structure(
    c(
      token,
      list(
        hop = as.integer(hop),
        host = NA_character_,
        address = NA_character_,
        url = url,
        detail = detail
      )
    ),
    class = c(class, "ssrfr_outcome")
  )
}

fake_failure <- function(cause, ..., hop = 1L, url = NA_character_) {
  fake_outcome(list(cause = cause), hop, url, list(...), "ssrfr_failure")
}

fake_refusal <- function(code, ..., hop = 1L, url = NA_character_) {
  fake_outcome(list(code = code), hop, url, list(...), "ssrfr_refusal")
}

# What rurl and ssrfr say about a hop, which depends on these values only. It
# takes 80 ms, and long redirect chains ask for the same hops again and again.
fake_verdicts <- new.env(parent = emptyenv())
fake_verdict <- function(url, base, policy) {
  key <- rlang::hash(list(url, base, policy))
  if (is.null(fake_verdicts[[key]])) {
    code <- ssrfr::ssrf_inspect_url(url, policy, base = base)$code
    # A Location that is not UTF-8 is refused, and rurl cannot read it.
    target <- if (is.null(base) || !validUTF8(url)) {
      url
    } else {
      rurl::resolve_url(
        url,
        base,
        url_standard = "whatwg",
        output = "serialized"
      )
    }
    fake_verdicts[[key]] <- list(target = target, code = code)
  }
  fake_verdicts[[key]]
}

# A refused address as ssrfr gives it: without its login, or not at all.
fake_shown_url <- function(url) {
  known <- validUTF8(url) &&
    url_parse_usable(parse_url_adapter(url)$parse_status)
  if (!known) {
    return("<withheld: not a parseable URL>")
  }
  sub("^([a-z]+://)[^/?#]*@", "\\1", url)
}

fake_prepare_hop <- function(url, policy, request = NULL, from = NULL) {
  base <- if (is.null(from)) NULL else from$url
  hop <- if (is.null(from)) 1L else from$hop + 1L
  verdict <- fake_verdict(url, base, policy)
  target <- verdict$target
  if (!is.na(verdict$code)) {
    shown <- fake_shown_url(target)
    return(fake_refusal(verdict$code, hop = hop, url = shown))
  }
  plan <- request
  if (!is.null(from)) {
    plan <- from$request
    # ssrfr takes a host with a dot at its end for the same host.
    bare <- function(x) {
      sub("^([a-z]+://[^/:]+)[.](?=[/:]|$)", "\\1", x, perl = TRUE)
    }
    if (!fetch_same_origin(bare(target), bare(from$url))) {
      kept <- ascii_lower(names(plan$headers)) %in% ascii_lower(plan$carry)
      plan <- if (any(kept)) {
        list(headers = plan$headers[kept], carry = plan$carry)
      } else {
        list()
      }
    }
  }
  state <- new.env(parent = emptyenv())
  state$status <- NULL
  state$location <- NULL
  state$location_count <- NULL
  state$elapsed <- 0
  state$started <- NULL
  structure(
    list(
      hop = hop,
      url = sub("#.*$", "", target),
      policy = policy,
      request = plan,
      budget = list(elapsed = 0),
      state = state
    ),
    class = "ssrfr_binding"
  )
}

# The httr2 request the mock is shown for one fake hop.
fake_httr2_request <- function(binding) {
  req <- httr2::request(binding$url)
  req <- httr2::req_user_agent(req, binding$policy$user_agent)
  headers <- binding$request$headers
  if (length(headers)) {
    req <- do.call(httr2::req_headers, c(list(req), as.list(headers)))
  }
  req
}

# An httr2 response as an ssrfr response: status, lowercase-named headers (a
# repeated field stays repeated), a value that is not UTF-8 marked as bytes, and
# the raw body.
fake_from_httr2 <- function(resp) {
  headers <- httr2::resp_headers(resp)
  values <- vapply(headers, toString, "")
  names(values) <- ascii_lower(names(headers))
  Encoding(values)[!validUTF8(values)] <- "bytes"
  body <- if (httr2::resp_has_body(resp)) httr2::resp_body_raw(resp) else raw()
  structure(
    list(status = as.integer(resp$status_code), headers = values, body = body),
    class = "ssrfr_response"
  )
}

fake_hop_fetch <- function(binding, mock) {
  binding$state$started <- 0
  binding$state$elapsed <- 0
  req <- fake_httr2_request(binding)
  resp <- tryCatch(
    mock(req),
    httr2_timeout = function(cnd) {
      fake_failure("timeout", check = "transport", hop = binding$hop)
    },
    httr2_failure = function(cnd) {
      fake_failure("connect-failed", hop = binding$hop)
    }
  )
  if (inherits(resp, "ssrfr_outcome")) {
    return(resp)
  }
  if (is.null(resp)) {
    stop("fake ssrfr: the httr2 mock returned no response for ", binding$url)
  }
  res <- fake_from_httr2(resp)
  binding$state$status <- res$status
  if (res$status >= 300L && res$status <= 399L) {
    if (binding$hop - 1L >= binding$policy$max_redirects) {
      return(fake_refusal("redirect-limit", hop = binding$hop))
    }
    locations <- unname(res$headers[names(res$headers) == "location"])
    binding$state$location_count <- length(locations)
    if (length(locations) == 1L) {
      binding$state$location <- locations[[1L]]
    }
  }
  if (length(res$body) > binding$policy$max_response_size) {
    return(fake_failure(
      "response-too-large",
      check = "decoded-bytes",
      limit = "max_response_size",
      status = res$status,
      observed_bytes = length(res$body),
      hop = binding$hop
    ))
  }
  res
}

# The active httr2 mock, a function(req) (httr2::local_mocked_responses()
# stores a list of responses as one), or NULL.
fake_active_mock <- function() {
  getOption("httr2_mock", NULL)
}

# No test goes online: without a mock, only a URL that names an address, and no
# host to look up, reaches the real ssrfr. It refuses all but the loopback ones
# that a test opens (local_loopback_policy()). So does a URL that ssrfr refuses
# as it is written.
fake_refuse_online <- function(url, policy) {
  host <- sub("^[a-z]+://([^/?#]*@)?([^/?#]*).*$", "\\2", ascii_lower(url))
  address <- grepl("^(\\[.*\\]|[0-9.]+|localhost)(:[0-9]*)?$", host)
  if (address || !grepl("^https?://", ascii_lower(url))) {
    return(invisible())
  }
  if (is.na(fake_verdict(url, NULL, policy)$code)) {
    stop("a test tried to go online: ", url)
  }
}

# The bridge setup-fake-ssrfr.R installs: the fake while an httr2 mock is
# active, the real ssrfr otherwise.
bridge_prepare_hop <- function(url, policy, request = NULL, from = NULL) {
  if (inherits(from, "ssrfr_binding") && !is.environment(from)) {
    return(fake_prepare_hop(url, policy, request, from))
  }
  if (is.null(from) && !is.null(fake_active_mock())) {
    return(fake_prepare_hop(url, policy, request, from))
  }
  if (is.null(from)) {
    fake_refuse_online(url, policy)
  }
  ssrfr::ssrf_prepare_hop(url, policy, request = request, from = from)
}

bridge_fetch <- function(binding) {
  if (is.environment(binding)) {
    return(ssrfr::ssrf_fetch(binding))
  }
  mock <- fake_active_mock()
  if (is.null(mock)) {
    stop("fake ssrfr: a fake binding was fetched with no httr2 mock active")
  }
  fake_hop_fetch(binding, mock)
}

# A batch of fakes runs one hop after the other, in the order that
# permute_completion_order() sets, and tells local_inflight_probe() how many
# hops ssrfr would have had in flight. The outcomes come in the order of `hops`.
# The real ssrfr runs a batch of real bindings as it is.
bridge_fetch_hops <- function(hops, max_active) {
  if (any(vapply(hops, is.environment, logical(1)))) {
    return(ssrfr::ssrf_fetch_batch(hops, max_active = max_active))
  }
  stopifnot(max_active >= 1, max_active <= 100)
  bound <- which(vapply(hops, inherits, logical(1), "ssrfr_binding"))
  probe <- getOption("sitemapr.inflight_probe")
  if (!is.null(probe)) {
    probe$peak <- max(probe$peak, min(length(bound), max_active))
  }
  hops[bound] <- fake_in_order(hops[bound], bridge_fetch)
  hops
}

# lapply(), with the elements of `x` taken in the order of the option
# `sitemapr.completion_order`. It may name positions that a batch doesn't have,
# and what it leaves out comes last.
fake_in_order <- function(x, f) {
  order <- intersect(getOption("sitemapr.completion_order"), seq_along(x))
  for (i in c(order, setdiff(seq_along(x), order))) {
    x[[i]] <- f(x[[i]])
  }
  x
}

# Reopen loopback on `ports` in the ssrfr policy the engine builds, for a test
# that fetches a local server through the real ssrfr (ssrf_fetch()'s
# documented testing advice). Test-scoped: a caller would list the range in
# `fetch_allow_ranges`, but only this restricts the ports. The request policy's
# safety level still decides the downgrade.
local_loopback_policy <- function(ports, env = parent.frame()) {
  testthat::local_mocked_bindings(
    fetch_ssrf_policy = function(
      limits,
      user_agent,
      total = fetch_total_timeout(limits$timeout),
      policy = NULL
    ) {
      ssrfr::ssrf_policy(
        allow_ports = ports,
        allow_ranges = "127.0.0.0/8",
        max_redirects = as.integer(limits$max_redirects) + 1L,
        connect_timeout = total,
        total_timeout = total,
        max_response_size = max(1, as.numeric(limits$max_bytes)),
        user_agent = user_agent,
        allow_downgrade = identical(policy_safety_level(policy), "crawler")
      )
    },
    .env = env
  )
}

# The port of a loopback webfakes URL.
loopback_port <- function(url) {
  as.integer(sub("^http://127\\.0\\.0\\.1:([0-9]+)/.*$", "\\1", url))
}

# A recorder for the propagation tests (replacing the removed `prepare` spy):
# spy_policy() marks a request policy with one header, and local_policy_spy()
# records the URL of every hop whose request plan carries it. Returns the sink;
# `sink$urls` lists the hop URLs in order.
spy_policy <- function(...) {
  request_policy(headers = list("X-Sitemapr-Spy" = "1"), ...)
}

local_policy_spy <- function(env = parent.frame()) {
  sink <- new.env(parent = emptyenv())
  sink$urls <- character(0)
  testthat::local_mocked_bindings(
    fetch_prepare_hop = function(url, policy, request = NULL, from = NULL) {
      binding <- bridge_prepare_hop(url, policy, request, from)
      if (!inherits(binding, "ssrfr_outcome")) {
        headers <- binding$request$headers
        if ("X-Sitemapr-Spy" %in% names(headers)) {
          sink$urls <- c(sink$urls, binding$url)
        }
      }
      binding
    },
    .env = env
  )
  sink
}
