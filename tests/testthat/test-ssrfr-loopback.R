# Real redirects through the installed ssrfr (ADR-013 §6, SITE-xxfycdgc).
#
# Everything else in the suite fetches through the fake ssrfr in
# helper-fake-ssrfr.R. Here no httr2 mock is active, so the bridge hands every
# hop to the real ssrf_prepare_hop() and ssrf_fetch(), which connect to two
# webfakes servers on loopback. local_loopback_policy() reopens 127.0.0.0/8 on
# their two ports for the test only; nothing in the package can.
#
# Two servers give two origins (same host, different ports). Each handler
# writes what it received into the redirect it answers with, or into the body,
# so the test reads what crossed each hop from the client side.

skip_on_cran()

loopback_app <- function() {
  app <- webfakes::new_app()
  # Origin A, first hop: send the caller to origin B, saying which caller
  # headers arrived here. `next_url` already carries a query.
  app$get("/start", function(req, res) {
    target <- sprintf(
      "%s&auth=%s&xenv=%s",
      req$query$next_url,
      if (is.null(req$get_header("Authorization"))) "none" else "sent",
      if (is.null(req$get_header("X-Env"))) "none" else "sent"
    )
    res$redirect(target, status = 302L)
  })
  # Origin B: send the caller back to origin A, passing on what A and B saw.
  app$get("/hop", function(req, res) {
    target <- sprintf(
      "%s?a_auth=%s&a_xenv=%s&b_auth=%s&b_xenv=%s",
      req$query$back_url,
      req$query$auth,
      req$query$xenv,
      if (is.null(req$get_header("Authorization"))) "none" else "sent",
      if (is.null(req$get_header("X-Env"))) "none" else "sent"
    )
    res$redirect(target, status = 301L)
  })
  # Origin A again: report everything, and what arrived here.
  app$get("/back", function(req, res) {
    res$set_type("text/plain")
    res$send(sprintf(
      "a_auth=%s a_xenv=%s b_auth=%s b_xenv=%s back_auth=%s ua=%s",
      req$query$a_auth,
      req$query$a_xenv,
      req$query$b_auth,
      req$query$b_xenv,
      if (is.null(req$get_header("Authorization"))) "none" else "sent",
      req$get_header("User-Agent")
    ))
  })
  # A character set in the wrong header field.
  app$get("/coding", function(req, res) {
    res$set_header("Content-Encoding", "UTF-8")
    res$send("https://example.com/a")
  })
  app$get("/to-coding", function(req, res) {
    res$redirect(req$query$next_url, status = 302L)
  })
  app$get("/when", function(req, res) {
    res$send(sprintf("%.3f", as.numeric(Sys.time())))
  })
  app$get("/loop", function(req, res) {
    res$redirect("/loop", status = 302L)
  })
  app
}

test_that("a refused loopback URL is refused by the real ssrfr", {
  skip_if_not_installed("webfakes")
  a <- webfakes::local_app_process(loopback_app())
  cnd <- rlang::catch_cnd(
    fetch_source(a$url("/start")),
    classes = "sitemapr_ssrf_blocked"
  )
  expect_s3_class(cnd, "sitemapr_ssrf_blocked")
  expect_identical(cnd$reason, "loopback")
})

test_that("credentials cross no origin and are not restored (real ssrfr)", {
  skip_if_not_installed("webfakes")
  a <- webfakes::local_app_process(loopback_app())
  b <- webfakes::local_app_process(loopback_app())
  local_loopback_policy(c(loopback_port(a$url("/")), loopback_port(b$url("/"))))

  encode <- function(x) utils::URLencode(x, reserved = TRUE, repeated = TRUE)
  back_url <- a$url("/back")
  hop_url <- paste0(b$url("/hop"), "?back_url=", encode(back_url))
  start <- paste0(a$url("/start"), "?next_url=", encode(hop_url))
  policy <- request_policy(
    auth = request_auth_bearer("s3cret-token"),
    headers = list("X-Env" = "staging")
  )

  rec <- fetch_source(start, user_agent = "sitemapr-test/1", policy = policy)

  expect_identical(rec$status, 200L)
  expect_length(rec$redirect_chain[[1L]], 3L)
  expect_true(startsWith(rec$final_url, back_url))
  expect_identical(
    rawToChar(attr(rec, "body")),
    paste(
      # Origin A's first hop carries the policy's credentials and headers.
      "a_auth=sent a_xenv=sent",
      # Origin B gets neither.
      "b_auth=none b_xenv=none",
      # Back on origin A, the credentials are not restored (ADR-013 §6).
      "back_auth=none",
      "ua=sitemapr-test/1"
    )
  )
})

test_that("a header named in carry crosses origins (real ssrfr)", {
  skip_if_not_installed("webfakes")
  a <- webfakes::local_app_process(loopback_app())
  b <- webfakes::local_app_process(loopback_app())
  local_loopback_policy(c(loopback_port(a$url("/")), loopback_port(b$url("/"))))

  encode <- function(x) utils::URLencode(x, reserved = TRUE, repeated = TRUE)
  hop_url <- paste0(b$url("/hop"), "?back_url=", encode(a$url("/back")))
  start <- paste0(a$url("/start"), "?next_url=", encode(hop_url))
  policy <- request_policy(
    auth = request_auth_bearer("s3cret-token"),
    headers = list("X-Env" = "staging"),
    carry = "X-Env"
  )

  rec <- fetch_source(start, user_agent = "sitemapr-test/1", policy = policy)
  body <- rawToChar(attr(rec, "body"))
  expect_match(body, "b_auth=none b_xenv=sent", fixed = TRUE)
  expect_match(body, "back_auth=none", fixed = TRUE)
})

test_that("the redirect limit keeps the chain (real ssrfr)", {
  skip_if_not_installed("webfakes")
  a <- webfakes::local_app_process(loopback_app())
  local_loopback_policy(loopback_port(a$url("/")))

  cnd <- rlang::catch_cnd(
    fetch_source(a$url("/loop"), limits = fetch_limits(max_redirects = 2L)),
    classes = "sitemapr_redirect_limit"
  )
  expect_s3_class(cnd, "sitemapr_redirect_limit")
  expect_identical(cnd$max_redirects, 2L)
  # The first URL, the two redirects that were followed, and the target past
  # the limit.
  expect_length(cnd$redirect_chain, 4L)
})

test_that("a wrong Content-Encoding names the server that sent it", {
  skip_if_not_installed("webfakes")
  a <- webfakes::local_app_process(loopback_app())
  b <- webfakes::local_app_process(loopback_app())
  local_loopback_policy(c(loopback_port(a$url("/")), loopback_port(b$url("/"))))
  bad <- b$url("/coding")
  fetched <- function(url) {
    rlang::catch_cnd(fetch_source(url), classes = "sitemapr_transport_error")
  }
  direct <- fetched(bad)
  # An ssrfr from before its #40 says less, and then so does sitemapr.
  skip_if_not(identical(direct$status, 200L), "this ssrfr gives no status")
  cnd <- fetched(paste0(a$url("/to-coding"), "?next_url=", bad))
  expect_s3_class(cnd, "sitemapr_content_coding")
  expect_identical(cnd$url, bad)
  expect_match(conditionMessage(cnd), bad, fixed = TRUE)
  expect_length(cnd$hops, 2L)
})

# Not skipped for an ssrfr that does not say when a hop started (its #43): the
# throttle would keep no gap with it.
test_that("a slow connection leaves the whole gap between arrivals (#142)", {
  skip_if_not_installed("webfakes")
  a <- webfakes::local_app_process(loopback_app())
  local_loopback_policy(loopback_port(a$url("/")))
  fetch <- fetch_hop
  took <- fetch_hop_took
  # The first request leaves 0.4 seconds after its hop started, as when a name
  # has a dead address in front. ssrfr would count that time to the hop.
  slow <- new.env(parent = emptyenv())
  slow$next_one <- 0.4
  local_mocked_bindings(
    fetch_hop = function(hop) {
      # A busy machine sleeps longer than it is told.
      called <- Sys.time()
      Sys.sleep(slow$next_one)
      slow$next_one <- 0
      slow$this_one <- as.numeric(Sys.time()) - as.numeric(called)
      fetch(hop)
    },
    fetch_hop_took = function(hop) took(hop) + slow$this_one
  )
  state <- throttle_state_new(request_throttle(min_interval = 0.6))
  arrived <- vapply(
    1:2,
    function(i) {
      rec <- fetch_source(a$url("/when"), throttle_state = state)
      as.numeric(rawToChar(attr(rec, "body")))
    },
    0
  )
  # Counted from the start of the hop, the gap would be 0.2.
  expect_gte(diff(arrived), 0.5)
})

test_that("a silent first address leaves time for the next one", {
  # The system accepts the connection, and nobody answers the TLS handshake.
  port <- 20000L + Sys.getpid() %% 10000L
  listener <- serverSocket(port)
  withr::defer(close(listener))
  local_mocked_bindings(
    dep_nslookup = function(query) c("127.0.0.1", "127.0.0.2"),
    .package = "ssrfr"
  )
  policy <- request_policy(fetch_allow_ranges = "127.0.0.0/8")
  limits <- fetch_limits(timeout = 4)
  ssrf <- fetch_ssrf_policy(limits, "sitemapr-test/1", policy = policy)
  url <- sprintf("https://two.test:%d/", port)
  hop <- ssrfr::ssrf_prepare_hop(url, ssrf, request = list())
  failure <- ssrfr::ssrf_fetch(hop)
  expect_identical(failure$cause, "timeout")
  tried <- sub(" .*", "", failure$detail$attempts)
  expect_identical(tried, c("127.0.0.1", "127.0.0.2"))
})

test_that("a host that never lets us in is said to be that", {
  at <- "https://a.test/s.xml"
  ssrf <- fetch_ssrf_policy(fetch_limits(timeout = 12), "sitemapr-test/1")
  chain <- list(url = at, current = at, ssrf = ssrf)
  silent <- fake_failure("timeout", check = "failover-exhausted")
  cnd <- rlang::catch_cnd(fetch_abort_failure(silent, chain, fetch_limits()))
  expect_s3_class(cnd, "sitemapr_timeout")
  expect_match(conditionMessage(cnd), "no connection within 6 s")
  expect_identical(cnd$timeout, 6)
})
