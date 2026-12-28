# Offline tests for the fetch engine (R/fetch.R), which fetches every hop
# through ssrfr (ADR-013).
#
# Each hop is served by httr2's native mocking (httr2::local_mocked_responses /
# response()) through the fake ssrfr in helper-fake-ssrfr.R, which still checks
# every URL with ssrfr's own ssrf_inspect_url(); the real network is never hit,
# so the suite is CRAN-safe. A URL refused before any request runs through the
# real ssrfr. test-ssrfr-loopback.R runs real redirects through it.

# A small helper: a 200 response carrying the given raw body + content type.
# httr2 serves the mocked responses (Suggests).
skip_if_not_installed("httr2")

mock_ok <- function(
  url = "https://example.com/sitemap.xml",
  body = charToRaw("<?xml version=\"1.0\"?><urlset/>"),
  content_type = "application/xml; charset=UTF-8"
) {
  httr2::response(
    status_code = 200,
    url = url,
    headers = list("Content-Type" = content_type),
    body = body
  )
}

# A 3xx response carrying a Location header (manual-redirect input).
mock_redirect <- function(url, location, status = 301L) {
  httr2::response(
    status_code = status,
    url = url,
    headers = list(Location = location)
  )
}

# ---- SSRF: initial URL -------------------------------------------------------

test_that("a loopback initial URL aborts before any network call", {
  state <- new.env(parent = emptyenv())
  state$called <- FALSE
  httr2::local_mocked_responses(function(req) {
    state$called <- TRUE
    mock_ok()
  })

  expect_error(
    fetch_source("http://127.0.0.1/sitemap.xml"),
    class = "sitemapr_ssrf_blocked"
  )
  expect_false(state$called)
})

test_that("the SSRF abort carries the reason and rejected url", {
  cnd <- rlang::catch_cnd(
    fetch_source("http://10.0.0.1/sitemap.xml"),
    classes = "sitemapr_ssrf_blocked"
  )
  expect_identical(cnd$reason, "private")
  expect_identical(cnd$url, "http://10.0.0.1/sitemap.xml")
})

test_that("the cloud-metadata endpoint is rejected with its reason", {
  cnd <- rlang::catch_cnd(
    fetch_source("http://169.254.169.254/latest/meta-data/"),
    classes = "sitemapr_ssrf_blocked"
  )
  expect_identical(cnd$reason, "cloud-metadata")
})

# ---- SSRF: per-hop redirect re-check -----------------------------------------

test_that("a redirect to an RFC-1918 target aborts at the redirect hop", {
  httr2::local_mocked_responses(list(
    mock_redirect(
      "https://example.com/sitemap.xml",
      "https://192.168.1.10/internal.xml"
    )
  ))

  cnd <- rlang::catch_cnd(
    fetch_source("https://example.com/sitemap.xml"),
    classes = "sitemapr_ssrf_blocked"
  )
  expect_identical(cnd$reason, "private")
  # The reason identifies the REDIRECT target, not the initial URL.
  expect_identical(cnd$url, "https://192.168.1.10/internal.xml")
  expect_identical(cnd$hop, 2L)
})

test_that("ssrfr's new reason codes reach the condition", {
  # Embedded credentials and a non-http scheme are refused before any request.
  cnd <- rlang::catch_cnd(
    fetch_source("https://user:pw@example.com/sitemap.xml"),
    classes = "sitemapr_ssrf_blocked"
  )
  expect_identical(cnd$reason, "userinfo")
  cnd <- rlang::catch_cnd(
    fetch_source("http://[ff02::1]/sitemap.xml"),
    classes = "sitemapr_ssrf_blocked"
  )
  expect_identical(cnd$reason, "multicast")
})

# ---- Downgrade (ADR-013 §3: strict refuses https -> http) --------------------

test_that("an https sitemap that redirects to http is refused", {
  httr2::local_mocked_responses(list(
    mock_redirect(
      "https://example.com/sitemap.xml",
      "http://example.com/sitemap.xml"
    )
  ))
  cnd <- rlang::catch_cnd(
    fetch_source("https://example.com/sitemap.xml"),
    classes = "sitemapr_scheme_downgrade"
  )
  # A downgrade is a refusal: every handler that reports a blocked fetch
  # catches it as one (ADR-013 §1).
  expect_s3_class(cnd, "sitemapr_ssrf_blocked")
  expect_identical(cnd$reason, "downgrade")
  expect_identical(cnd$from_url, "https://example.com/sitemap.xml")
  expect_identical(cnd$to_url, "http://example.com/sitemap.xml")
})

# ---- Removed options (ADR-013 §2) --------------------------------------------

test_that("the unguarded fetch options are gone", {
  expect_false("request_proxy" %in% getNamespaceExports("sitemapr"))
  expect_named(
    formals(request_policy),
    c(
      "headers",
      "auth",
      "retry",
      "throttle",
      "max_active",
      "carry",
      "safety_level",
      "fetch_allow_ranges"
    )
  )
  expect_false("ssrf_guard" %in% names(formals(probe_url)))
  expect_false("ssrf_guard" %in% names(formals(fetch_source)))
  expect_error(request_policy(proxy = "http://proxy.internal:3128"))
  expect_error(request_policy(tls = list(ssl_verifypeer = 0L)))
  expect_error(request_policy(prepare = function(req, ctx) req))
})

# ---- Redirects: within and over the limit ------------------------------------

test_that("4 redirects under a limit of 5 returns the final sitemap", {
  httr2::local_mocked_responses(list(
    mock_redirect("https://example.com/0", "https://example.com/1"),
    mock_redirect("https://example.com/1", "https://example.com/2"),
    mock_redirect("https://example.com/2", "https://example.com/3"),
    mock_redirect("https://example.com/3", "https://example.com/4"),
    mock_ok(url = "https://example.com/4")
  ))

  meta <- fetch_source(
    "https://example.com/0",
    limits = fetch_limits(max_redirects = 5L)
  )
  expect_identical(meta$status, 200L)
  expect_identical(meta$final_url, "https://example.com/4")
  # redirect_chain: 4 intermediate hops + the final URL.
  expect_length(meta$redirect_chain[[1L]], 5L)
})

test_that("6 redirects under a limit of 5 aborts with redirect_limit", {
  httr2::local_mocked_responses(list(
    mock_redirect("https://example.com/0", "https://example.com/1"),
    mock_redirect("https://example.com/1", "https://example.com/2"),
    mock_redirect("https://example.com/2", "https://example.com/3"),
    mock_redirect("https://example.com/3", "https://example.com/4"),
    mock_redirect("https://example.com/4", "https://example.com/5"),
    mock_redirect("https://example.com/5", "https://example.com/6"),
    mock_ok(url = "https://example.com/6")
  ))

  cnd <- rlang::catch_cnd(
    fetch_source(
      "https://example.com/0",
      limits = fetch_limits(max_redirects = 5L)
    ),
    classes = "sitemapr_redirect_limit"
  )
  expect_s3_class(cnd, "sitemapr_redirect_limit")
  expect_identical(cnd$max_redirects, 5L)
})

test_that("a 3xx without a Location header is treated as a terminal response", {
  # A redirect status with no Location is not follow-able: it falls through to
  # terminal handling and is recorded as a non-2xx response (with a warning).
  httr2::local_mocked_responses(list(
    httr2::response(status_code = 302L, url = "https://example.com/moved")
  ))

  meta <- NULL
  expect_warning(
    meta <- fetch_source("https://example.com/moved"),
    class = "sitemapr_http_warning"
  )
  expect_identical(meta$status, 302L)
  expect_identical(meta$error_class, "sitemapr_http_error")
})

# ---- The ssrfr policy (SITE-nqjznbyx, Mapping) -------------------------------

test_that("fetch_limits() maps onto the ssrfr policy", {
  policy <- fetch_ssrf_policy(
    fetch_limits(timeout = 30, max_redirects = 5L, max_bytes = 1024L),
    "mybot/1.0"
  )
  expect_s3_class(policy, "ssrfr_policy")
  # One redirect more than sitemapr's limit, so the over-budget 3xx arrives
  # as a response and sitemapr keeps the redirect chain.
  expect_identical(policy$max_redirects, 6)
  expect_identical(policy$total_timeout, 30)
  expect_identical(policy$max_response_size, 1024)
  expect_identical(policy$user_agent, "mybot/1.0")
  expect_identical(policy$allow_ports, 1:65535)
  # One address of a host may not take all the time there is (#162).
  expect_identical(policy$connect_timeout, 10)
  expect_false(policy$allow_downgrade)
})

test_that("the chain timeout rounds 0 and fractions up to whole seconds", {
  # ADR-013 §4: ssrfr takes a whole number of seconds of at least 1.
  expect_identical(fetch_total_timeout(0), 1)
  expect_identical(fetch_total_timeout(0.2), 1)
  expect_identical(fetch_total_timeout(2.5), 3)
  expect_identical(fetch_total_timeout(30), 30)
  policy <- fetch_ssrf_policy(fetch_limits(timeout = 0), "mybot/1.0")
  expect_identical(policy$total_timeout, 1)
})

test_that("each address of a host gets a part of the time limit", {
  each <- vapply(c(1, 3, 5, 6, 12, 30, 600), fetch_connect_timeout, 1)
  expect_identical(each, c(1, 3, 3, 3, 6, 10, 10))
})

# ---- failure mapping ---------------------------------------------------------

test_that("a header section over ssrfr's limits is a header ceiling", {
  failure <- fake_failure(
    "response-too-large",
    check = "header",
    limit = "max_header_fields"
  )
  at <- "https://example.com/s.xml"
  chain <- list(url = at, current = at)
  cnd <- rlang::catch_cnd(
    fetch_abort_failure(failure, chain, fetch_limits()),
    classes = "sitemapr_header_ceiling"
  )
  expect_s3_class(cnd, "sitemapr_transport_error")
  expect_identical(cnd$limit, "max_header_fields")
  expect_identical(fetch_failure_code(cnd), "FETCH_FAILED")
})

test_that("max_bytes = 0 refuses any body, as before ssrfr", {
  httr2::local_mocked_responses(list(mock_ok()))
  expect_error(
    fetch_source(
      "https://example.com/sitemap.xml",
      limits = fetch_limits(max_bytes = 0L)
    ),
    class = "sitemapr_body_ceiling"
  )
  httr2::local_mocked_responses(list(
    httr2::response(status_code = 200L, url = "https://example.com/e.xml")
  ))
  meta <- fetch_source(
    "https://example.com/e.xml",
    limits = fetch_limits(max_bytes = 0L)
  )
  expect_identical(meta$bytes, 0L)
})

test_that("a Location fragment is not part of the final URL", {
  httr2::local_mocked_responses(list(
    mock_redirect("https://example.com/0", "/s.xml#x"),
    mock_ok(url = "https://example.com/s.xml")
  ))
  meta <- fetch_source("https://example.com/0")
  expect_identical(meta$final_url, "https://example.com/s.xml")
  expect_identical(
    meta$redirect_chain[[1L]],
    c("https://example.com/0", "https://example.com/s.xml")
  )
})

# SITE-ufnqdmck: CRAN rurl 3.0.1 and 3.1.0 upper-case the two bytes after
# every `%` of a query, malformed escape or not, in a scan that consumes three
# bytes per `%`; rurl main keeps `%zz`. Emulate that scan over the installed
# rurl's parsed and resolved queries (test-url.R tests the emulation).
old_rurl_query_scan <- function(x) {
  m <- regexpr("\\?[^#]*", x, perl = TRUE, useBytes = TRUE)
  q <- regmatches(x, m)
  g <- gregexpr("%..", q, perl = TRUE, useBytes = TRUE)
  regmatches(q, g) <- lapply(regmatches(q, g), ascii_upper)
  regmatches(x, m) <- q
  x
}

local_old_rurl_fetch <- function(env = parent.frame()) {
  parse <- rurl::safe_parse_urls
  resolve <- rurl::resolve_url
  testthat::local_mocked_bindings(
    safe_parse_urls = function(url, ...) {
      p <- parse(url, ...)
      has <- !is.na(p$query)
      p$query[has] <- sub(
        "^\\?",
        "",
        old_rurl_query_scan(paste0("?", p$query[has]))
      )
      p
    },
    resolve_url = function(...) old_rurl_query_scan(resolve(...)),
    .package = "rurl",
    .env = env
  )
}

test_that("a fetch keeps a malformed query escape as written", {
  local_old_rurl_fetch()
  key <- function(u) build_loc_key(parse_url_adapter(u))
  httr2::local_mocked_responses(list(mock_ok()))
  meta <- fetch_source("https://example.com/s.xml?q=%zz")
  expect_identical(meta$final_url, "https://example.com/s.xml?q=%zz")

  httr2::local_mocked_responses(list(
    mock_redirect("https://example.com/s.xml?q=%zz", "/s.xml?q=%zz#x"),
    mock_ok()
  ))
  meta <- fetch_source("https://example.com/s.xml?q=%zz")
  expect_identical(meta$final_url, "https://example.com/s.xml?q=%zz")
  expect_identical(
    key(meta$final_url),
    key("https://example.com/s.xml?q=%zz")
  )
  art <- list(
    requested_url = "https://example.com/s.xml?q=%zz",
    final_url = meta$final_url
  )
  expect_false(page_is_redirect(art))

  # A Location with no query of its own keeps the requested URL's.
  httr2::local_mocked_responses(list(
    mock_redirect("https://example.com/s.xml?q=%zz", "#x"),
    mock_ok()
  ))
  meta <- fetch_source("https://example.com/s.xml?q=%zz")
  expect_identical(meta$final_url, "https://example.com/s.xml?q=%zz")
})

test_that("a non-policy object is refused at the chain entry", {
  expect_error(
    fetch_source("https://example.com/sitemap.xml", policy = list()),
    class = "sitemapr_invalid_request_policy"
  )
})

test_that("a connection failure is a transport error, not a timeout", {
  httr2::local_mocked_responses(function(req) {
    rlang::abort("Could not connect", class = c("httr2_failure", "httr2_error"))
  })
  cnd <- rlang::catch_cnd(
    fetch_source("https://example.com/sitemap.xml"),
    classes = "sitemapr_transport_error"
  )
  expect_identical(cnd$cause, "connect-failed")
  expect_false(inherits(cnd, "sitemapr_timeout"))
  expect_identical(fetch_failure_code(cnd), "FETCH_FAILED")
})

# ---- record input (one-row source record instead of a bare URL) --------------

test_that("fetch_source accepts a record with normalized_url", {
  rec <- data.frame(
    normalized_url = "https://example.com/sitemap.xml",
    scheme_inferred = FALSE,
    stringsAsFactors = FALSE
  )
  httr2::local_mocked_responses(list(mock_ok()))
  meta <- fetch_source(rec)
  expect_identical(meta$requested_url, "https://example.com/sitemap.xml")
  expect_identical(meta$status, 200L)
})

test_that("fetch_source falls back to the record's url field", {
  rec <- list(url = "https://example.com/sitemap.xml")
  httr2::local_mocked_responses(list(mock_ok()))
  meta <- fetch_source(rec)
  expect_identical(meta$requested_url, "https://example.com/sitemap.xml")
})

# ---- Safety ceiling: through the fetch path ----------------------------------

test_that("a body over the safety ceiling aborts the fetch with body_ceiling", {
  big <- as.raw(rep(0x41, 50L))
  httr2::local_mocked_responses(list(
    mock_ok(url = "https://example.com/sitemap.xml", body = big)
  ))

  cnd <- rlang::catch_cnd(
    fetch_source(
      "https://example.com/sitemap.xml",
      limits = fetch_limits(max_bytes = 10L)
    ),
    classes = "sitemapr_body_ceiling"
  )
  expect_s3_class(cnd, "sitemapr_body_ceiling")
  expect_identical(cnd$max_bytes, 10)
  # ssrfr's observed byte count rides along.
  expect_identical(cnd$bytes_read, 50)
})

test_that("a body within the ceiling is recorded, not aborted", {
  # The 50 MB sitemap-protocol limit is a validation finding, NOT a fetch abort:
  # fetch records the body size and returns normally for any body under the
  # safety ceiling. (PROTOCOL_SIZE_EXCEEDED is emitted downstream, in Layer D.)
  body <- charToRaw("<?xml version=\"1.0\"?><urlset></urlset>")
  httr2::local_mocked_responses(list(
    mock_ok(url = "https://example.com/sitemap.xml", body = body)
  ))

  meta <- fetch_source(
    "https://example.com/sitemap.xml",
    limits = fetch_limits(max_bytes = 500L * 1024L^2)
  )
  expect_identical(meta$status, 200L)
  expect_identical(meta$bytes, length(body))
  expect_true(is.na(meta$error_class))
})

# ---- Timeout -----------------------------------------------------------------

test_that("a transport timeout aborts with sitemapr_timeout", {
  httr2::local_mocked_responses(function(req) {
    rlang::abort(
      "Timeout was reached",
      class = c("httr2_timeout", "httr2_failure", "httr2_error")
    )
  })

  cnd <- rlang::catch_cnd(
    fetch_source("https://example.com/sitemap.xml"),
    classes = "sitemapr_timeout"
  )
  expect_identical(cnd$cause, "timeout")
  expect_identical(fetch_failure_code(cnd), "FETCH_TIMEOUT")
})

# ---- 4xx ---------------------------------------------------------------------

test_that("a 404 raises a warning and returns a record with the status", {
  httr2::local_mocked_responses(list(
    httr2::response(status_code = 404L, url = "https://example.com/missing.xml")
  ))

  meta <- NULL
  expect_warning(
    meta <- fetch_source("https://example.com/missing.xml"),
    class = "sitemapr_http_warning"
  )
  expect_identical(meta$status, 404L)
  expect_identical(meta$error_class, "sitemapr_http_error")
})

# ---- User-Agent --------------------------------------------------------------

test_that("the request carries the default User-Agent", {
  state <- new.env(parent = emptyenv())
  state$captured <- NULL
  httr2::local_mocked_responses(function(req) {
    state$captured <- req
    mock_ok()
  })

  fetch_source("https://example.com/sitemap.xml")
  expect_identical(state$captured$options$useragent, default_user_agent())
})

test_that("a custom user_agent overrides the default", {
  state <- new.env(parent = emptyenv())
  state$captured <- NULL
  httr2::local_mocked_responses(function(req) {
    state$captured <- req
    mock_ok()
  })

  fetch_source("https://example.com/sitemap.xml", user_agent = "mybot/1.0")
  expect_identical(state$captured$options$useragent, "mybot/1.0")
})

# ---- Metadata contract -------------------------------------------------------

test_that("a successful fetch returns the 10-column metadata record", {
  body <- charToRaw("<?xml version=\"1.0\"?><urlset></urlset>")
  httr2::local_mocked_responses(list(
    mock_ok(url = "https://example.com/sitemap.xml", body = body)
  ))

  meta <- fetch_source("https://example.com/sitemap.xml")

  expect_identical(ncol(meta), 10L)
  expect_named(
    meta,
    c(
      "requested_url",
      "final_url",
      "status",
      "redirect_chain",
      "content_type",
      "charset",
      "bytes",
      "timing",
      "error_class",
      "format"
    )
  )
  expect_identical(meta$requested_url, "https://example.com/sitemap.xml")
  expect_identical(meta$status, 200L)
  expect_identical(meta$format, sniff_format(body))
  expect_identical(meta$format, "xml-urlset")
  expect_identical(meta$content_type, "application/xml")
  expect_identical(meta$charset, "UTF-8")
  expect_identical(meta$bytes, length(body))
  expect_true(is.na(meta$error_class))
})

# ---- request policy (fetch-boundary extension seam) --------------------------

test_that("the no-op request policy reproduces the default fetch behavior", {
  body <- charToRaw("<?xml version=\"1.0\"?><urlset></urlset>")
  httr2::local_mocked_responses(list(
    mock_ok(url = "https://example.com/sitemap.xml", body = body)
  ))

  meta <- fetch_source(
    "https://example.com/sitemap.xml",
    policy = request_policy()
  )
  expect_identical(meta$status, 200L)
  expect_identical(meta$format, "xml-urlset")
})

test_that("a refused host never reaches the server, whatever the policy", {
  state <- new.env(parent = emptyenv())
  state$called <- FALSE
  httr2::local_mocked_responses(function(req) {
    state$called <- TRUE
    mock_ok()
  })
  policy <- request_policy(
    headers = list("X-Env" = "staging"),
    auth = request_auth_bearer("t"),
    retry = request_retry()
  )
  expect_error(
    fetch_source("http://127.0.0.1/sitemap.xml", policy = policy),
    class = "sitemapr_ssrf_blocked"
  )
  expect_false(state$called)
})

# ---- request policy: typed customization fields ------------------------------

# Capture the request the fake ssrfr shows the server for one fetch.
capture_request <- function(policy) {
  state <- new.env(parent = emptyenv())
  state$captured <- NULL
  httr2::local_mocked_responses(function(req) {
    state$captured <- req
    mock_ok()
  })
  fetch_source("https://example.com/sitemap.xml", policy = policy)
  state$captured
}

test_that("a typed header field reaches the request", {
  req <- capture_request(
    request_policy(headers = list("X-Env" = "staging"))
  )
  expect_identical(req$headers[["X-Env"]], "staging")
})

test_that("basic auth reaches the request as an Authorization header", {
  req <- capture_request(
    request_policy(auth = request_auth_basic("user", "secret"))
  )
  # RFC 7617 §2: base64 of "user:secret".
  expect_identical(
    httr2::req_get_headers(req, "reveal")[["Authorization"]],
    "Basic dXNlcjpzZWNyZXQ="
  )
})

test_that("base64_encode pads every remainder (RFC 4648 §10)", {
  expect_identical(base64_encode(""), "")
  expect_identical(base64_encode("f"), "Zg==")
  expect_identical(base64_encode("fo"), "Zm8=")
  expect_identical(base64_encode("foo"), "Zm9v")
  expect_identical(base64_encode("foobar"), "Zm9vYmFy")
})

test_that("bearer auth reaches the request as an Authorization header", {
  req <- capture_request(
    request_policy(auth = request_auth_bearer("a-token"))
  )
  expect_identical(
    httr2::req_get_headers(req, "reveal")[["Authorization"]],
    "Bearer a-token"
  )
})

test_that("a User-Agent header becomes the request's User-Agent", {
  # ssrfr owns the User-Agent field; sitemapr routes a header to it.
  req <- capture_request(
    request_policy(headers = list("User-Agent" = "staging-bot/2"))
  )
  expect_identical(req$options$useragent, "staging-bot/2")
  expect_null(req$headers[["User-Agent"]])
})

test_that("request_policy refuses at construction what ssrfr would refuse", {
  bad <- list(
    list("Bad Name" = "x"),
    list("X-A" = "a\r\nX-B: b"),
    list("X-A" = NA_character_),
    list("Metadata-Flavor" = "Google"),
    list("x-aws-ec2-metadata-token" = "t"),
    list("User-Agent" = " bot"),
    list("User-Agent" = "bot\t"),
    list("User-Agent" = ""),
    list("User-Agent" = "bot\001")
  )
  for (headers in bad) {
    expect_error(
      request_policy(headers = headers),
      class = "sitemapr_invalid_request_policy"
    )
  }
  expect_error(
    request_policy(auth = request_auth_bearer("a\nb")),
    class = "sitemapr_invalid_request_policy"
  )
  expect_error(
    request_policy(auth = request_auth_basic("u", NA_character_)),
    class = "sitemapr_invalid_request_policy"
  )
  expect_s3_class(
    request_policy(headers = list("User-Agent" = "bot/1 (+https://e.com)")),
    "sitemapr_request_policy"
  )
})

test_that("a multi-valued header is joined, an empty one dropped", {
  policy <- request_policy(
    headers = list("Accept" = c("a/b", "c/d"), "X-None" = character())
  )
  plan <- fetch_request_plan(policy, "https://e.com/")
  expect_identical(plan$headers, c(Accept = "a/b,c/d"))
  empty <- request_policy(headers = list("X-None" = character()))
  expect_identical(fetch_request_plan(empty, "https://e.com/"), list())
})

test_that("carry names policy headers and refuses credentials", {
  policy <- request_policy(
    headers = list("X-Env" = "staging", "X-Other" = "1"),
    carry = "x-env"
  )
  expect_identical(policy$carry, "x-env")
  plan <- fetch_request_plan(policy, "https://e.com/")
  expect_identical(plan$carry, "x-env")
  for (name in c("Authorization", "cookie", "Proxy-Authorization")) {
    headers <- stats::setNames(list("x"), name)
    expect_error(
      request_policy(headers = headers, carry = name),
      class = "sitemapr_invalid_request_policy"
    )
  }
  expect_error(
    request_policy(headers = list("X-Env" = "a"), carry = "X-Missing"),
    class = "sitemapr_invalid_request_policy"
  )
  expect_error(
    request_policy(headers = list("User-Agent" = "a"), carry = "User-Agent"),
    class = "sitemapr_invalid_request_policy"
  )
  expect_error(
    request_policy(carry = NA_character_),
    class = "sitemapr_invalid_request_policy"
  )
  expect_identical(request_policy()$carry, character())
})

test_that("the default policy adds no headers or auth", {
  req <- capture_request(request_policy())
  expect_length(req$headers, 0L)
  plan <- fetch_request_plan(request_policy(), "https://e.com/")
  expect_identical(plan, list())
})

# ---- request policy: public surface ------------------------------------------

test_that("the request-policy constructor family is exported (SITE-qtllryuw)", {
  # The documented `policy` param on read_sitemap()/validate_sitemap()/etc. is
  # only real if a user can construct a policy without `:::`. Assert the whole
  # family is on the public surface and each returns its classed object.
  exports <- getNamespaceExports("sitemapr")
  family <- c(
    "request_policy",
    "request_auth_basic",
    "request_auth_bearer",
    "request_retry",
    "request_throttle"
  )
  expect_true(all(family %in% exports))
  expect_s3_class(request_policy(), "sitemapr_request_policy")
  expect_s3_class(request_auth_basic("u", "p"), "sitemapr_request_auth")
  expect_s3_class(request_auth_bearer("t"), "sitemapr_request_auth")
  expect_s3_class(request_retry(), "sitemapr_request_retry")
  expect_s3_class(
    request_throttle(min_interval = 1),
    "sitemapr_request_throttle"
  )
})

# ---- request policy: constructor validation ----------------------------------

test_that("request_policy rejects an unnamed headers value", {
  expect_error(
    request_policy(headers = list("no-name-here")),
    class = "sitemapr_invalid_request_policy"
  )
})

test_that("request_policy rejects a non-auth object", {
  expect_error(
    request_policy(auth = list(scheme = "basic")),
    class = "sitemapr_invalid_request_policy"
  )
})

test_that("request_policy rejects a header field the transport owns", {
  for (name in c("Host", "Accept-Encoding", "content-length", "Connection")) {
    headers <- stats::setNames(list("x"), name)
    expect_error(
      request_policy(headers = headers),
      class = "sitemapr_invalid_request_policy"
    )
  }
})

# ---- request policy: max_active worker cap (ADR-008) -------------------------

test_that("request_policy defaults max_active to NULL (sequential)", {
  policy <- request_policy()
  expect_null(policy$max_active)
  # policy_max_active() resolves the unset cap to the sequential 1L.
  expect_identical(policy_max_active(policy), 1L)
})

test_that("request_policy normalizes max_active to an integer", {
  policy <- request_policy(max_active = 6)
  expect_identical(policy$max_active, 6L)
  expect_identical(policy_max_active(policy), 6L)
})

test_that("request_policy rejects a non-positive or non-whole max_active", {
  for (bad in list(0L, -1L, 2.5, c(2L, 3L), NA_integer_, "6", 3e9, Inf)) {
    expect_error(
      request_policy(max_active = bad),
      class = "sitemapr_invalid_request_policy"
    )
  }
})

test_that("policy_set_max_active injects a top-level cap, overriding policy", {
  # NULL top-level arg leaves the policy untouched (the byte-identical default).
  base <- request_policy(max_active = 3)
  expect_identical(policy_set_max_active(base, NULL)$max_active, 3L)
  # A supplied top-level value wins over whatever the policy already carried.
  expect_identical(policy_set_max_active(base, 8)$max_active, 8L)
  # It validates the same way the constructor does.
  expect_error(
    policy_set_max_active(request_policy(), 0L),
    class = "sitemapr_invalid_request_policy"
  )
})

# ---- request policy: retry and exponential backoff ---------------------------

# A response with a specific status (retryable-status fixtures).
mock_status <- function(
  status,
  url = "https://example.com/sitemap.xml",
  headers = list()
) {
  httr2::response(status_code = status, url = url, headers = headers)
}

# Count the requests a fetch makes and the waits between them; `statuses` are
# answered in order, the last one repeating.
retry_run <- function(statuses, policy, headers = list()) {
  state <- new.env(parent = emptyenv())
  state$n <- 0L
  state$slept <- numeric(0)
  testthat::local_mocked_bindings(
    retry_sleep = function(seconds) state$slept <- c(state$slept, seconds),
    .env = parent.frame()
  )
  httr2::local_mocked_responses(
    function(req) {
      state$n <- state$n + 1L
      status <- statuses[[min(state$n, length(statuses))]]
      if (status == 200L) {
        return(mock_ok(url = req$url))
      }
      mock_status(status, url = req$url, headers = headers)
    },
    env = parent.frame()
  )
  state$meta <- suppressWarnings(
    fetch_source("https://example.com/sitemap.xml", policy = policy)
  )
  state
}

# An ssrfr response with the given headers, for retry_after_bounded().
ssrfr_status <- function(status, headers = character()) {
  names(headers) <- ascii_lower(names(headers))
  structure(
    list(status = as.integer(status), headers = headers, body = raw()),
    class = "ssrfr_response"
  )
}

test_that("the default policy makes a single attempt", {
  run <- retry_run(c(503L, 200L), request_policy())
  expect_identical(run$n, 1L)
  expect_identical(run$meta$status, 503L)
})

test_that("a retryable status is retried with backoff until it succeeds", {
  policy <- request_policy(retry = request_retry(max_tries = 3L))
  run <- retry_run(c(503L, 503L, 200L), policy)
  expect_identical(run$n, 3L)
  expect_identical(run$meta$status, 200L)
  expect_identical(run$slept, c(1, 2))
})

test_that("retry stops at max_tries and keeps the last response", {
  policy <- request_policy(retry = request_retry(max_tries = 2L))
  run <- retry_run(500L, policy)
  expect_identical(run$n, 2L)
  expect_identical(run$meta$status, 500L)
})

test_that("success and deterministic 4xx are not retried", {
  policy <- request_policy(retry = request_retry())
  expect_identical(retry_run(200L, policy)$n, 1L)
  expect_identical(retry_run(404L, policy)$n, 1L)
  expect_identical(retry_run(400L, policy)$n, 1L)
})

test_that("a custom retryable status set overrides the default", {
  policy <- request_policy(retry = request_retry(statuses = c(503L, 429L)))
  expect_identical(retry_run(c(503L, 200L), policy)$n, 2L)
  expect_identical(retry_run(c(500L, 200L), policy)$n, 1L)
})

test_that("a Retry-After header sets the wait, bounded by backoff_max", {
  # backoff_max stays under the default 30 s chain timeout, which a retry's
  # wait must leave a second of.
  policy <- request_policy(retry = request_retry(backoff_max = 20))
  run <- retry_run(c(429L, 200L), policy, list("Retry-After" = "9999"))
  expect_identical(run$slept, 20)
  run <- retry_run(c(429L, 200L), policy, list("Retry-After" = "5"))
  expect_identical(run$slept, 5)
})

test_that("Retry-After is honored but bounded by the configured max backoff", {
  retry <- request_retry(backoff_max = 30)
  huge <- ssrfr_status(503L, c("Retry-After" = "9999"))
  expect_identical(retry_after_bounded(huge, retry$backoff_max), 30)
  small <- ssrfr_status(503L, c("Retry-After" = "5"))
  expect_identical(retry_after_bounded(small, retry$backoff_max), 5)
  none <- ssrfr_status(503L)
  expect_true(is.na(retry_after_bounded(none, retry$backoff_max)))
  date <- ssrfr_status(503L, c("Retry-After" = "Wed, 21 Oct 2099"))
  expect_true(is.na(retry_after_bounded(date, retry$backoff_max)))
})

test_that("exponential backoff grows then clamps to the max", {
  # Deterministic and instant: never sleeps.
  expect_identical(retry_backoff_seconds(1L, 1, 30), 1)
  expect_identical(retry_backoff_seconds(2L, 1, 30), 2)
  expect_identical(retry_backoff_seconds(3L, 1, 30), 4)
  # Runaway multiplier is clamped to backoff_max.
  expect_identical(retry_backoff_seconds(10L, 1, 30), 30)
  expect_identical(retry_backoff_seconds(1025, 1, 30), 30)
  expect_identical(retry_backoff_seconds(1025, 0, 60), 0)
})

test_that("retry_on_failure retries a connection failure, else it is final", {
  state <- new.env(parent = emptyenv())
  local_mocked_bindings(retry_sleep = function(seconds) NULL)
  httr2::local_mocked_responses(function(req) {
    state$n <- state$n + 1L
    if (state$n == 1L) {
      rlang::abort(
        "Could not connect",
        class = c("httr2_failure", "httr2_error")
      )
    }
    mock_ok(url = req$url)
  })
  state$n <- 0L
  policy <- request_policy(retry = request_retry(retry_on_failure = TRUE))
  meta <- fetch_source("https://example.com/sitemap.xml", policy = policy)
  expect_identical(meta$status, 200L)
  expect_identical(state$n, 2L)

  state$n <- 0L
  policy <- request_policy(retry = request_retry())
  expect_error(
    fetch_source("https://example.com/sitemap.xml", policy = policy),
    class = "sitemapr_transport_error"
  )
  expect_identical(state$n, 1L)
})

test_that("retries stop once the chain timeout is spent", {
  state <- new.env(parent = emptyenv())
  state$n <- 0L
  state$totals <- numeric(0)
  local_mocked_bindings(
    retry_sleep = function(seconds) NULL,
    fetch_prepare_hop = function(url, policy, request = NULL, from = NULL) {
      state$totals <- c(state$totals, policy$total_timeout)
      bridge_prepare_hop(url, policy, request, from)
    }
  )
  httr2::local_mocked_responses(function(req) {
    state$n <- state$n + 1L
    mock_status(503L, url = req$url)
  })
  policy <- request_policy(retry = request_retry(max_tries = 5L))
  meta <- suppressWarnings(fetch_source(
    "https://example.com/sitemap.xml",
    limits = fetch_limits(timeout = 3),
    policy = policy
  ))
  # A 3 s chain: the first retry waits 1 s and gets the whole second left;
  # the next would wait 2 s and leave less than one, so it never starts.
  expect_identical(state$n, 2L)
  expect_identical(state$totals, c(3, 1))
  expect_identical(meta$status, 503L)
})

test_that("a retried redirect hop does not consume the redirect budget", {
  state <- new.env(parent = emptyenv())
  state$n <- 0L
  local_mocked_bindings(retry_sleep = function(seconds) NULL)
  httr2::local_mocked_responses(function(req) {
    state$n <- state$n + 1L
    if (req$url == "https://example.com/0") {
      return(mock_redirect(req$url, "https://example.com/1"))
    }
    if (state$n < 4L) {
      return(mock_status(503L, url = req$url))
    }
    mock_ok(url = req$url)
  })
  policy <- request_policy(retry = request_retry(max_tries = 3L))
  meta <- fetch_source(
    "https://example.com/0",
    limits = fetch_limits(max_redirects = 1L),
    policy = policy
  )
  expect_identical(meta$status, 200L)
  expect_identical(meta$final_url, "https://example.com/1")
  expect_identical(state$n, 4L)
})

test_that("retry runs behind the ssrfr guard (never retries a refusal)", {
  state <- new.env(parent = emptyenv())
  state$called <- FALSE
  httr2::local_mocked_responses(function(req) {
    state$called <- TRUE
    mock_ok()
  })
  policy <- request_policy(retry = request_retry())
  expect_error(
    fetch_source("http://127.0.0.1/sitemap.xml", policy = policy),
    class = "sitemapr_ssrf_blocked"
  )
  expect_false(state$called)
})

test_that("request_retry rejects an invalid max_tries", {
  expect_error(
    request_retry(max_tries = 0L),
    class = "sitemapr_invalid_request_policy"
  )
})

test_that("request_retry rejects an empty status set", {
  expect_error(
    request_retry(statuses = integer(0)),
    class = "sitemapr_invalid_request_policy"
  )
})

test_that("request_policy rejects a non-retry object", {
  expect_error(
    request_policy(retry = list(max_tries = 3L)),
    class = "sitemapr_invalid_request_policy"
  )
})

# ---- request policy: host-aware throttling -----------------------------------

# A virtual clock for deterministic pacing: `now()` reads the current virtual
# time; `sleep(seconds)` records the delay and advances the clock. The suite
# therefore NEVER sleeps on the real wall clock (the deterministic-test bar).
fake_clock <- function(start = 1000) {
  cl <- new.env(parent = emptyenv())
  cl$t <- start
  cl$slept <- numeric(0)
  cl$now <- function() cl$t
  cl$sleep <- function(seconds) {
    cl$slept <- c(cl$slept, seconds)
    cl$t <- cl$t + seconds
  }
  cl
}

test_that("request_throttle derives the interval from a request budget", {
  # requests-per-window: 10 requests / 60 s -> one every 6 s, evenly paced.
  expect_identical(request_throttle(requests = 10, window = 60)$min_interval, 6)
  # A direct minimum interval is kept verbatim.
  expect_identical(request_throttle(min_interval = 2.5)$min_interval, 2.5)
})

test_that("request_throttle rejects a non-positive or incomplete config", {
  expect_error(
    request_throttle(min_interval = 0),
    class = "sitemapr_invalid_request_policy"
  )
  expect_error(
    request_throttle(min_interval = -1),
    class = "sitemapr_invalid_request_policy"
  )
  # A budget needs BOTH requests and window.
  expect_error(
    request_throttle(requests = 10),
    class = "sitemapr_invalid_request_policy"
  )
})

test_that("request_policy rejects a non-throttle object", {
  expect_error(
    request_policy(throttle = list(min_interval = 1)),
    class = "sitemapr_invalid_request_policy"
  )
})

test_that("the default (throttle = NULL) policy paces nothing", {
  # No throttle configured -> a NULL state -> nothing is paced.
  expect_null(request_policy()$throttle)
  expect_null(throttle_state_new(request_policy()$throttle))
  # And a default-policy fetch still completes normally (nothing to pace).
  httr2::local_mocked_responses(list(mock_ok()))
  meta <- fetch_source("https://example.com/sitemap.xml")
  expect_identical(meta$status, 200L)
})

test_that("a policy throttle config builds a live per-host state", {
  policy <- request_policy(throttle = request_throttle(min_interval = 2))
  state <- throttle_state_new(policy$throttle)
  expect_type(state, "environment")
  expect_identical(state$min_interval, 2)
})

test_that("two requests to the same host are paced by the interval", {
  cl <- fake_clock()
  state <- throttle_state_new(
    request_throttle(min_interval = 10),
    now = cl$now,
    sleep = cl$sleep
  )
  httr2::local_mocked_responses(function(req) mock_ok(url = req$url))

  fetch_source("https://example.com/a.xml", throttle_state = state)
  # First request is free; the second waits one full interval on the same host.
  expect_identical(cl$slept, numeric(0))
  fetch_source("https://example.com/b.xml", throttle_state = state)
  expect_identical(cl$slept, 10)
})

test_that("two different hosts are not paced against each other", {
  cl <- fake_clock()
  state <- throttle_state_new(
    request_throttle(min_interval = 10),
    now = cl$now,
    sleep = cl$sleep
  )
  httr2::local_mocked_responses(function(req) mock_ok(url = req$url))

  fetch_source("https://a.example.com/s.xml", throttle_state = state)
  fetch_source("https://b.example.com/s.xml", throttle_state = state)
  # Independent buckets: distinct origins never wait on each other.
  expect_identical(cl$slept, numeric(0))
})

test_that("a redirect to another host waits on that host's own bucket", {
  cl <- fake_clock()
  state <- throttle_state_new(
    request_throttle(min_interval = 10),
    now = cl$now,
    sleep = cl$sleep
  )

  # Prime ONLY the redirect-target host's bucket with an earlier request.
  httr2::local_mocked_responses(list(
    mock_ok(url = "https://target.example.com/x")
  ))
  fetch_source("https://target.example.com/x", throttle_state = state)
  expect_identical(cl$slept, numeric(0))

  # A fetch on a different origin that redirects onto the target: the origin hop
  # is free (its bucket is empty) but the redirect hop pays the target's pace.
  httr2::local_mocked_responses(list(
    mock_redirect(
      "https://origin.example.com/0",
      "https://target.example.com/1"
    ),
    mock_ok(url = "https://target.example.com/1")
  ))
  fetch_source("https://origin.example.com/0", throttle_state = state)
  expect_identical(cl$slept, 10)
})

# ---- https -> http fallback --------------------------------------------------

test_that("scheme_inferred = TRUE falls back to http when https fails", {
  state <- new.env(parent = emptyenv())
  state$schemes <- character(0)
  httr2::local_mocked_responses(function(req) {
    state$schemes <- c(state$schemes, sub("://.*$", "", req$url))
    if (startsWith(req$url, "https://")) {
      rlang::abort(
        "Could not connect",
        class = c("httr2_failure", "httr2_error")
      )
    }
    mock_ok(url = req$url)
  })

  meta <- fetch_source(
    "https://example.com/sitemap.xml",
    scheme_inferred = TRUE
  )
  expect_identical(meta$status, 200L)
  expect_true(startsWith(meta$final_url, "http://"))
  expect_identical(state$schemes, c("https", "http"))
})

test_that("scheme_inferred = FALSE does not retry over http", {
  state <- new.env(parent = emptyenv())
  state$schemes <- character(0)
  httr2::local_mocked_responses(function(req) {
    state$schemes <- c(state$schemes, sub("://.*$", "", req$url))
    rlang::abort("Could not connect", class = c("httr2_failure", "httr2_error"))
  })

  expect_error(
    fetch_source("https://example.com/sitemap.xml", scheme_inferred = FALSE),
    class = "sitemapr_transport_error"
  )
  # Only the https attempt; no http downgrade.
  expect_identical(state$schemes, "https")
})

test_that("an inferred-https header ceiling does not fall back to http", {
  state <- new.env(parent = emptyenv())
  state$urls <- character(0)
  httr2::local_mocked_responses(function(req) {
    state$urls <- c(state$urls, req$url)
    fake_failure("response-too-large", check = "header", limit = "x")
  })
  expect_error(
    fetch_source("https://example.com/sitemap.xml", scheme_inferred = TRUE),
    class = "sitemapr_header_ceiling"
  )
  expect_identical(state$urls, "https://example.com/sitemap.xml")
})

test_that("a body that does not fit its Content-Encoding is named (#143)", {
  fetched <- function(..., inferred = FALSE) {
    log <- new.env(parent = emptyenv())
    httr2::local_mocked_responses(function(req) {
      log$seen <- c(log$seen, req$url)
      fake_failure("protocol-error", ...)
    })
    cnd <- rlang::catch_cnd(
      fetch_source("https://example.com/s.xml", scheme_inferred = inferred),
      classes = "sitemapr_transport_error"
    )
    list(cnd = cnd, seen = log$seen)
  }
  # An answer arrived, so nothing is asked over http.
  got <- fetched(check = "content-coding", status = 200L, inferred = TRUE)
  expect_identical(got$seen, "https://example.com/s.xml")
  expect_s3_class(got$cnd, "sitemapr_content_coding")
  expect_identical(got$cnd$status, 200L)
  expect_identical(fetch_failure_code(got$cnd), "FETCH_FAILED")
  expect_match(
    conditionMessage(got$cnd),
    "https://example.com/s.xml (HTTP 200) cannot be decoded: its Content-Enc",
    fixed = TRUE
  )
  # An ssrfr that gives the check without the status.
  got <- fetched(check = "content-coding")
  expect_identical(got$cnd$status, NA_integer_)
  expect_match(conditionMessage(got$cnd), "s.xml cannot be decoded")
  # One that does not name the check either: as for any broken connection.
  got <- fetched(check = "transport", inferred = TRUE)
  expect_length(got$seen, 2L)
  expect_false(inherits(got$cnd, "sitemapr_content_coding"))
  expect_match(conditionMessage(got$cnd), "at the connection level")
})

test_that("an error whose body cannot be decoded is that error (#143)", {
  # The status decides, as nothing reads the body of an error.
  httr2::local_mocked_responses(function(req) {
    fake_failure("protocol-error", check = "content-coding", status = 404L)
  })
  expect_warning(
    rec <- fetch_source("https://example.com/s.xml"),
    "HTTP 404 while fetching",
    class = "sitemapr_http_warning"
  )
  expect_identical(rec$status, 404L)
  tree <- discover_sitemaps("https://example.com/s.xml", from = "sitemap")
  expect_identical(tree$reason, "not-found")
  # A page is not taken for one that nobody answered for, either.
  expect_identical(page_fetch("https://example.com/")$outcome, "http_status")
})

test_that("a 503 whose body cannot be decoded is asked again (#143)", {
  log <- new.env(parent = emptyenv())
  log$seen <- 0L
  httr2::local_mocked_responses(function(req) {
    log$seen <- log$seen + 1L
    if (log$seen == 1L) {
      fake_failure("protocol-error", check = "content-coding", status = 503L)
    } else {
      mock_ok(url = req$url)
    }
  })
  local_mocked_bindings(retry_sleep = function(seconds) NULL)
  policy <- request_policy(retry = request_retry(max_tries = 2L))
  rec <- fetch_source("https://example.com/s.xml", policy = policy)
  expect_identical(rec$status, 200L)
  expect_identical(log$seen, 2L)
})

test_that("discovery says undecodable, not unreachable (#143)", {
  httr2::local_mocked_responses(function(req) {
    if (grepl("robots.txt", req$url, fixed = TRUE)) {
      return(httr2::response(
        url = req$url,
        body = charToRaw("Sitemap: https://example.com/s.xml")
      ))
    }
    fake_failure("protocol-error", check = "content-coding", status = 200L)
  })
  tree <- discover_sitemaps("https://example.com/", use_known_paths = FALSE)
  expect_identical(tree$reason, "undecodable")
  out <- audit_sitemap(
    "https://example.com/",
    from = "root",
    use_known_paths = FALSE
  )
  found <- audit_findings(out)
  expect_match(
    found$message[found$code == "FETCH_FAILED"],
    "could not be fetched: undecodable (The answer for",
    fixed = TRUE
  )
  page <- page_fetch("https://example.com/")
  expect_identical(page$outcome, "transport_fail")
  expect_length(page$hops, 1L)
})

test_that("an inferred https that redirects to http starts again on http", {
  state <- new.env(parent = emptyenv())
  state$reqs <- list()
  httr2::local_mocked_responses(function(req) {
    state$reqs[[length(state$reqs) + 1L]] <- req
    if (startsWith(req$url, "https://")) {
      return(mock_redirect(req$url, "http://example.com/sitemap.xml"))
    }
    mock_ok(url = req$url)
  })
  policy <- request_policy(auth = request_auth_bearer("t"))
  meta <- fetch_source(
    "https://example.com/sitemap.xml",
    scheme_inferred = TRUE,
    policy = policy
  )
  expect_identical(meta$status, 200L)
  expect_identical(meta$final_url, "http://example.com/sitemap.xml")
  expect_length(state$reqs, 2L)
  # The new chain on http carries no credentials.
  expect_null(state$reqs[[2L]]$headers[["Authorization"]])

  # An explicit https URL still refuses the downgrade.
  expect_error(
    fetch_source("https://example.com/sitemap.xml", policy = policy),
    class = "sitemapr_scheme_downgrade"
  )
})

test_that("a malformed user_agent is refused up front, with a class", {
  for (ua in list("MyBot/1.0 ", "", NA_character_, c("a", "b"), "a\nb")) {
    expect_error(
      read_sitemap("https://example.com/s.xml", user_agent = ua),
      class = "sitemapr_bad_input"
    )
  }
  expect_error(
    discover_sitemaps("https://example.com", user_agent = " bot"),
    class = "sitemapr_bad_input"
  )
  expect_error(
    probe_url("https://example.com/s.xml", user_agent = ""),
    class = "sitemapr_bad_input"
  )
  expect_error(
    audit_sitemap("https://example.com/s.xml", user_agent = "bot\t"),
    class = "sitemapr_bad_input"
  )
  expect_error(
    validate_sitemap(
      "https://example.com/s.xml",
      inspect_pages = TRUE,
      page_user_agent = "bot "
    ),
    class = "sitemapr_bad_input"
  )
  expect_error(
    validate_sitemaps("https://example.com/s.xml", user_agent = ""),
    class = "sitemapr_bad_input"
  )
})

test_that("an empty headers list normalizes to NULL", {
  # Distinct from NULL: an empty container is accepted and carries nothing,
  # rather than tripping the named-list validation below it.
  expect_null(request_policy_check_headers(list()))
})

test_that("a non-default port stays in the throttle bucket key", {
  expect_identical(
    throttle_host_key("https://example.com:8443/x"),
    "example.com:8443"
  )
  # The scheme default still collapses.
  expect_identical(
    throttle_host_key("https://example.com:443/x"),
    "example.com"
  )
})
