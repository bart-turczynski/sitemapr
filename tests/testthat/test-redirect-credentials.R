# Offline tests for credentials across the hops of one redirect chain.
#
# Every hop goes through ssrfr (ADR-013), which inherits the request plan on a
# redirect and, on a hop to another origin (scheme, host or port), drops the
# body and every caller header: `Authorization`, `Proxy-Authorization` and
# `Cookie` always, the others unless nominated as carryable, which sitemapr
# never does. Once dropped, nothing restores them, even when the chain returns
# to the first origin (ADR-013 §6, reversing SITE-vquagswr). The hops here are
# served by the fake ssrfr (helper-fake-ssrfr.R), which models that rule;
# test-ssrfr-loopback.R runs it through the real ssrfr.

# httr2 serves the mocked responses (Suggests).
skip_if_not_installed("httr2")

cred_policy <- function() {
  request_policy(
    auth = request_auth_bearer("s3cret-token"),
    headers = list(
      "X-Env" = "staging",
      "Cookie" = "session=abc",
      "proxy-authorization" = "Basic cHJveHk6cHc="
    )
  )
}

cred_redirect <- function(url, location, status = 301L) {
  httr2::response(
    status_code = status,
    url = url,
    headers = list(Location = location)
  )
}

cred_ok <- function(url, content_type = "application/xml") {
  httr2::response(
    status_code = 200L,
    url = url,
    headers = list("Content-Type" = content_type),
    body = charToRaw("<?xml version=\"1.0\"?><urlset/>")
  )
}

# Names of the credential-bearing headers on a request, lower-cased.
cred_header_names <- function(req) {
  nms <- ascii_lower(names(req$headers))
  intersect(nms, c("authorization", "proxy-authorization", "cookie"))
}

# Route a mocked chain by URL and record every request in hop order.
cred_mock_chain <- function(routes, env = parent.frame()) {
  seen <- new.env(parent = emptyenv())
  seen$reqs <- list()
  httr2::local_mocked_responses(
    function(req) {
      seen$reqs[[length(seen$reqs) + 1L]] <- req
      routes[[req$url]]
    },
    env = env
  )
  seen
}

# ---- fetch_follow() ----------------------------------------------------------

test_that("a cross-origin redirect hop carries no caller header", {
  seen <- cred_mock_chain(list(
    "https://example.com/a.xml" = cred_redirect(
      "https://example.com/a.xml",
      "https://other.example/b.xml"
    ),
    "https://other.example/b.xml" = cred_ok("https://other.example/b.xml")
  ))
  fetch_source("https://example.com/a.xml", policy = cred_policy())

  expect_length(seen$reqs, 2L)
  expect_setequal(
    cred_header_names(seen$reqs[[1]]),
    c("authorization", "proxy-authorization", "cookie")
  )
  expect_identical(seen$reqs[[1]]$headers[["X-Env"]], "staging")
  expect_identical(cred_header_names(seen$reqs[[2]]), character(0))
  # A non-credential header no longer crosses either (ADR-013 §6).
  expect_null(seen$reqs[[2]]$headers[["X-Env"]])
})

test_that("a header named in carry crosses origins, credentials never", {
  seen <- cred_mock_chain(list(
    "https://example.com/a.xml" = cred_redirect(
      "https://example.com/a.xml",
      "https://other.example/b.xml"
    ),
    "https://other.example/b.xml" = cred_ok("https://other.example/b.xml")
  ))
  policy <- request_policy(
    auth = request_auth_bearer("s3cret-token"),
    headers = list("X-Env" = "staging", "Cookie" = "session=abc"),
    carry = "X-Env"
  )
  fetch_source("https://example.com/a.xml", policy = policy)

  expect_identical(seen$reqs[[2]]$headers[["X-Env"]], "staging")
  expect_identical(cred_header_names(seen$reqs[[2]]), character(0))
})

test_that("basic auth is dropped on a cross-origin hop too", {
  seen <- cred_mock_chain(list(
    "https://example.com/a.xml" = cred_redirect(
      "https://example.com/a.xml",
      "https://other.example/b.xml"
    ),
    "https://other.example/b.xml" = cred_ok("https://other.example/b.xml")
  ))
  policy <- request_policy(auth = request_auth_basic("user", "secret"))
  fetch_source("https://example.com/a.xml", policy = policy)

  expect_identical(cred_header_names(seen$reqs[[1]]), "authorization")
  expect_identical(cred_header_names(seen$reqs[[2]]), character(0))
})

test_that("a same-origin redirect hop keeps the credentials", {
  seen <- cred_mock_chain(list(
    "https://example.com/a.xml" = cred_redirect(
      "https://example.com/a.xml",
      "https://EXAMPLE.com:443/b.xml"
    ),
    "https://example.com/b.xml" = cred_ok("https://example.com/b.xml")
  ))
  fetch_source("https://example.com/a.xml", policy = cred_policy())

  expect_setequal(
    cred_header_names(seen$reqs[[2]]),
    c("authorization", "proxy-authorization", "cookie")
  )
  expect_identical(seen$reqs[[2]]$headers[["X-Env"]], "staging")
})

test_that("a same-host scheme or port change counts as cross-origin", {
  chains <- list(
    c("https://example.com/a.xml", "https://example.com:8443/b"),
    c("http://example.com/a.xml", "https://example.com/b.xml")
  )
  for (chain in chains) {
    seen <- cred_mock_chain(stats::setNames(
      list(cred_redirect(chain[[1]], chain[[2]]), cred_ok(chain[[2]])),
      chain
    ))
    fetch_source(chain[[1]], policy = cred_policy(), scheme_inferred = FALSE)
    expect_length(cred_header_names(seen$reqs[[1]]), 3L)
    expect_identical(cred_header_names(seen$reqs[[2]]), character(0))
  }
})

test_that("a chain that returns to the first origin does not get them back", {
  # ADR-013 §6: ssrfr's no-restore rule. The hop back on example.com inherits
  # the plan the other.example hop was sent with, which had none.
  seen <- cred_mock_chain(list(
    "https://example.com/a.xml" = cred_redirect(
      "https://example.com/a.xml",
      "https://other.example/b.xml"
    ),
    "https://other.example/b.xml" = cred_redirect(
      "https://other.example/b.xml",
      "https://example.com/c.xml"
    ),
    "https://example.com/c.xml" = cred_ok("https://example.com/c.xml")
  ))
  fetch_source("https://example.com/a.xml", policy = cred_policy())

  expect_length(seen$reqs, 3L)
  expect_length(cred_header_names(seen$reqs[[1]]), 3L)
  expect_identical(cred_header_names(seen$reqs[[2]]), character(0))
  expect_identical(cred_header_names(seen$reqs[[3]]), character(0))
  expect_null(seen$reqs[[3]]$headers[["X-Env"]])
})

test_that("a 401 after the chain left its origin says the credentials stayed", {
  cred_mock_chain(list(
    "https://example.com/a.xml" = cred_redirect(
      "https://example.com/a.xml",
      "https://login.example/b.xml"
    ),
    "https://login.example/b.xml" = cred_redirect(
      "https://login.example/b.xml",
      "https://example.com/c.xml"
    ),
    "https://example.com/c.xml" = httr2::response(
      status_code = 401L,
      url = "https://example.com/c.xml"
    )
  ))
  cnd <- rlang::catch_cnd(
    fetch_source("https://example.com/a.xml", policy = cred_policy()),
    classes = "sitemapr_http_error"
  )
  expect_true(cnd$credentials_dropped)
  expect_match(conditionMessage(cnd), "credentials were not sent", fixed = TRUE)
  expect_match(conditionMessage(cnd), "ADR-013", fixed = TRUE)
})

test_that("a 401 on the first origin makes no claim about credentials", {
  cred_mock_chain(list(
    "https://example.com/a.xml" = httr2::response(
      status_code = 401L,
      url = "https://example.com/a.xml"
    )
  ))
  cnd <- rlang::catch_cnd(
    fetch_source("https://example.com/a.xml", policy = cred_policy()),
    classes = "sitemapr_http_error"
  )
  expect_false(cnd$credentials_dropped)
  expect_identical(
    conditionMessage(cnd),
    "HTTP 401 while fetching https://example.com/a.xml."
  )
})

# ---- page_fetch_follow() -----------------------------------------------------

test_that("page inspection drops credentials on a cross-origin hop", {
  seen <- cred_mock_chain(list(
    "https://example.com/p" = cred_redirect(
      "https://example.com/p",
      "https://other.example/q"
    ),
    "https://other.example/q" = cred_ok("https://other.example/q", "text/html")
  ))
  art <- page_fetch("https://example.com/p", policy = cred_policy())

  expect_identical(art$outcome, "usable_body")
  expect_length(cred_header_names(seen$reqs[[1]]), 3L)
  expect_identical(cred_header_names(seen$reqs[[2]]), character(0))
})

# ---- fetch_batch_follow() ----------------------------------------------------

test_that("the batch path drops credentials on a cross-origin hop only", {
  seen <- cred_mock_chain(list(
    "https://example.com/c1.xml" = cred_redirect(
      "https://example.com/c1.xml",
      "https://other.example/c1.xml"
    ),
    "https://example.com/c2.xml" = cred_redirect(
      "https://example.com/c2.xml",
      "https://example.com/c2b.xml"
    ),
    "https://other.example/c1.xml" = cred_ok("https://other.example/c1.xml"),
    "https://example.com/c2b.xml" = cred_ok("https://example.com/c2b.xml")
  ))
  fetch_batch_follow(
    urls = c("https://example.com/c1.xml", "https://example.com/c2.xml"),
    limits = fetch_limits(),
    user_agent = default_user_agent(),
    policy = cred_policy(),
    max_active = 2L
  )
  by_url <- stats::setNames(seen$reqs, vapply(seen$reqs, `[[`, "", "url"))

  expect_length(cred_header_names(by_url[["https://example.com/c1.xml"]]), 3L)
  expect_identical(
    cred_header_names(by_url[["https://other.example/c1.xml"]]),
    character(0)
  )
  expect_length(cred_header_names(by_url[["https://example.com/c2b.xml"]]), 3L)
})

# ---- https -> http fallback --------------------------------------------------

test_that("the inferred-scheme http fallback carries no credentials", {
  seen <- new.env(parent = emptyenv())
  seen$reqs <- list()
  httr2::local_mocked_responses(function(req) {
    seen$reqs[[length(seen$reqs) + 1L]] <- req
    if (startsWith(req$url, "https://")) {
      rlang::abort(
        "Could not connect",
        class = c("httr2_failure", "httr2_error")
      )
    }
    cred_ok(req$url)
  })
  fetch_source(
    "https://example.com/sitemap.xml",
    scheme_inferred = TRUE,
    policy = cred_policy()
  )

  expect_length(seen$reqs, 2L)
  expect_length(cred_header_names(seen$reqs[[1]]), 3L)
  expect_identical(cred_header_names(seen$reqs[[2]]), character(0))
})
