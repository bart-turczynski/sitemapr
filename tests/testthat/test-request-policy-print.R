# Printing a policy or a login must not show a secret (#134).

all_shown <- function(x) {
  c(
    utils::capture.output(print(x)),
    format(x),
    paste("Using", x),
    sprintf("%s", x),
    toString(x),
    utils::capture.output(print(list(x)))
  )
}

test_that("a printed policy names what is set and hides the secrets", {
  policy <- request_policy(
    headers = list("X-Env" = "header-secret", Cookie = c("a=1", "cookie-2")),
    auth = request_auth_basic("ada", "pass-secret"),
    carry = "X-Env",
    retry = request_retry(max_tries = 4L),
    throttle = request_throttle(min_interval = 2),
    max_active = 3,
    fetch_allow_ranges = "10.20.0.0/16"
  )
  shown <- all_shown(policy)
  expect_no_match(shown, "secret|cookie-2|a=1")
  expect_equal(
    format(policy),
    c(
      "<sitemapr_request_policy>",
      "  headers: X-Env = <hidden>, Cookie = <hidden>",
      "  auth: basic, username = <hidden>, password = <hidden>",
      "  carry: X-Env",
      paste0(
        "  retry: max_tries = 4, statuses = 429/500/502/503/504, ",
        "backoff = 1 to 30 s"
      ),
      "  throttle: min_interval = 2 s",
      "  max_active: 3",
      "  safety_level: strict",
      "  fetch_allow_ranges: 10.20.0.0/16"
    )
  )
  expect_identical(utils::capture.output(print(policy)), format(policy))
  expect_invisible(print(policy))
})

test_that("a default policy prints only its safety level", {
  expect_equal(
    format(request_policy()),
    c("<sitemapr_request_policy>", "  safety_level: strict")
  )
})

test_that("a printed login hides the password and the token", {
  expect_no_match(all_shown(request_auth_bearer("tok-secret")), "secret")
  expect_no_match(all_shown(request_auth_basic("ada", "pw-secret")), "secret")
  # A token as the user name, with no password or any word.
  expect_no_match(all_shown(request_auth_basic("tok-secret", "X")), "secret")
  expect_no_match(all_shown(request_auth_basic("tok-secret", "")), "secret")
  expect_no_match(all_shown(request_auth_basic("tok-secret", NULL)), "secret")
})

test_that("a policy edited after it was built still prints without a secret", {
  policy <- request_policy(headers = list(A = "x"))
  policy$headers <- list("a-secret", B = "b-secret")
  policy$auth <- "c-secret"
  policy$carry <- "\xff"
  shown <- all_shown(policy)
  expect_no_match(shown, "secret")
  expect_match(
    shown,
    "headers: (no name) = <hidden>, B",
    fixed = TRUE,
    all = FALSE
  )
  policy$auth <- request_auth_basic("a\033[2J", "d-secret")
  policy$retry <- "\033"
  policy$throttle <- 3
  expect_no_match(all_shown(policy), "secret|\033")
})

test_that("the calls behind an error about a policy have no secret", {
  policy <- request_policy(auth = request_auth_bearer("tok-secret"))
  policy$max_active <- 0
  seen <- new.env(parent = emptyenv())
  expect_error(
    withCallingHandlers(
      check_policy_arg(policy),
      error = function(cnd) seen$calls <- sys.calls()
    ),
    class = "sitemapr_invalid_request_policy"
  )
  # The call of the constructor itself.
  text <- vapply(seen$calls, function(x) toString(deparse(x)), "")
  built <- text[startsWith(text, "(function (headers")]
  expect_length(built, 1L)
  expect_no_match(built, "tok-secret")
  policy$max_active <- NULL
  expect_identical(check_policy_arg(policy)$auth, policy$auth)
})
