# One robots.txt per origin and call (#113): what a call got from an origin
# decides all its URLs there (robots_decide(), R/robots-facts.R).

skip_if_no_robots_check()
skip_if_not_installed("httr2")

robots_requests <- function(seen) {
  sum(endsWith(seen$urls, "/robots.txt"))
}

rr_pages <- list(
  "robots.txt" = "User-agent: *\nDisallow: /b",
  "index.xml" = op_index("one.xml", "two.xml", "three.xml", "b.xml"),
  "one.xml" = op_urlset("a1", "b1"),
  "two.xml" = op_urlset("a2", "b2"),
  "three.xml" = op_urlset("a3"),
  "b.xml" = op_urlset("b4")
)

rr_blocked <- function(findings) {
  refs <- findings$subject_ref[findings$code == "ROBOTS_DISALLOWED"]
  sort(utils::URLdecode(sub(".*#page-url:", "", refs)))
}

test_that("a call asks an origin for its robots.txt once", {
  blocked <- op_url(c("b1", "b2", "b4"))

  seen <- op_serve(rr_pages)
  one <- validate_sitemap(op_url("one.xml"), check_robots = TRUE)
  expect_identical(robots_requests(seen), 1L)
  expect_identical(rr_blocked(one), blocked[1])

  seen <- op_serve(rr_pages)
  index <- validate_sitemap(op_url("index.xml"), check_robots = TRUE)
  expect_identical(robots_requests(seen), 1L)
  expect_identical(rr_blocked(index), blocked)

  seen <- op_serve(rr_pages)
  names <- c("one.xml", "two.xml", "three.xml", "b.xml")
  several <- validate_sitemaps(op_url(names), check_robots = TRUE)
  expect_identical(robots_requests(seen), 1L)
  expect_identical(rr_blocked(several), blocked)

  # The next call asks again.
  validate_sitemap(op_url("one.xml"), check_robots = TRUE)
  expect_identical(robots_requests(seen), 2L)
})

test_that("all findings of a call rest on the first robots.txt it got", {
  asked <- new.env(parent = emptyenv())
  asked$times <- 0L
  answers <- list(
    function() list(status = 503L),
    function() "User-agent: *\nDisallow: /"
  )
  pages <- rr_pages
  pages[["robots.txt"]] <- function() {
    asked$times <- asked$times + 1L
    answers[[min(asked$times, 2L)]]()
  }
  op_serve(pages)
  findings <- validate_sitemap(op_url("index.xml"), check_robots = TRUE)
  robots <- findings$code[findings$layer == "robots"]
  expect_identical(asked$times, 1L)
  expect_identical(unique(robots), "ROBOTS_INDETERMINATE")
  expect_length(robots, 6L)
})

# A remembered robots.txt must decide each URL as a new request would.
rr_answers <- list(
  rules = "User-agent: *\nDisallow: /private\nAllow: /private/x\nDisallow: /*,",
  empty = "",
  bom = "\ufeffUser-agent: *\nDisallow: /private",
  latin1 = as.raw(c(charToRaw("User-agent: *\nDisallow: /caf"), 0xe9)),
  nul = as.raw(c(charToRaw("User-agent: *\nDisallow: /private\n"), 0x00)),
  other_2xx = list(status = 203L, body = "User-agent: *\nDisallow: /"),
  partial = list(status = 206L, body = "User-agent: *\nDisallow: /"),
  forbidden = list(status = 403L),
  missing = list(status = 404L),
  busy = list(status = 429L),
  down = list(status = 503L),
  slow = op_timeout,
  moved = list(status = 301L, headers = list(Location = op_url("moved")))
)

rr_urls <- c(
  op_url(c(
    "",
    "private",
    "private/x",
    "a,b",
    "a b",
    "caf%E9",
    "caf\u00e9",
    "%70rivate"
  )),
  "HTTPS://EXAMPLE.com:443/private/upper",
  "https://user@example.com/private/user",
  "https://example.com:99999/private",
  "https://example.com:8443/private"
)

# What robotstxtr itself says of `urls`, given all of them with the request.
rr_theirs <- function(urls, context) {
  got <- robots_decide_fetched(robots_engine_urls(urls), context)
  got$results$url <- urls
  list(
    urls = urls,
    decision = robots_decision_trichotomy(got$results, got$evidence),
    view = robots_findings_view(got$results, got$evidence)
  )
}

test_that("a remembered robots.txt decides as a new request would", {
  presets <- c("google", "rfc9309", "yandex", "bing")
  presets <- intersect(presets, robots_context_presets())
  expect_gt(length(presets), 1L)
  for (preset in presets) {
    for (name in names(rr_answers)) {
      label <- paste(preset, name)
      seen <- op_serve(list(
        "robots.txt" = rr_answers[[name]],
        moved = "User-agent: *\nDisallow: /private"
      ))
      context <- robots_context_preset(preset)
      theirs <- rr_theirs(rr_urls, context)
      expect_identical(
        unclass(robots_evaluate_facts(rr_urls, context))[names(theirs)],
        theirs,
        label = label
      )
      context$rules <- robots_rules_new()
      robots_evaluate_facts(op_url("first"), context)
      seen$urls <- character(0)
      known <- robots_evaluate_facts(rr_urls, context)
      expect_identical(unclass(known)[names(theirs)], theirs, label = label)
      # Only a body that cannot be kept as text is requested again. The port
      # 8443 is another origin.
      again <- sum(seen$urls == op_url("robots.txt"))
      expect_identical(again, as.integer(name == "nul"), label = label)
    }
  }
})

test_that("robots.txt is asked of the site of a URL, however it is spelled", {
  # robotstxtr reads some of these hosts as another site.
  odd <- c(
    "https://\uff45xample.com/private",
    "https://example\u3002com/private",
    "https://exam\u00adple.com/private",
    "https://example.com\\@evil.example/private"
  )
  rules <- "User-agent: *\nDisallow: /private\nDisallow: /@evil"
  for (urls in list(c(odd, op_url("private")), c(op_url("private"), odd))) {
    seen <- op_serve(list("robots.txt" = rules))
    context <- robots_context()
    context$rules <- robots_rules_new()
    facts <- robots_evaluate_facts(urls, context)
    expect_identical(facts$urls, urls)
    expect_identical(facts$decision, rep("disallow", length(urls)))
    # The order of the sources of a call changes nothing.
    one_by_one <- vapply(
      urls,
      function(url) robots_evaluate_facts(url, context)$decision,
      "",
      USE.NAMES = FALSE
    )
    expect_identical(one_by_one, facts$decision)
    expect_identical(seen$urls, op_url("robots.txt"))
  }
  seen <- op_serve(list())
  umlauts <- c("https://M\u00dcNCHEN.de/a", "https://m\u00fcnchen.de/b")
  robots_evaluate_facts(umlauts, robots_context())
  expect_identical(seen$urls, "https://xn--mnchen-3ya.de/robots.txt")
})

test_that("robotstxtr parses one address of a site on its own", {
  sent <- new.env(parent = emptyenv())
  decide <- robots_engine_decisions
  local_mocked_bindings(robots_engine_decisions = function(urls, context) {
    sent$urls <- c(sent$urls, urls)
    decide(urls, context)
  })
  seen <- op_serve(list("robots.txt" = "User-agent: *\nDisallow: /b"))
  urls <- c(op_url(c("a", "b", "%62")), "https://example.com:8443/b")
  facts <- robots_evaluate_facts(urls, robots_context())
  expect_identical(facts$urls, urls)
  expect_identical(facts$decision[1:3], c("allow", "disallow", "allow"))
  roots <- c(op_url(""), "https://example.com:8443/")
  expect_identical(sent$urls, roots)
  expect_identical(robots_requests(seen), 2L)
})

test_that("a site is not asked when robotstxtr refuses all its addresses", {
  seen <- op_serve(rr_pages)
  facts <- robots_evaluate_facts(
    op_url(c("a\\b", "c\td")),
    robots_context()
  )
  expect_identical(facts$decision, rep("undetermined", 2L))
  expect_length(seen$urls, 0L)
})

test_that("robots_refused() says what robotstxtr refuses", {
  urls <- c(
    rr_urls,
    "https://a.test;@b.test/",
    "https://a@b@c.test/",
    "https:///a.test/",
    "https://[::1]/",
    "https://a.test/\t",
    "https://xn--a.test/",
    "https://a.test/\u00e9?\u0142,+"
  )
  none <- list(
    product_token = NA_character_,
    policy_ruleset = "google",
    matcher_backend = "google"
  )
  error <- robots_engine_decisions(urls, none)$results$error_class
  expect_identical(
    robots_refused(urls),
    !is.na(error) & error == "robots_invalid_url"
  )
})
