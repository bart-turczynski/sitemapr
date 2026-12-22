# request_policy(safety_level =, fetch_allow_ranges =) and the reporting of a
# refused fetch apart from an invalid sitemap (ADR-013 §3, SITE-oxymkxdw).
#
# Offline: every hop goes through the fake ssrfr (helper-fake-ssrfr.R), which
# checks each URL with ssrfr's own ssrf_inspect_url() under the policy the
# engine built, so the downgrade and the private-address refusals are
# ssrfr's. One test reaches a loopback server through the real ssrfr.

skip_if_not_installed("httr2")

safety_urlset <- function(...) {
  paste0(
    '<urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">',
    paste0("<url><loc>", c(...), "</loc></url>", collapse = ""),
    "</urlset>"
  )
}

safety_index <- function(...) {
  paste0(
    '<sitemapindex xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">',
    paste0("<sitemap><loc>", c(...), "</loc></sitemap>", collapse = ""),
    "</sitemapindex>"
  )
}

# A server: `redirect` maps a URL to its 301 Location, `bodies` a URL to its
# body; anything else is a 404. Every requested URL lands in `seen$urls`.
safety_server <- function(bodies = list(), redirect = list(), seen = NULL) {
  function(req) {
    if (!is.null(seen)) {
      seen$urls <- c(seen$urls, req$url)
    }
    to <- redirect[[req$url]]
    if (!is.null(to)) {
      return(httr2::response(
        status_code = 301L,
        url = req$url,
        headers = list(Location = to)
      ))
    }
    body <- bodies[[req$url]]
    if (is.null(body)) {
      return(httr2::response(status_code = 404L, url = req$url))
    }
    ct <- if (endsWith(req$url, ".txt")) "text/plain" else "application/xml"
    if (endsWith(req$url, ".html") || endsWith(req$url, "/page")) {
      ct <- "text/html"
    }
    httr2::response(
      status_code = 200L,
      url = req$url,
      headers = list("Content-Type" = ct),
      body = if (is.raw(body)) body else charToRaw(body)
    )
  }
}

downgrade_server <- function(seen = NULL) {
  safety_server(
    bodies = list(
      "http://ex.com/new.xml" = safety_urlset("https://ex.com/a")
    ),
    redirect = list("https://ex.com/old.xml" = "http://ex.com/new.xml"),
    seen = seen
  )
}

# ---- the arguments -----------------------------------------------------------

test_that("the defaults are strict with no reopened range", {
  policy <- request_policy()
  expect_identical(policy$safety_level, "strict")
  expect_identical(policy$fetch_allow_ranges, character())
  ssrf <- fetch_ssrf_policy(fetch_limits(), "bot/1.0", policy = policy)
  expect_false(ssrf$allow_downgrade)
  # A policy built before the fields existed fetches as strict.
  legacy <- policy
  legacy$safety_level <- NULL
  legacy$fetch_allow_ranges <- NULL
  expect_identical(policy_safety_level(legacy), "strict")
  expect_identical(policy_allow_ranges(legacy), character())
})

test_that("crawler is ssrfr's allow_downgrade, and ranges its allow_ranges", {
  policy <- request_policy(
    safety_level = "crawler",
    fetch_allow_ranges = c(lan = "10.20.0.0/16")
  )
  # Returned as passed, without names.
  expect_identical(policy$fetch_allow_ranges, "10.20.0.0/16")
  ssrf <- fetch_ssrf_policy(fetch_limits(), "bot/1.0", policy = policy)
  expect_true(ssrf$allow_downgrade)
  expect_true(is.na(
    ssrfr::ssrf_inspect_url("https://10.20.3.4/s.xml", ssrf)$code
  ))
  expect_identical(
    ssrfr::ssrf_inspect_url("https://10.21.3.4/s.xml", ssrf)$code,
    "private"
  )
  # The ssrfr policy cache keys on both settings.
  strict <- fetch_ssrf_policy(fetch_limits(), "bot/1.0")
  expect_false(strict$allow_downgrade)
  expect_identical(
    ssrfr::ssrf_inspect_url("https://10.20.3.4/s.xml", strict)$code,
    "private"
  )
})

test_that("a bad safety_level is an error when the policy is built", {
  for (bad in list("trusted", NA_character_, c("strict", "crawler"), 1, "")) {
    expect_error(
      request_policy(safety_level = bad),
      class = "sitemapr_invalid_safety_level"
    )
  }
  cnd <- rlang::catch_cnd(request_policy(safety_level = "Strict"))
  expect_s3_class(cnd, "sitemapr_invalid_request_policy")
  expect_identical(
    conditionMessage(cnd),
    "`safety_level` must be one of \"strict\", \"crawler\"."
  )
})

test_that("a bad fetch_allow_ranges entry is an error when built", {
  for (bad in list(
    10,
    NA_character_,
    "",
    "not-a-range",
    "10.0.0.1/8",
    "10.0.0.0/8 ",
    "10.é.0.0/8"
  )) {
    expect_error(
      request_policy(fetch_allow_ranges = bad),
      class = "sitemapr_invalid_fetch_allow_ranges"
    )
  }
  cnd <- rlang::catch_cnd(
    request_policy(fetch_allow_ranges = c("10.0.0.0/8", "bogus"))
  )
  expect_s3_class(cnd, "sitemapr_invalid_request_policy")
  expect_match(conditionMessage(cnd), "Entry 2 is not a range.", fixed = TRUE)
})

test_that("an exact cloud-metadata endpoint is refused, not 'not a range'", {
  # ssrfr 1.1.0 refuses such an entry while building the policy; older ones
  # admit it. Either way the caller hears it is an endpoint (ROBO-yecdcaqx).
  for (entry in c("169.254.169.254/32", "fd00:ec2::254/128")) {
    cnd <- rlang::catch_cnd(request_policy(fetch_allow_ranges = entry))
    expect_s3_class(cnd, "sitemapr_invalid_fetch_allow_ranges")
    expect_match(
      conditionMessage(cnd),
      "would reopen a cloud provider metadata endpoint",
      fixed = TRUE
    )
  }
  # A wider range holding an endpoint is accepted: ssrfr keeps the endpoint
  # refused under it.
  policy <- request_policy(fetch_allow_ranges = "169.254.0.0/16")
  ssrf <- fetch_ssrf_policy(fetch_limits(), "bot/1.0", policy = policy)
  expect_identical(
    ssrfr::ssrf_inspect_url("http://169.254.169.254/", ssrf)$code,
    "cloud-metadata"
  )
})

# ---- safety_level: the downgrade hop -----------------------------------------

test_that("strict refuses an https to http redirect; crawler follows it", {
  seen <- new.env(parent = emptyenv())
  httr2::local_mocked_responses(downgrade_server(seen))

  cnd <- rlang::catch_cnd(
    fetch_source("https://ex.com/old.xml"),
    classes = "sitemapr_scheme_downgrade"
  )
  expect_s3_class(cnd, "sitemapr_ssrf_blocked")
  expect_false("http://ex.com/new.xml" %in% seen$urls)

  meta <- fetch_source(
    "https://ex.com/old.xml",
    policy = request_policy(safety_level = "crawler")
  )
  expect_identical(meta$status, 200L)
  expect_identical(meta$final_url, "http://ex.com/new.xml")
  expect_identical(
    meta$redirect_chain[[1L]],
    c("https://ex.com/old.xml", "http://ex.com/new.xml")
  )
})

test_that("crawler drops credentials on the downgrade hop", {
  seen <- new.env(parent = emptyenv())
  seen$auth <- list()
  httr2::local_mocked_responses(function(req) {
    seen$auth[[req$url]] <- req$headers[["Authorization"]]
    downgrade_server()(req)
  })
  fetch_source(
    "https://ex.com/old.xml",
    policy = request_policy(
      safety_level = "crawler",
      auth = request_auth_bearer("t")
    )
  )
  expect_false(is.null(seen$auth[["https://ex.com/old.xml"]]))
  expect_null(seen$auth[["http://ex.com/new.xml"]])
})

test_that("crawler still counts the downgrade hop against the budget", {
  httr2::local_mocked_responses(downgrade_server())
  expect_error(
    fetch_source(
      "https://ex.com/old.xml",
      limits = fetch_limits(max_redirects = 0L),
      policy = request_policy(safety_level = "crawler")
    ),
    class = "sitemapr_redirect_limit"
  )
})

test_that("safety_level reaches sitemaps, probes and index children", {
  httr2::local_mocked_responses(safety_server(
    bodies = list(
      "https://ex.com/index.xml" = safety_index("https://ex.com/old.xml"),
      "http://ex.com/new.xml" = safety_urlset("https://ex.com/a")
    ),
    redirect = list("https://ex.com/old.xml" = "http://ex.com/new.xml")
  ))
  crawler <- request_policy(safety_level = "crawler")

  expect_error(
    read_sitemap("https://ex.com/old.xml"),
    class = "sitemapr_scheme_downgrade"
  )
  rows <- read_sitemap("https://ex.com/old.xml", policy = crawler)
  expect_identical(rows$loc, "https://ex.com/a")

  expect_identical(
    probe_url("https://ex.com/old.xml")$detected_type,
    "fetch_error"
  )
  expect_identical(
    probe_url("https://ex.com/old.xml", policy = crawler)$detected_type,
    "sitemap"
  )

  strict_tree <- audit_tree(suppressWarnings(
    audit_sitemap("https://ex.com/index.xml")
  ))
  child <- strict_tree[strict_tree$sitemap_url == "https://ex.com/old.xml", ]
  expect_identical(child$status, "rejected")
  expect_identical(child$reason, "blocked")

  crawler_audit <- audit_sitemap("https://ex.com/index.xml", policy = crawler)
  expect_identical(audit_urls(crawler_audit)$loc, "https://ex.com/a")
})

test_that("safety_level reaches the robots.txt discovery fetch", {
  seen <- new.env(parent = emptyenv())
  httr2::local_mocked_responses(safety_server(
    bodies = list(
      "http://ex.com/robots.txt" = "Sitemap: https://ex.com/s.xml",
      "https://ex.com/s.xml" = safety_urlset("https://ex.com/a")
    ),
    redirect = list("https://ex.com/robots.txt" = "http://ex.com/robots.txt"),
    seen = seen
  ))
  strict <- sitemap_tree("https://ex.com", use_known_paths = FALSE)
  expect_false("https://ex.com/s.xml" %in% strict$sitemap_url)

  crawler <- sitemap_tree(
    "https://ex.com",
    use_known_paths = FALSE,
    policy = request_policy(safety_level = "crawler")
  )
  expect_true("https://ex.com/s.xml" %in% crawler$sitemap_url)
})

test_that("safety_level reaches page inspection", {
  httr2::local_mocked_responses(safety_server(
    bodies = list(
      "https://ex.com/s.xml" = safety_urlset("https://ex.com/page"),
      "http://ex.com/page" = "<!doctype html><html><head></head></html>"
    ),
    redirect = list("https://ex.com/page" = "http://ex.com/page")
  ))
  strict <- suppressWarnings(validate_sitemap(
    "https://ex.com/s.xml",
    inspect_pages = TRUE
  ))
  expect_true("PAGE_SSRF_BLOCKED" %in% strict$code)

  crawler <- suppressWarnings(validate_sitemap(
    "https://ex.com/s.xml",
    inspect_pages = TRUE,
    policy = request_policy(safety_level = "crawler")
  ))
  expect_false("PAGE_SSRF_BLOCKED" %in% crawler$code)
})

# ---- fetch_allow_ranges: a listed private range ------------------------------

test_that("a private address is reached only when its range is listed", {
  seen <- new.env(parent = emptyenv())
  httr2::local_mocked_responses(safety_server(
    bodies = list(
      "https://10.20.1.1/s.xml" = safety_urlset("https://10.20.1.1/a"),
      "https://10.30.1.1/s.xml" = safety_urlset("https://10.30.1.1/a")
    ),
    seen = seen
  ))
  listed <- request_policy(fetch_allow_ranges = "10.20.0.0/16")

  cnd <- rlang::catch_cnd(
    read_sitemap("https://10.20.1.1/s.xml"),
    classes = "sitemapr_ssrf_blocked"
  )
  expect_identical(cnd$reason, "private")
  expect_null(seen$urls)

  rows <- read_sitemap("https://10.20.1.1/s.xml", policy = listed)
  expect_identical(rows$loc, "https://10.20.1.1/a")

  # Another private range stays refused under the same policy.
  expect_error(
    read_sitemap("https://10.30.1.1/s.xml", policy = listed),
    class = "sitemapr_ssrf_blocked"
  )
  expect_identical(seen$urls, "https://10.20.1.1/s.xml")
})

test_that("a listed range reaches index children and declared sitemaps", {
  httr2::local_mocked_responses(safety_server(
    bodies = list(
      "https://ex.com/index.xml" = safety_index("https://10.20.1.1/s.xml"),
      "https://ex.com/robots.txt" = "Sitemap: https://10.20.1.1/s.xml",
      "https://10.20.1.1/s.xml" = safety_urlset("https://10.20.1.1/a")
    )
  ))
  listed <- request_policy(fetch_allow_ranges = "10.20.0.0/16")

  tree <- audit_tree(suppressWarnings(
    audit_sitemap("https://ex.com/index.xml")
  ))
  expect_identical(tree$reason[tree$depth == 1L], "blocked")
  a <- audit_sitemap("https://ex.com/index.xml", policy = listed)
  expect_identical(audit_urls(a)$loc, "https://10.20.1.1/a")

  root <- suppressWarnings(audit_sitemap(
    "https://ex.com",
    from = "root",
    use_known_paths = FALSE
  ))
  f <- audit_findings(root)
  expect_true("FETCH_SSRF_BLOCKED" %in% f$code)
  root <- audit_sitemap(
    "https://ex.com",
    from = "root",
    use_known_paths = FALSE,
    policy = listed
  )
  expect_false("FETCH_SSRF_BLOCKED" %in% audit_findings(root)$code)
  expect_identical(audit_urls(root)$loc, "https://10.20.1.1/a")
})

test_that("a listed loopback range reaches a server through the real ssrfr", {
  skip_if_not_installed("webfakes")
  app <- webfakes::new_app()
  app$get("/s.xml", function(req, res) {
    res$set_type("application/xml")
    res$send(safety_urlset("https://ex.com/a"))
  })
  server <- webfakes::local_app_process(app)
  url <- server$url("/s.xml")

  cnd <- rlang::catch_cnd(read_sitemap(url), classes = "sitemapr_ssrf_blocked")
  expect_identical(cnd$reason, "loopback")

  rows <- read_sitemap(
    url,
    policy = request_policy(fetch_allow_ranges = "127.0.0.0/8")
  )
  expect_identical(rows$loc, "https://ex.com/a")
})

# ---- refused is not invalid --------------------------------------------------

test_that("a refused fetch and an invalid sitemap are told apart", {
  httr2::local_mocked_responses(safety_server(
    bodies = list(
      "https://ex.com/invalid.xml" = safety_urlset("/relative-path"),
      "http://ex.com/new.xml" = safety_urlset("https://ex.com/a")
    ),
    redirect = list("https://ex.com/old.xml" = "http://ex.com/new.xml")
  ))
  out <- suppressWarnings(validate_sitemaps(c(
    "https://ex.com/old.xml",
    "https://10.20.1.1/s.xml",
    "https://ex.com/invalid.xml"
  )))
  refused <- out[out$code == "FETCH_SSRF_BLOCKED", ]
  expect_setequal(
    refused$subject_ref,
    vapply(
      c("https://ex.com/old.xml", "https://10.20.1.1/s.xml"),
      sitemap_subject_ref,
      character(1)
    )
  )
  expect_identical(unique(refused$layer), "fetch")
  expect_identical(unique(refused$severity), "fatal")

  invalid <- out[
    out$subject_ref != refused$subject_ref[[1L]] &
      out$subject_ref != refused$subject_ref[[2L]],
  ]
  expect_gt(nrow(invalid), 0L)
  expect_false(any(invalid$layer == "fetch"))

  # A refusal is never FETCH_FAILED.
  expect_false("FETCH_FAILED" %in% out$code)

  # The audit reports it the same way.
  a <- suppressWarnings(audit_sitemap(c(
    "https://10.20.1.1/s.xml",
    "https://ex.com/invalid.xml"
  )))
  f <- audit_findings(a)
  blocked <- f[f$code == "FETCH_SSRF_BLOCKED", ]
  expect_identical(
    blocked$subject_ref,
    sitemap_subject_ref("https://10.20.1.1/s.xml")
  )
  invalid_ref <- sitemap_subject_ref("https://ex.com/invalid.xml")
  expect_false("FETCH_SSRF_BLOCKED" %in% f$code[f$subject_ref == invalid_ref])
})

test_that("every refusal maps to FETCH_SSRF_BLOCKED, the rest do not", {
  blocked <- rlang::catch_cnd(rlang::abort(
    "x",
    class = "sitemapr_ssrf_blocked",
    reason = "private"
  ))
  downgrade <- rlang::catch_cnd(rlang::abort(
    "x",
    class = c("sitemapr_scheme_downgrade", "sitemapr_ssrf_blocked")
  ))
  timeout <- rlang::catch_cnd(rlang::abort("x", class = "sitemapr_timeout"))
  expect_identical(fetch_failure_code(blocked), "FETCH_SSRF_BLOCKED")
  expect_identical(fetch_failure_code(downgrade), "FETCH_SSRF_BLOCKED")
  expect_identical(fetch_failure_code(timeout), "FETCH_TIMEOUT")
  expect_identical(fetch_failure_code(NULL), "FETCH_FAILED")
  reg <- findings_registry()
  row <- reg[reg$code == "FETCH_SSRF_BLOCKED", ]
  expect_identical(row$status, "active")
  expect_identical(row$severity, "fatal")
  # The sibling still emits it at `error`: an open reconciliation item.
  expect_identical(row$reconcile, "open")
})

test_that("a URL ssrfr cannot read is a failed fetch, not a refusal", {
  # ssrfr's `parse` and `malformed-address` reasons say the URL could not be
  # read; they are not the fetch policy refusing it.
  for (reason in c("parse", "malformed-address")) {
    cnd <- rlang::catch_cnd(rlang::abort(
      "x",
      class = "sitemapr_ssrf_blocked",
      reason = reason
    ))
    expect_false(fetch_policy_refusal(cnd))
    expect_identical(fetch_failure_code(cnd), "FETCH_FAILED")
  }
  for (url in c("sitemap2.xml", "http://exa mple.com/x")) {
    child <- fetch_child_source(url, fetch_limits(), "bot/1.0")
    expect_s3_class(child, "sitemapr_ssrf_blocked")
    expect_false(fetch_policy_refusal(child))
    cnd <- rlang::catch_cnd(
      fetch_source(url),
      classes = "sitemapr_ssrf_blocked"
    )
    expect_identical(cnd$reason, "parse")
    expect_identical(fetch_failure_code(cnd), "FETCH_FAILED")
  }
})

test_that("an index child with a relative or malformed loc is unfetchable", {
  httr2::local_mocked_responses(safety_server(
    bodies = list(
      "https://ex.com/index.xml" = safety_index(
        "sitemap2.xml",
        "http://exa mple.com/x"
      )
    )
  ))
  v <- suppressWarnings(validate_sitemap("https://ex.com/index.xml"))
  expect_false("FETCH_SSRF_BLOCKED" %in% v$code)
  # The relative loc is PROTOCOL_URL_NOT_ABSOLUTE on the index, not a failed
  # fetch; the absolute loc ssrfr cannot parse is FETCH_FAILED.
  expect_identical(
    v$subject_ref[v$code == "FETCH_FAILED"],
    "http://exa mple.com/x"
  )
  expect_true("PROTOCOL_URL_NOT_ABSOLUTE" %in% v$code)
  a <- suppressWarnings(audit_sitemap("https://ex.com/index.xml"))
  tree <- audit_tree(a)
  expect_true(all(tree$reason[tree$depth == 1L] == "unfetchable"))
  expect_false("FETCH_SSRF_BLOCKED" %in% audit_findings(a)$code)
  expect_identical(sum(audit_findings(a)$code == "FETCH_FAILED"), 1L)
})

test_that("a refused index child is a FETCH_SSRF_BLOCKED finding", {
  child <- "https://10.20.1.1/s.xml"
  httr2::local_mocked_responses(safety_server(
    bodies = list(
      "https://ex.com/index.xml" = safety_index(
        child,
        "https://ex.com/ok.xml"
      ),
      "https://ex.com/ok.xml" = safety_urlset("https://ex.com/a")
    )
  ))
  v <- suppressWarnings(validate_sitemap("https://ex.com/index.xml"))
  hit <- v[v$code == "FETCH_SSRF_BLOCKED", ]
  expect_identical(nrow(hit), 1L)
  expect_identical(hit$subject_ref, sitemap_subject_ref(child))
  expect_identical(hit$layer, "fetch")
  expect_identical(hit$severity, "fatal")

  # The report cannot call the check passed for that run.
  a <- suppressWarnings(audit_sitemap("https://ex.com/index.xml"))
  states <- report_check_states(
    audit_urls(a),
    audit_sources(a),
    audit_findings(a)
  )
  state <- states$state[states$code == "FETCH_SSRF_BLOCKED"]
  expect_identical(state, "fired")

  # Listing the range clears it.
  listed <- suppressWarnings(validate_sitemap(
    "https://ex.com/index.xml",
    policy = request_policy(fetch_allow_ranges = "10.20.0.0/16")
  ))
  expect_false("FETCH_SSRF_BLOCKED" %in% listed$code)
})

test_that("an index child that fails to fetch is a FETCH_FAILED finding", {
  gone <- "https://ex.com/gone.xml"
  down <- "https://down.ex.com/s.xml"
  serve <- safety_server(
    bodies = list(
      "https://ex.com/index.xml" = safety_index(
        gone,
        down,
        "https://ex.com/ok.xml"
      ),
      "https://ex.com/ok.xml" = safety_urlset("https://ex.com/a")
    )
  )
  httr2::local_mocked_responses(function(req) {
    if (identical(req$url, down)) {
      rlang::abort("connection refused", class = "httr2_failure")
    }
    serve(req)
  })

  # One finding per failed child, in the fetch layer, on that child; the
  # sibling that fetched is not blamed.
  for (f in list(
    suppressWarnings(validate_sitemap("https://ex.com/index.xml")),
    audit_findings(suppressWarnings(audit_sitemap("https://ex.com/index.xml")))
  )) {
    hit <- f[f$code == "FETCH_FAILED", ]
    expect_identical(nrow(hit), 2L)
    expect_setequal(
      hit$subject_ref,
      c(sitemap_subject_ref(gone), sitemap_subject_ref(down))
    )
    expect_identical(unique(hit$layer), "fetch")
    expect_identical(unique(hit$severity), "fatal")
    expect_identical(unique(hit$subject_type), "source")
    expect_false("FETCH_SSRF_BLOCKED" %in% f$code)
  }

  # The report cannot call the check passed for that run.
  a <- suppressWarnings(audit_sitemap("https://ex.com/index.xml"))
  states <- report_check_states(
    audit_urls(a),
    audit_sources(a),
    audit_findings(a)
  )
  expect_identical(states$state[states$code == "FETCH_FAILED"], "fired")
})

test_that("a child with no loc gets no FETCH_FAILED of its own", {
  httr2::local_mocked_responses(safety_server(
    bodies = list(
      "https://ex.com/index.xml" = paste0(
        '<sitemapindex xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">',
        "<sitemap><lastmod>2024-01-01</lastmod></sitemap>",
        "</sitemapindex>"
      )
    )
  ))
  for (mode in c("strict", "non-strict")) {
    v <- suppressWarnings(
      validate_sitemap("https://ex.com/index.xml", mode = mode)
    )
    expect_false("FETCH_FAILED" %in% v$code)
    expect_false(anyNA(v$subject_ref))
    expect_false("fatal" %in% v$severity)
  }
})

# An index child with no loc (NA) or a blank one (empty, or only whitespace)
# (SITE-brphivwe). The tests below assert that both are reported as a missing
# loc: an unfetchable child, with no error and no FETCH_FAILED of its own.
blank_loc_server <- function(entry) {
  safety_server(
    bodies = list(
      "https://ex.com/index.xml" = paste0(
        '<sitemapindex xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">',
        entry,
        "<sitemap><loc>https://ex.com/ok.xml</loc></sitemap>",
        "</sitemapindex>"
      ),
      "https://ex.com/ok.xml" = safety_urlset("https://ex.com/a")
    )
  )
}
no_loc_child <- "<sitemap><lastmod>2024-01-01</lastmod></sitemap>"
empty_loc_child <- "<sitemap><loc></loc></sitemap>"
blank_loc_child <- "<sitemap><loc>   </loc></sitemap>"

test_that("a child with no loc is read as unfetchable, with no error", {
  httr2::local_mocked_responses(blank_loc_server(no_loc_child))
  r <- suppressWarnings(read_sitemap("https://ex.com/index.xml"))
  expect_true(any(attr(r, "problems")$category == "fetch"))
  tree <- suppressWarnings(sitemap_tree(
    "https://ex.com/index.xml",
    from = "sitemap",
    use_robots = FALSE,
    use_known_paths = FALSE
  ))
  missing <- is.na(tree$sitemap_url) & tree$depth == 1L
  expect_identical(tree$status[missing], "rejected")
  expect_identical(tree$reason[missing], "unfetchable")
})

# A blank loc is judged by the schema check and reported as a missing loc is:
# an unfetchable child, with no fetch failure of its own (SITE-brphivwe).
expect_blank_loc_findings <- function(entry, max_active) {
  url <- "https://ex.com/index.xml"
  httr2::local_mocked_responses(blank_loc_server(entry))
  v <- suppressWarnings(validate_sitemap(
    url,
    policy = request_policy(max_active = max_active)
  ))
  expect_true(any(
    v$code == "SCHEMA_INVALID" & grepl("#field:loc$", v$subject_ref)
  ))
  expect_false("FETCH_FAILED" %in% v$code)
  expect_false("fatal" %in% v$severity)
  a <- suppressWarnings(audit_sitemap(url, max_active = max_active))
  expect_false("FETCH_FAILED" %in% audit_findings(a)$code)
  expect_identical(audit_urls(a)$loc, "https://ex.com/a")
}

test_that("a blank index child loc returns findings, not a base-R error", {
  for (entry in c(empty_loc_child, blank_loc_child)) {
    for (ma in c(1L, 2L)) {
      expect_blank_loc_findings(entry, ma)
    }
  }
})

# The read and the tree of a blank loc match those of a missing loc.
blank_loc_read <- function(entry, max_active) {
  url <- "https://ex.com/index.xml"
  httr2::local_mocked_responses(blank_loc_server(entry))
  r <- suppressWarnings(read_sitemap(url, max_active = max_active))
  tree <- suppressWarnings(sitemap_tree(
    url,
    from = "sitemap",
    use_robots = FALSE,
    use_known_paths = FALSE,
    max_active = max_active
  ))
  list(loc = r$loc, problems = attr(r, "problems"), tree = tree)
}

test_that("a blank index child loc reads as a missing one does", {
  for (ma in c(1L, 2L)) {
    missing <- blank_loc_read(no_loc_child, ma)
    for (entry in c(empty_loc_child, blank_loc_child)) {
      got <- blank_loc_read(entry, ma)
      expect_identical(got$loc, missing$loc)
      expect_identical(got$problems, missing$problems)
      expect_identical(got$tree, missing$tree)
    }
  }
})

test_that("repeated blank and missing child locs dedup to one row", {
  for (entry in c(
    paste0(empty_loc_child, blank_loc_child),
    paste0(empty_loc_child, no_loc_child)
  )) {
    got <- blank_loc_read(entry, 1L)
    expect_identical(
      sum(!is.na(got$tree$reason) & got$tree$reason == "unfetchable"),
      1L
    )
  }
})

test_that("a blank loc inside a nested index is reported, not aborted", {
  url <- "https://ex.com/index.xml"
  httr2::local_mocked_responses(safety_server(
    bodies = list(
      "https://ex.com/index.xml" = safety_index("https://ex.com/nested.xml"),
      "https://ex.com/nested.xml" = safety_index("", "https://ex.com/ok.xml"),
      "https://ex.com/ok.xml" = safety_urlset("https://ex.com/a")
    )
  ))
  v <- suppressWarnings(validate_sitemap(url))
  expect_false("FETCH_FAILED" %in% v$code)
  expect_false("fatal" %in% v$severity)
  a <- suppressWarnings(audit_sitemap(url))
  expect_identical(audit_urls(a)$loc, "https://ex.com/a")
  tree <- suppressWarnings(sitemap_tree(
    url,
    from = "sitemap",
    use_robots = FALSE,
    use_known_paths = FALSE
  ))
  expect_true(any(
    tree$depth == 2L & tree$status == "rejected" & tree$reason == "unfetchable"
  ))
})

test_that("a missing or blank child loc is reported on its index", {
  for (entry in c(no_loc_child, empty_loc_child, blank_loc_child)) {
    r <- blank_loc_read(entry, 1L)
    expect_identical(
      r$problems$message[r$problems$category == "fetch"],
      paste(
        "Sitemap index https://ex.com/index.xml lists a child with an empty",
        "or missing <loc>; skipped."
      )
    )
  }
})

# Two indexes, each with a blank or missing loc: the blank child is reported
# before the cycle and depth gates, so no key is recorded for it and no
# INDEX_CYCLE_DETECTED or INDEX_DEPTH_EXCEEDED finding follows (SITE-brphivwe).
nested_blank_server <- function(
  root_entry,
  nested_entry,
  nested_open = NULL
) {
  ns <- '<sitemapindex xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">'
  safety_server(
    bodies = list(
      "https://ex.com/index.xml" = paste0(
        ns,
        root_entry,
        "<sitemap><loc>https://ex.com/nested.xml</loc></sitemap>",
        "</sitemapindex>"
      ),
      "https://ex.com/nested.xml" = paste0(
        if (is.null(nested_open)) ns else nested_open,
        nested_entry,
        "<sitemap><loc>https://ex.com/ok.xml</loc></sitemap>",
        "</sitemapindex>"
      ),
      "https://ex.com/ok.xml" = safety_urlset("https://ex.com/a")
    )
  )
}
nested_blank_pairs <- list(
  c(empty_loc_child, empty_loc_child),
  c(blank_loc_child, blank_loc_child),
  c(no_loc_child, no_loc_child),
  c(empty_loc_child, no_loc_child),
  c(no_loc_child, blank_loc_child)
)

expect_nested_blank_clean <- function(pair) {
  url <- "https://ex.com/index.xml"
  httr2::local_mocked_responses(nested_blank_server(pair[[1]], pair[[2]]))
  v <- suppressWarnings(validate_sitemap(url))
  expect_false(any(
    v$code %in%
      c(
        "INDEX_CYCLE_DETECTED",
        "INDEX_DEPTH_EXCEEDED",
        "FETCH_FAILED"
      )
  ))
  a <- suppressWarnings(audit_sitemap(url))
  expect_identical(audit_urls(a)$loc, "https://ex.com/a")
  tree <- suppressWarnings(sitemap_tree(
    url,
    from = "sitemap",
    use_robots = FALSE,
    use_known_paths = FALSE
  ))
  expect_equal(sort(tree$depth[which(tree$reason == "unfetchable")]), c(1, 2))
}

test_that("blank locs at two index levels make no cycle or depth finding", {
  for (pair in nested_blank_pairs) {
    expect_nested_blank_clean(pair)
  }
})

# A spy on the cache lookup and on the prefetch dispatch, so a blank loc that
# reaches either is recorded (SITE-brphivwe).
blank_loc_spy <- function(entry, max_active) {
  url <- "https://ex.com/index.xml"
  rec <- new.env(parent = emptyenv())
  rec$lookups <- character(0)
  rec$dispatched <- character(0)
  real_lookup <- child_fetch_cached
  real_dispatch <- fetch_batch_into_cache
  testthat::local_mocked_bindings(
    child_fetch_cached = function(
      child_url,
      user_agent,
      net_limits,
      policy,
      acc
    ) {
      rec$lookups <- c(rec$lookups, child_url)
      real_lookup(child_url, user_agent, net_limits, policy, acc)
    },
    fetch_batch_into_cache = function(urls, ...) {
      rec$dispatched <- c(rec$dispatched, urls)
      real_dispatch(urls, ...)
    }
  )
  httr2::local_mocked_responses(blank_loc_server(entry))
  suppressWarnings(validate_sitemap(
    url,
    policy = request_policy(max_active = max_active)
  ))
  rec
}

test_that("a blank child loc never reaches the cache lookup or a fetch", {
  for (entry in c(no_loc_child, empty_loc_child, blank_loc_child)) {
    for (ma in c(1L, 2L)) {
      rec <- blank_loc_spy(entry, ma)
      expect_identical(rec$lookups, "https://ex.com/ok.xml")
      expect_identical(
        rec$dispatched,
        if (ma > 1L) "https://ex.com/ok.xml" else character(0)
      )
    }
  }
})

test_that("a sitemap that fails as a source and as a child is one finding", {
  gone <- "https://ex.com/gone.xml"
  httr2::local_mocked_responses(safety_server(
    bodies = list("https://ex.com/index.xml" = safety_index(gone))
  ))
  v <- suppressWarnings(
    validate_sitemaps(c("https://ex.com/index.xml", gone))
  )
  expect_identical(
    v$subject_ref[v$code == "FETCH_FAILED"],
    sitemap_subject_ref(gone)
  )
})

# An index whose children time out, run over the body ceiling, loop past the
# redirect limit, or fetch (SITE-dmpiqaum). The good child's body is exactly
# `abort_ceiling` bytes, so a body at the ceiling is not over it.
abort_slow <- "https://ex.com/slow.xml"
abort_big <- "https://ex.com/big.xml"
abort_loop <- "https://ex.com/loop.xml"
abort_ok <- "https://ex.com/ok.xml"
abort_ok_body <- safety_urlset(sprintf("https://ex.com/page-%02d", 1:12))
abort_ceiling <- nchar(abort_ok_body, type = "bytes")
abort_server <- function() {
  serve <- safety_server(
    bodies = list(
      "https://ex.com/index.xml" = safety_index(
        abort_slow,
        abort_big,
        abort_loop,
        abort_ok
      ),
      "https://ex.com/big.xml" = paste0(abort_ok_body, strrep(" ", 64L)),
      "https://ex.com/ok.xml" = abort_ok_body
    ),
    redirect = list(
      "https://ex.com/loop.xml" = "https://ex.com/loop2.xml",
      "https://ex.com/loop2.xml" = "https://ex.com/loop.xml"
    )
  )
  function(req) {
    if (identical(req$url, abort_slow)) {
      rlang::abort(
        "Timeout was reached",
        class = c("httr2_timeout", "httr2_failure", "httr2_error")
      )
    }
    serve(req)
  }
}

abort_validate <- function(max_active = 1L) {
  suppressWarnings(validate_sitemap(
    "https://ex.com/index.xml",
    limits = fetch_limits(max_bytes = abort_ceiling),
    policy = request_policy(max_active = max_active)
  ))
}

abort_audit <- function(max_active = 1L) {
  suppressWarnings(audit_sitemap(
    "https://ex.com/index.xml",
    limits = fetch_limits(max_bytes = abort_ceiling),
    max_active = max_active
  ))
}

# The fetch-layer findings on one child, as `code` values.
child_fetch_codes <- function(f, child) {
  f$code[f$layer == "fetch" & f$subject_ref == sitemap_subject_ref(child)]
}

test_that("an index child that times out or is over the ceiling is reported", {
  httr2::local_mocked_responses(abort_server())
  for (f in list(abort_validate(), audit_findings(abort_audit()))) {
    expect_identical(child_fetch_codes(f, abort_slow), "FETCH_TIMEOUT")
    expect_identical(
      child_fetch_codes(f, abort_big),
      "FETCH_BODY_CEILING_EXCEEDED"
    )
    expect_identical(child_fetch_codes(f, abort_loop), "FETCH_FAILED")
    expect_identical(child_fetch_codes(f, abort_ok), character(0))
    for (code in c("FETCH_TIMEOUT", "FETCH_BODY_CEILING_EXCEEDED")) {
      hit <- f[f$code == code, ]
      expect_identical(nrow(hit), 1L)
      expect_identical(hit$severity, "fatal")
      expect_identical(hit$subject_type, "source")
    }
  }
  a <- abort_audit()
  expect_identical(nrow(audit_urls(a)), 12L)
  states <- report_check_states(
    audit_urls(a),
    audit_sources(a),
    audit_findings(a)
  )
  for (code in c("FETCH_TIMEOUT", "FETCH_BODY_CEILING_EXCEEDED")) {
    expect_identical(states$state[states$code == code], "fired")
  }
})

test_that("a child's fetch finding is the same under max_active = 2", {
  httr2::local_mocked_responses(abort_server())
  v <- abort_validate(2L)
  expect_identical(child_fetch_codes(v, abort_slow), "FETCH_TIMEOUT")
  expect_identical(
    child_fetch_codes(v, abort_big),
    "FETCH_BODY_CEILING_EXCEEDED"
  )
  expect_identical(v, abort_validate(1L))
  expect_identical(
    audit_findings(abort_audit(2L)),
    audit_findings(abort_audit(1L))
  )
})

test_that("a child that times out as a source and a child is one finding", {
  httr2::local_mocked_responses(abort_server())
  v <- suppressWarnings(
    validate_sitemaps(c("https://ex.com/index.xml", abort_slow))
  )
  expect_identical(
    v$code[v$subject_ref == sitemap_subject_ref(abort_slow)],
    "FETCH_TIMEOUT"
  )
})

# A blank or missing loc inside a nested index (SITE-dmpiqaum). The root's own
# schema check sees only the root's entries; the nested entry gets what the
# nested index's own XSD check gives it when that index is submitted.
nested_loc_findings <- function(entry, nested_open = NULL) {
  url <- "https://ex.com/index.xml"
  httr2::local_mocked_responses(nested_blank_server("", entry, nested_open))
  list(
    suppressWarnings(validate_sitemap(url)),
    audit_findings(suppressWarnings(audit_sitemap(url)))
  )
}

# SCHEMA_INVALID rows on the nested index, in the columns a finding is judged
# by, and the nested index's own rows when it is submitted alone.
nested_loc_cols <- c(
  "code",
  "severity",
  "layer",
  "subject_type",
  "subject_ref",
  "message",
  "evidence"
)
nested_loc_rows <- function(f) {
  nested <- sitemap_subject_ref("https://ex.com/nested.xml")
  hit <- f$code == "SCHEMA_INVALID" & startsWith(f$subject_ref, nested)
  as.data.frame(f[hit, nested_loc_cols])
}
nested_loc_own <- function(entry, nested_open = NULL) {
  httr2::local_mocked_responses(nested_blank_server("", entry, nested_open))
  nested_loc_rows(suppressWarnings(
    validate_sitemap("https://ex.com/nested.xml")
  ))
}
empty_entry_child <- "<sitemap></sitemap>"
no_ns_index <- "<sitemapindex>"

test_that("a blank or missing loc in a nested index is as its own XSD says", {
  nested <- sitemap_subject_ref("https://ex.com/nested.xml")
  cases <- list(
    list(entry = empty_loc_child, field = "#field:loc"),
    list(entry = blank_loc_child, field = "#field:loc"),
    list(entry = no_loc_child, field = "#field:lastmod"),
    list(entry = empty_entry_child, field = "#field:sitemap")
  )
  for (case in cases) {
    own <- nested_loc_own(case$entry)
    expect_identical(own$subject_ref, paste0(nested, case$field))
    for (f in nested_loc_findings(case$entry)) {
      expect_identical(nested_loc_rows(f), own)
      expect_false("FETCH_FAILED" %in% f$code)
    }
  }
})

# Through the root, a nested index gets only the rows its no-loc entries cause
# in its own XSD check: the rows that check gives the whole index and not the
# index without those entries. Its other faults are its own check's alone.
nested_rows_via_root <- function(body) {
  nested <- sitemap_subject_ref("https://ex.com/nested.xml")
  httr2::local_mocked_responses(safety_server(
    bodies = list(
      "https://ex.com/index.xml" = paste0(
        sitemaps_open,
        "<sitemap><loc>https://ex.com/nested.xml</loc></sitemap>",
        "</sitemapindex>"
      ),
      "https://ex.com/nested.xml" = body,
      "https://ex.com/ok.xml" = safety_urlset("https://ex.com/a")
    )
  ))
  url <- "https://ex.com/index.xml"
  lapply(
    list(
      suppressWarnings(validate_sitemap(url)),
      audit_findings(suppressWarnings(audit_sitemap(url)))
    ),
    function(f) f[startsWith(f$subject_ref, nested), nested_loc_cols]
  )
}
nested_index_body <- function(open, ...) {
  paste0(open, ..., "</sitemapindex>")
}
sitemaps_open <-
  '<sitemapindex xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">'
ok_entry <- "<sitemap><loc>https://ex.com/ok.xml</loc></sitemap>"

test_that("a nested index outside the sitemaps namespace is its own fault", {
  nested <- sitemap_subject_ref("https://ex.com/nested.xml")
  own <- nested_loc_own(empty_loc_child, no_ns_index)
  expect_identical(own$subject_ref, nested)
  expect_identical(own$subject_type, "document")
  for (f in nested_loc_findings(empty_loc_child, no_ns_index)) {
    expect_identical(nrow(nested_loc_rows(f)), 0L)
  }
})

test_that("a nested no-loc entry does not report a sibling's fault", {
  body <- nested_index_body(
    sitemaps_open,
    empty_entry_child,
    "<sitemap><loc>https://ex.com/ok.xml</loc>",
    "<lastmod>notadate</lastmod></sitemap>"
  )
  nested <- sitemap_subject_ref("https://ex.com/nested.xml")
  for (f in nested_rows_via_root(body)) {
    expect_identical(f$subject_ref, paste0(nested, "#field:sitemap"))
  }
})

test_that("a nested no-loc entry does not report a stray element", {
  body <- nested_index_body(sitemaps_open, empty_loc_child, ok_entry, "<foo/>")
  nested <- sitemap_subject_ref("https://ex.com/nested.xml")
  for (f in nested_rows_via_root(body)) {
    expect_identical(f$subject_ref, paste0(nested, "#field:loc"))
  }
})

test_that("a nested index whose own check stops at a namespace adds no row", {
  body <- nested_index_body(
    sitemaps_open,
    '<sitemap xmlns:z="urn:zzz"><loc>https://ex.com/ok.xml</loc>',
    "<z:x>1</z:x></sitemap>",
    empty_loc_child
  )
  for (f in nested_rows_via_root(body)) {
    expect_identical(nrow(f), 0L)
  }
  httr2::local_mocked_responses(safety_server(
    bodies = list(
      "https://ex.com/index.xml" = paste0(
        sitemaps_open,
        "<sitemap><loc>https://ex.com/nested.xml</loc></sitemap>",
        "</sitemapindex>"
      ),
      "https://ex.com/nested.xml" = body,
      "https://ex.com/ok.xml" = safety_urlset("https://ex.com/a")
    )
  ))
  own <- suppressWarnings(validate_sitemap("https://ex.com/nested.xml"))
  both <- suppressWarnings(validate_sitemaps(
    c("https://ex.com/index.xml", "https://ex.com/nested.xml")
  ))
  nested <- sitemap_subject_ref("https://ex.com/nested.xml")
  pick <- function(f) {
    as.data.frame(f[startsWith(f$subject_ref, nested), nested_loc_cols])
  }
  expect_identical(pick(own)$code, "SCHEMA_UNKNOWN_NAMESPACE")
  expect_identical(pick(both), pick(own))
})

test_that("a gzipped nested index with a blank loc is reported", {
  path <- withr::local_tempfile(fileext = ".gz")
  con <- gzfile(path, "wb")
  writeLines(
    nested_index_body(sitemaps_open, empty_loc_child, ok_entry),
    con,
    sep = ""
  )
  close(con)
  body <- readBin(path, "raw", file.size(path))
  nested <- sitemap_subject_ref("https://ex.com/nested.xml")
  for (f in nested_rows_via_root(body)) {
    expect_identical(f$subject_ref, paste0(nested, "#field:loc"))
  }
})

test_that("a nested index that fails to parse again gets no loc finding", {
  acc <- new.env()
  acc$missing_loc_docs <- list()
  crec <- tibble::tibble(final_url = "https://ex.com/nested.xml")
  attr(crec, "body") <- charToRaw("<sitemapindex><sitemap>")
  cparsed <- list(children = tibble::tibble(loc = NA_character_))
  expect_no_error(index_note_missing_locs(acc, crec, cparsed))
  expect_identical(acc$missing_loc_docs, list())
})

test_that("a blank loc in a nested index names that index", {
  httr2::local_mocked_responses(nested_blank_server("", empty_loc_child))
  r <- suppressWarnings(read_sitemap("https://ex.com/index.xml"))
  p <- attr(r, "problems")
  expect_identical(
    p$message[p$category == "fetch"],
    paste(
      "Sitemap index https://ex.com/nested.xml lists a child with an empty",
      "or missing <loc>; skipped."
    )
  )
})

# The root's own entries are left to its schema check, which names the element
# it stopped at: `loc` when empty, the next one when the loc is missing.
test_that("a blank or missing loc in the root index is left to its schema", {
  url <- "https://ex.com/index.xml"
  cases <- list(
    list(entry = empty_loc_child, field = "#field:loc"),
    list(entry = no_loc_child, field = "#field:lastmod")
  )
  for (case in cases) {
    httr2::local_mocked_responses(blank_loc_server(case$entry))
    for (f in list(
      suppressWarnings(validate_sitemap(url)),
      audit_findings(suppressWarnings(audit_sitemap(url)))
    )) {
      expect_identical(
        f$subject_ref[f$code == "SCHEMA_INVALID"],
        paste0(sitemap_subject_ref(url), case$field)
      )
    }
  }
})

test_that("a nested index submitted too has its loc finding once", {
  cases <- list(
    list(entry = empty_loc_child, open = NULL),
    list(entry = no_loc_child, open = NULL),
    list(entry = empty_entry_child, open = NULL),
    list(entry = empty_loc_child, open = no_ns_index)
  )
  for (case in cases) {
    own <- nested_loc_own(case$entry, case$open)
    httr2::local_mocked_responses(
      nested_blank_server("", case$entry, case$open)
    )
    v <- suppressWarnings(validate_sitemaps(
      c("https://ex.com/index.xml", "https://ex.com/nested.xml")
    ))
    expect_identical(nested_loc_rows(v), own)
  }
})

# The problem for an entry with no loc names its index; an index URL that is
# not valid UTF-8 must not make the finding mapper warn (SITE-dmpiqaum).
test_that("a no-loc entry under a non-UTF-8 index URL maps without warning", {
  parent <- "https://ex.com/\xff\xfe.xml"
  for (depth in c(1L, 2L)) {
    acc <- new.env()
    acc$problems <- list()
    acc$tree <- list()
    acc$child_codes <- list()
    acc$missing_loc_docs <- list()
    acc$root_depth <- 0L
    index_unfetchable_child(acc, NA_character_, depth, parent)
    problems <- combine_problems(acc$problems)
    codes <- do.call(rbind, acc$child_codes)
    expect_no_warning(
      f <- index_findings_from_problems(problems, parent, codes)
    )
    expect_identical(nrow(f), 0L)
  }
})

test_that("an index whose children all fetch has no FETCH_FAILED", {
  httr2::local_mocked_responses(safety_server(
    bodies = list(
      "https://ex.com/index.xml" = safety_index("https://ex.com/ok.xml"),
      "https://ex.com/ok.xml" = safety_urlset("https://ex.com/a")
    )
  ))
  expect_false(
    "FETCH_FAILED" %in% validate_sitemap("https://ex.com/index.xml")$code
  )
})

test_that("an index child that does not parse is UNSUPPORTED_FORMAT", {
  bad <- "https://ex.com/bad.xml"
  httr2::local_mocked_responses(safety_server(
    bodies = list(
      "https://ex.com/index.xml" = safety_index(bad, "https://ex.com/ok.xml"),
      "https://ex.com/bad.xml" = "<urlset><oops",
      "https://ex.com/ok.xml" = safety_urlset("https://ex.com/a")
    )
  ))

  # One finding, on the child that did not parse; the sibling is not blamed
  # and nothing is reported as a fetch failure (SITE-ogrmneaq).
  for (f in list(
    suppressWarnings(validate_sitemap("https://ex.com/index.xml")),
    audit_findings(suppressWarnings(audit_sitemap("https://ex.com/index.xml")))
  )) {
    hit <- f[f$code == "UNSUPPORTED_FORMAT", ]
    expect_identical(nrow(hit), 1L)
    expect_identical(hit$subject_ref, sitemap_subject_ref(bad))
    expect_identical(hit$layer, "classification")
    expect_identical(hit$severity, "error")
    expect_identical(hit$subject_type, "source")
    expect_match(hit$message, "could not be parsed as XML: ", fixed = TRUE)
    expect_false("FETCH_FAILED" %in% f$code)
  }

  a <- suppressWarnings(audit_sitemap("https://ex.com/index.xml"))
  states <- report_check_states(
    audit_urls(a),
    audit_sources(a),
    audit_findings(a)
  )
  expect_identical(states$state[states$code == "UNSUPPORTED_FORMAT"], "fired")
})

# An index whose children fetch but fail to parse, one for each way a fetched
# body can (SITE-eycxhdkj), and one good child. `parse_code` is the finding
# each child gets when it is submitted alone.
parse_gz <- function(bytes) {
  tf <- withr::local_tempfile(fileext = ".gz")
  con <- gzfile(tf, "wb")
  writeBin(if (is.raw(bytes)) bytes else charToRaw(bytes), con)
  close(con)
  readBin(tf, what = "raw", n = file.info(tf)$size)
}
parse_tar_block <- function() {
  block <- raw(512L)
  block[258:262] <- charToRaw("ustar")
  block
}
parse_ceiling <- 600
parse_html <- "<html><body>Not found</body></html>"
# UTF-16LE with its byte-order mark: the sniffer reads these bytes as binary,
# the XML parser reads the document.
parse_utf16 <- function(text) {
  c(
    as.raw(c(0xff, 0xfe)),
    iconv(text, "UTF-8", "UTF-16LE", toRaw = TRUE)[[1L]]
  )
}
parse_children <- c(
  html = "https://ex.com/page.html",
  html_gz = "https://ex.com/page.xml.gz",
  root = "https://ex.com/root.xml",
  bad_gz = "https://ex.com/bad.xml.gz",
  big_gz = "https://ex.com/big.xml.gz",
  tar = "https://ex.com/site.tar.gz",
  empty = "https://ex.com/empty.xml",
  binary = "https://ex.com/bin.xml",
  nwf = "https://ex.com/nwf.xml",
  nwf_gz = "https://ex.com/nwf.xml.gz",
  utf16_root = "https://ex.com/utf16.xml"
)
parse_ok <- "https://ex.com/ok.xml"
parse_code <- c(
  html = "UNSUPPORTED_HTML_MASQUERADE",
  html_gz = "UNSUPPORTED_HTML_MASQUERADE",
  root = "UNSUPPORTED_ROOT",
  bad_gz = "UNSUPPORTED_MALFORMED_GZIP",
  big_gz = "FETCH_BODY_CEILING_EXCEEDED",
  tar = "UNSUPPORTED_FORMAT",
  empty = "UNSUPPORTED_FORMAT",
  binary = "UNSUPPORTED_FORMAT",
  nwf = "UNSUPPORTED_FORMAT",
  nwf_gz = "UNSUPPORTED_FORMAT",
  utf16_root = "UNSUPPORTED_ROOT"
)
parse_bodies <- function() {
  bodies <- list(
    html = parse_html,
    html_gz = parse_gz(parse_html),
    root = "<foo/>",
    bad_gz = c(
      as.raw(c(0x1f, 0x8b, 0x08, 0x00)),
      charToRaw("not gzip at all")
    ),
    big_gz = parse_gz(safety_urlset(sprintf("https://ex.com/p-%03d", 1:40))),
    tar = parse_gz(parse_tar_block()),
    empty = raw(0L),
    binary = as.raw(c(0x00, 0x01, 0x02, 0xfe, 0xff, 0x00, 0x7f)),
    nwf = "<urlset><oops",
    nwf_gz = parse_gz("<urlset><oops"),
    utf16_root = parse_utf16("<_foo/>")
  )
  names(bodies) <- parse_children[names(bodies)]
  bodies[["https://ex.com/index.xml"]] <- safety_index(
    parse_children,
    parse_ok
  )
  bodies[[parse_ok]] <- safety_urlset("https://ex.com/a")
  bodies
}
# Serve parse_bodies() under a decompression ceiling that only big_gz exceeds.
local_parse_server <- function(env = parent.frame()) {
  withr::local_options(
    sitemapr.max_decompressed = parse_ceiling,
    .local_envir = env
  )
  httr2::local_mocked_responses(
    safety_server(bodies = parse_bodies()),
    env = env
  )
}
parse_validate <- function(max_active = 1L) {
  suppressWarnings(validate_sitemap(
    "https://ex.com/index.xml",
    policy = request_policy(max_active = max_active)
  ))
}
parse_audit <- function(max_active = 1L) {
  suppressWarnings(audit_sitemap(
    "https://ex.com/index.xml",
    max_active = max_active
  ))
}
# The codes on each child's own subject, in parse_children order.
parse_child_codes <- function(f) {
  lapply(parse_children, function(child) {
    f$code[f$subject_ref == sitemap_subject_ref(child)]
  })
}

test_that("a child that fails to parse gets its source form's finding", {
  local_parse_server()
  for (f in list(parse_validate(), audit_findings(parse_audit()))) {
    codes <- parse_child_codes(f)
    for (k in names(parse_children)) {
      expect_identical(codes[[k]], parse_code[[k]], label = k)
    }
    expect_identical(
      f$code[f$subject_ref == sitemap_subject_ref(parse_ok)],
      character(0)
    )
    expect_false("FETCH_FAILED" %in% f$code)
  }
})

# The columns a finding is judged by; the message too, unless `message` is
# FALSE.
parse_row <- function(f, child, message = TRUE) {
  cols <- c("code", "severity", "layer", "subject_type", "subject_ref")
  if (message) {
    cols <- c(cols, "message", "evidence")
  }
  hit <- f$subject_ref == sitemap_subject_ref(child) &
    f$code == parse_code[[names(parse_children)[parse_children == child]]]
  out <- as.data.frame(f[hit, cols])
  attributes(out) <- attributes(out)[c("names", "class", "row.names")]
  out
}

test_that("a child that fails to parse is the row its source form gets", {
  local_parse_server()
  v <- parse_validate()
  a <- audit_findings(parse_audit())
  for (k in setdiff(names(parse_children), "big_gz")) {
    child <- parse_children[[k]]
    own <- parse_row(suppressWarnings(validate_sitemap(child)), child)
    expect_identical(nrow(own), 1L, label = k)
    expect_identical(parse_row(v, child), own, label = k)
    expect_identical(parse_row(a, child), own, label = k)
  }
  # Over the ceiling, a submitted source aborts, and batched validation
  # reports the fetch code, with the same message as the child.
  big <- parse_children[["big_gz"]]
  own <- parse_row(
    suppressWarnings(validate_sitemaps(c(big, parse_ok))),
    big
  )
  expect_identical(nrow(own), 1L)
  expect_identical(own$severity, "fatal")
  expect_match(own$message, "ceiling", fixed = TRUE)
  expect_identical(parse_row(v, big), own)
  expect_identical(parse_row(a, big), own)
})

test_that("a text decode failure is coded but a binary urlset is not", {
  # Both are rejected. Only the text child fails as a submitted source.
  text <- "https://ex.com/bad.txt"
  utf16 <- "https://ex.com/utf16-urlset.xml"
  bodies <- list(
    "https://ex.com/index.xml" = safety_index(text, utf16, parse_ok),
    "https://ex.com/bad.txt" = c(
      as.raw(c(0xff, 0xfe)),
      charToRaw("https://ex.com/a\n")
    ),
    "https://ex.com/utf16-urlset.xml" = parse_utf16(paste0(
      "<\u00fc:urlset ",
      "xmlns:\u00fc='http://www.sitemaps.org/schemas/sitemap/0.9'/>"
    ))
  )
  bodies[[parse_ok]] <- safety_urlset("https://ex.com/a")
  httr2::local_mocked_responses(safety_server(bodies = bodies))
  for (f in list(parse_validate(), audit_findings(parse_audit()))) {
    expect_identical(
      f$subject_ref[f$code == "UNSUPPORTED_FORMAT"],
      sitemap_subject_ref(text)
    )
    expect_false(sitemap_subject_ref(utf16) %in% f$subject_ref)
  }
  res <- expand_root(
    "https://ex.com/index.xml",
    bodies[["https://ex.com/index.xml"]]
  )
  lost <- c(text, utf16)
  expect_identical(res$problems$subject_ref, lost)
  expect_identical(res$problems$category, c("classification", "classification"))
  expect_identical(res$child_codes$subject, lost)
  expect_identical(res$child_codes$code, c("UNSUPPORTED_FORMAT", NA_character_))
  rows <- res$tree[res$tree$sitemap_url %in% lost, ]
  expect_identical(rows$status, c("rejected", "rejected"))
  expect_identical(rows$reason, c("unparseable", "unparseable"))
})

test_that("text decode failures match direct findings once in either order", {
  index <- "https://ex.com/index.xml"
  listed <- "https://ex.com/listed.txt"
  final <- "https://ex.com/bad.txt"
  # Compare every column without call-level attributes such as layers_run.
  validate <- function(x) {
    lapply(suppressWarnings(validate_sitemap(x)), identity)
  }
  audit <- function(x) {
    lapply(audit_findings(suppressWarnings(audit_sitemap(x))), identity)
  }
  # A rejected BOM and a NUL beyond the sniffer's sample both abort decoding.
  for (body in list(
    c(as.raw(c(0xff, 0xfe)), charToRaw("https://ex.com/a\n")),
    c(charToRaw(strrep("a", 4096L)), raw(1L), charToRaw("b"))
  )) {
    bodies <- list()
    bodies[[index]] <- safety_index(listed)
    bodies[[final]] <- body
    bodies[[parse_ok]] <- safety_urlset("https://ex.com/a")
    httr2::local_mocked_responses(safety_server(
      bodies,
      redirect = list("https://ex.com/listed.txt" = final)
    ))
    expect_error(validate(listed), class = "sitemapr_text_parse_error")
    own <- audit(listed)
    expect_identical(own$code, "UNSUPPORTED_FORMAT")
    expect_identical(own$layer, "classification")
    expect_identical(own$subject_ref, sitemap_subject_ref(listed))
    expect_identical(validate(c(listed, parse_ok)), own)
    for (sources in list(index, c(index, listed), c(listed, index))) {
      expect_identical(validate(sources), own)
      expect_identical(audit(sources), own)
    }
  }
})

test_that("a child that fails to parse as source and child is one row", {
  local_parse_server()
  index <- "https://ex.com/index.xml"
  for (order in list(
    c(index, parse_children),
    c(rev(parse_children), index)
  )) {
    v <- suppressWarnings(validate_sitemaps(unname(order)))
    # The source form may add rows of its own (the binary body is also
    # ENCODING_NOT_UTF8); the child's code is there once.
    for (k in names(parse_children)) {
      on_child <- v$subject_ref == sitemap_subject_ref(parse_children[[k]])
      expect_identical(sum(on_child & v$code == parse_code[[k]]), 1L, label = k)
    }
  }
})

test_that("a redirected child over the ceiling is one row on its listed URL", {
  # A batched source over the ceiling is reported on the URL as submitted,
  # before the redirect, so the child's row is too.
  listed <- "https://ex.com/a.xml.gz"
  index <- "https://ex.com/index.xml"
  withr::local_options(sitemapr.max_decompressed = parse_ceiling)
  httr2::local_mocked_responses(safety_server(
    bodies = list(
      "https://ex.com/index.xml" = safety_index(listed),
      "https://ex.com/t.xml.gz" = parse_bodies()[[parse_children[["big_gz"]]]]
    ),
    redirect = list("https://ex.com/a.xml.gz" = "https://ex.com/t.xml.gz")
  ))
  for (order in list(c(index, listed), c(listed, index))) {
    v <- suppressWarnings(validate_sitemaps(order))
    hit <- v$code == "FETCH_BODY_CEILING_EXCEEDED"
    expect_identical(v$subject_ref[hit], sitemap_subject_ref(listed))
  }
})

test_that("each parse failure code a child gets is fired, not passed", {
  local_parse_server()
  a <- parse_audit()
  states <- report_check_states(
    audit_urls(a),
    audit_sources(a),
    audit_findings(a)
  )
  for (code in unique(parse_code)) {
    expect_identical(states$state[states$code == code], "fired", label = code)
  }
})

test_that("a child that fails to parse is the same under max_active = 2", {
  local_parse_server()
  expect_identical(parse_validate(2L), parse_validate(1L))
  expect_identical(
    audit_findings(parse_audit(2L)),
    audit_findings(parse_audit(1L))
  )
})

test_that("each child's code lands on its own subject among other faults", {
  root <- "https://ex.com/root.xml"
  html <- "https://ex.com/page.html"
  httr2::local_mocked_responses(function(req) {
    if (identical(req$url, abort_slow)) {
      rlang::abort(
        "Timeout was reached",
        class = c("httr2_timeout", "httr2_failure", "httr2_error")
      )
    }
    safety_server(
      bodies = list(
        "https://ex.com/index.xml" = safety_index(
          abort_slow,
          root,
          "",
          html,
          abort_ok
        ),
        "https://ex.com/root.xml" = "<foo/>",
        "https://ex.com/page.html" = parse_html,
        "https://ex.com/ok.xml" = abort_ok_body
      )
    )(req)
  })
  for (f in list(
    suppressWarnings(validate_sitemap("https://ex.com/index.xml")),
    audit_findings(suppressWarnings(audit_sitemap("https://ex.com/index.xml")))
  )) {
    on <- function(url) f$code[f$subject_ref == sitemap_subject_ref(url)]
    expect_identical(on(abort_slow), "FETCH_TIMEOUT")
    expect_identical(on(root), "UNSUPPORTED_ROOT")
    expect_identical(on(html), "UNSUPPORTED_HTML_MASQUERADE")
    expect_identical(on(abort_ok), character(0))
    expect_false("FETCH_FAILED" %in% f$code)
  }
})

test_that("a sitemap that fails to parse as source and child is one finding", {
  bad <- "https://ex.com/bad.xml"
  httr2::local_mocked_responses(safety_server(
    bodies = list(
      "https://ex.com/index.xml" = safety_index(bad),
      "https://ex.com/bad.xml" = "<urlset><oops"
    )
  ))
  v <- suppressWarnings(
    validate_sitemaps(c("https://ex.com/index.xml", bad))
  )
  expect_identical(
    v$subject_ref[v$code == "UNSUPPORTED_FORMAT"],
    sitemap_subject_ref(bad)
  )
})

test_that("a retried first hop keeps the policy's allowed ranges", {
  testthat::local_mocked_bindings(retry_sleep = function(seconds) invisible())
  state <- new.env(parent = emptyenv())
  state$n <- 0L
  httr2::local_mocked_responses(function(req) {
    state$n <- state$n + 1L
    if (state$n == 1L) {
      return(httr2::response(status_code = 503L, url = req$url))
    }
    httr2::response(
      status_code = 200L,
      url = req$url,
      headers = list("Content-Type" = "application/xml"),
      body = charToRaw(safety_urlset("https://10.20.1.1/a"))
    )
  })
  meta <- fetch_source(
    "https://10.20.1.1/s.xml",
    policy = request_policy(
      retry = request_retry(max_tries = 2L),
      fetch_allow_ranges = "10.20.0.0/16"
    )
  )
  expect_identical(state$n, 2L)
  expect_identical(meta$status, 200L)
})

test_that("a policy edited after it was built is checked again", {
  policy <- request_policy()
  policy$fetch_allow_ranges <- "169.254.169.254/32"
  expect_error(
    fetch_ssrf_policy(fetch_limits(), "bot/1.0", policy = policy),
    class = "sitemapr_invalid_fetch_allow_ranges"
  )
  policy <- request_policy()
  policy$safety_level <- "trusted"
  expect_error(
    fetch_ssrf_policy(fetch_limits(), "bot/1.0", policy = policy),
    class = "sitemapr_invalid_safety_level"
  )
  # A checked set is remembered, and still passes.
  policy <- request_policy(fetch_allow_ranges = "10.20.0.0/16")
  ssrf <- fetch_ssrf_policy(fetch_limits(), "bot/1.0", policy = policy)
  expect_identical(
    fetch_checked_allow_ranges("10.20.0.0/16"),
    "10.20.0.0/16"
  )
  expect_s3_class(ssrf, "ssrfr_policy")
})

# ---- the robots facts stay strict (ADR-013 §7) -------------------------------

test_that("the robots facts take no request policy", {
  # robotstxtr is called without `safety_level` or `fetch_allow_ranges`, so
  # its rows are always "strict" whatever the caller's policy says.
  expect_named(formals(robots_evaluate_facts), c("locs", "context"))
})
