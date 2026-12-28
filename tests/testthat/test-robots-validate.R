# Tests for the robots.txt allow/disallow finding-producer
# (R/robots-validate.R) and its wiring into validate_sitemap()
# (check_robots = TRUE). The robotstxtr engine's HTTP fetch is mocked with
# httr2::with_mocked_responses so every test runs OFFLINE: the mock serves a
# robots.txt body (or a status) keyed on the request host, exercising the four
# fetch outcomes (rule match, allow-all body, 404 missing, 5xx failure).

skip_on_cran()

# httr2 serves the mocked responses (Suggests).
skip_if_not_installed("httr2")

test_that("a disallowed URL yields a ROBOTS_DISALLOWED error with evidence", {
  skip_if_no_robots_check()
  f <- with_robots(validate_robots(
    "https://disallow.example/private/page",
    context = robots_context(),
    base = "https://disallow.example/sitemap.xml"
  ))

  expect_identical(nrow(f), 1L)
  expect_identical(f$code, "ROBOTS_DISALLOWED")
  expect_identical(f$severity, "error")
  expect_identical(f$layer, "robots")
  expect_identical(f$subject_type, "page-url")
  expect_identical(
    f$subject_ref,
    paste0(
      "https://disallow.example/sitemap.xml",
      "#page-url:https%3A%2F%2Fdisallow.example%2Fprivate%2Fpage"
    )
  )
  # Evidence carries the matched robots.txt rule + line.
  expect_match(f$evidence[[1L]]$excerpt, "disallow: /private")
  expect_identical(f$evidence[[1L]]$line, 2L)
})

test_that("an allowed URL and a 404 (allow-all) robots.txt yield no rows", {
  skip_if_no_robots_check()
  f <- with_robots(validate_robots(
    c("https://allow.example/ok", "https://missing.example/anything"),
    context = robots_context(),
    base = "https://s.xml"
  ))
  expect_identical(nrow(f), 0L)
})

test_that("an unfetchable robots.txt yields ROBOTS_INDETERMINATE info", {
  skip_if_no_robots_check()
  f <- with_robots(validate_robots(
    "https://boom.example/page",
    context = robots_context(),
    base = "https://boom.example/sitemap.xml"
  ))
  expect_identical(nrow(f), 1L)
  expect_identical(f$code, "ROBOTS_INDETERMINATE")
  expect_identical(f$severity, "info")
  expect_identical(f$layer, "robots")
})

test_that("non-absolute and non-http locs are skipped (not tested)", {
  skip_if_no_robots_check()
  # No mock needed: relative / non-http locs never reach the fetcher.
  f <- validate_robots(
    c("/relative/path", "ftp://host/x", "mailto:a@b.com", NA_character_, ""),
    context = robots_context(),
    base = "https://s.xml"
  )
  expect_identical(nrow(f), 0L)
})

test_that("duplicate locs are checked once", {
  skip_if_no_robots_check()
  f <- with_robots(validate_robots(
    c(
      "https://disallow.example/private/a",
      "https://disallow.example/private/a"
    ),
    context = robots_context(),
    base = "https://disallow.example/sitemap.xml"
  ))
  expect_identical(nrow(f), 1L)
})

test_that("empty loc input yields an empty findings tibble", {
  f <- validate_robots(
    character(0),
    context = robots_context(),
    base = "https://s.xml"
  )
  expect_identical(nrow(f), 0L)
  expect_identical(f$layer, character(0))
})

# --- resolve_robots_context(): the optional-dependency guard ---------------

test_that("resolve_robots_context returns NULL when the check is off", {
  expect_null(resolve_robots_context(FALSE, "*"))
})

test_that("a bare user-agent widens onto the Google axes", {
  # The historical `robots_user_agent=` surface: a matcher user-agent string
  # means that product token under the Google policy and matcher. The contract
  # gate is stubbed so the test asserts the widening, not whether the sibling
  # happens to be installed.
  local_mocked_bindings(
    robotstxtr_available = function() TRUE,
    # A minimal stand-in contract: the constructor validates the two engine
    # axes against the value sets the INSTALLED sibling publishes, so the stub
    # has to publish the ones the Google defaults name.
    robotstxtr_engine_contract = function() {
      list(robots_policy_rulesets = "google", matcher_backends = "google")
    }
  )
  ctx <- resolve_robots_context(TRUE, "Googlebot")
  expect_s3_class(ctx, "sitemapr_robots_context")
  expect_identical(ctx$product_token, "Googlebot")
  expect_identical(ctx$policy_ruleset, "google")
  expect_identical(ctx$matcher_backend, "google")
})

test_that("a context argument passes through with every axis intact", {
  skip_if_no_robots_check()
  ctx <- resolve_robots_context(TRUE, robots_context_preset("yandex"))
  # The two fields more are for what this call fetches: the rules, and what each
  # request got.
  expect_length(ctx$rules, 0L)
  expect_length(ctx$notes, 0L)
  ctx$rules <- NULL
  ctx$notes <- NULL
  expect_identical(ctx, robots_context_preset("yandex"))
})

test_that("resolve_robots_context warns (classed) when engine absent", {
  local_mocked_bindings(robotstxtr_available = function() FALSE)
  expect_warning(
    ua <- resolve_robots_context(TRUE, "*"),
    class = "sitemapr_robots_unavailable"
  )
  expect_null(ua)
  # The message names the install command.
  w <- tryCatch(
    resolve_robots_context(TRUE, "*"),
    sitemapr_robots_unavailable = function(cnd) cnd
  )
  expect_match(conditionMessage(w), "pak::pak", fixed = TRUE)
})

test_that("a missing engine under options(warn = 2) is a caller's error", {
  local_mocked_bindings(robotstxtr_available = function() FALSE)
  withr::local_options(warn = 2)
  cnd <- expect_error(
    resolve_robots_context(TRUE, "*"),
    class = "sitemapr_caller_error"
  )
  expect_s3_class(cnd, "sitemapr_error")
  expect_match(conditionMessage(cnd), "pak::pak", fixed = TRUE)
})

# --- Integration through validate_sitemap(check_robots = TRUE) ------------

# A local urlset file advertising URLs across the mocked origins. A local source
# needs no sitemap fetch, so with_mocked_responses only intercepts the
# per-origin robots.txt requests the robots check makes.
write_urlset <- function(locs) {
  body <- paste0("<url><loc>", locs, "</loc></url>", collapse = "")
  xml <- paste0(
    '<urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">',
    body,
    "</urlset>"
  )
  path <- withr::local_tempfile(fileext = ".xml", .local_envir = parent.frame())
  writeLines(xml, path)
  path
}

test_that("validate_sitemap(check_robots = TRUE) emits robots-layer findings", {
  skip_if_no_robots_check()
  path <- write_urlset(c(
    "https://disallow.example/private/x",
    "https://allow.example/ok",
    "https://boom.example/y"
  ))

  f <- with_robots(
    validate_sitemap(path, mode = "non-strict", check_robots = TRUE)
  )

  robots <- f[f$layer == "robots", , drop = FALSE]
  expect_setequal(robots$code, c("ROBOTS_DISALLOWED", "ROBOTS_INDETERMINATE"))
  expect_true(all(robots$subject_type == "page-url"))
})

test_that("the default call runs no robots check (no robots-layer rows)", {
  path <- write_urlset("https://disallow.example/private/x")
  f <- validate_sitemap(path, mode = "non-strict")
  expect_identical(sum(f$layer == "robots"), 0L)
})

# ---- engine-contract gate (SITE-ykagmqdd) ------------------------------------

test_that("the pinned contract id matches the installed robotstxtr", {
  skip_if_no_robots_check()
  contract <- robotstxtr_engine_contract()
  expect_identical(contract$contract_id, robotstxtr_contract_id())
  # The gate returns the whole public contract object, not just the id.
  expect_s3_class(contract, "robots_engine_contract_v1")
})

test_that("a contract id that has moved on aborts loudly", {
  skip_if_no_robots_check()
  local_mocked_bindings(
    robotstxtr_contract_id = function() "robotstxtr.engine-aware/v99"
  )
  expect_error(
    robotstxtr_engine_contract(),
    class = "sitemapr_robotstxtr_contract"
  )
  # The message names both sides of the mismatch and the fix.
  cnd <- tryCatch(
    robotstxtr_engine_contract(),
    sitemapr_robotstxtr_contract = function(cnd) cnd
  )
  expect_match(conditionMessage(cnd), "v99", fixed = TRUE)
  expect_match(conditionMessage(cnd), "pak::pak", fixed = TRUE)
})

test_that("an incompatible engine aborts rather than skipping silently", {
  skip_if_no_robots_check()
  local_mocked_bindings(
    robotstxtr_contract_id = function() "robotstxtr.engine-aware/v99"
  )
  # Contrast with the ABSENT engine, which warns and degrades gracefully: a
  # present-but-wrong engine must not silently produce robots findings.
  expect_error(
    resolve_robots_context(TRUE, "*"),
    class = "sitemapr_robotstxtr_contract"
  )
})

test_that("the gated contract carries a matcher capability table", {
  skip_if_no_robots_check()
  # Read off the public contract object, as the per-engine consumer
  # (R/page-robots-trap.R) does -- no internal reach-in.
  expect_false(is.null(robotstxtr_engine_contract()$matcher_capability))
})

test_that("a stale build with the right id but no capability aborts", {
  skip_if_no_robots_check()
  # Reproduces the pre-#43 robotstxtr: SAME contract id, older schema, and no
  # matcher_capability. The contract id alone cannot discriminate this, so the
  # gate must catch it on the capability field.
  local_mocked_bindings(
    robotstxtr_engine_contract_raw = function() {
      list(
        contract_id = robotstxtr_contract_id(),
        schema_revision = "2026-07-17.1"
      )
    }
  )
  cnd <- tryCatch(
    robotstxtr_engine_contract(),
    sitemapr_robotstxtr_contract = function(cnd) cnd
  )
  expect_s3_class(cnd, "sitemapr_robotstxtr_contract")
  # The message names the stale schema and the one sitemapr needs.
  expect_match(conditionMessage(cnd), "2026-07-17.1", fixed = TRUE)
  expect_match(
    conditionMessage(cnd),
    robotstxtr_contract_schema(),
    fixed = TRUE
  )
})

test_that("a stale build reporting no schema at all is named 'unknown'", {
  skip_if_no_robots_check()
  # A build older still than the one above: right contract id, no capability,
  # and no `schema_revision` to quote back. The gate must still abort, naming
  # the schema it could not read rather than interpolating an empty string.
  local_mocked_bindings(
    robotstxtr_engine_contract_raw = function() {
      list(contract_id = robotstxtr_contract_id())
    }
  )
  cnd <- tryCatch(
    robotstxtr_engine_contract(),
    sitemapr_robotstxtr_contract = function(cnd) cnd
  )
  expect_s3_class(cnd, "sitemapr_robotstxtr_contract")
  expect_match(conditionMessage(cnd), "schema 'unknown'", fixed = TRUE)
})

test_that("an install without the contract accessor aborts loudly", {
  skip_if_no_robots_check()
  # The oldest failure shape: a robotstxtr that does not expose
  # robots_engine_contract_v1() at all. Stood in by swapping the namespace the
  # gate reads, so no such build has to be installed to exercise it.
  local_mocked_bindings(
    robotstxtr_namespace = function() new.env(parent = emptyenv())
  )
  cnd <- tryCatch(
    robotstxtr_engine_contract_raw(),
    sitemapr_robotstxtr_contract = function(cnd) cnd
  )
  expect_s3_class(cnd, "sitemapr_robotstxtr_contract")
  # The message names the missing accessor, the required version, and the fix.
  expect_match(
    conditionMessage(cnd),
    "robots_engine_contract_v1()",
    fixed = TRUE
  )
  expect_match(conditionMessage(cnd), "0.4.0", fixed = TRUE)
  expect_match(conditionMessage(cnd), "pak::pak", fixed = TRUE)
})

# ---- document-level check: the sitemap itself (§0.6, SITE-zfggbgsj) ---------

test_that("a disallowed sitemap document yields ROBOTS_SITEMAP_DISALLOWED", {
  skip_if_no_robots_check()
  f <- with_robots(validate_robots_sitemap(
    "https://disallow.example/private/sitemap.xml",
    context = robots_context(),
    base = "https://disallow.example/private/sitemap.xml"
  ))

  expect_identical(nrow(f), 1L)
  expect_identical(f$code, "ROBOTS_SITEMAP_DISALLOWED")
  expect_identical(f$severity, "error")
  expect_identical(f$layer, "robots")
  # Source-scoped: the document itself, so the ref carries no fragment.
  expect_identical(f$subject_type, "source")
  expect_identical(
    f$subject_ref,
    "https://disallow.example/private/sitemap.xml"
  )
  expect_match(f$evidence[[1L]]$excerpt, "disallow: /private")
  expect_identical(f$evidence[[1L]]$line, 2L)
})

test_that("an allowed sitemap document yields no row", {
  skip_if_no_robots_check()
  f <- with_robots(validate_robots_sitemap(
    "https://allow.example/sitemap.xml",
    context = robots_context(),
    base = "https://allow.example/sitemap.xml"
  ))
  expect_identical(nrow(f), 0L)
})

test_that("an undecidable robots.txt yields no document-level row", {
  skip_if_no_robots_check()
  # There is deliberately no source-scoped analog of ROBOTS_INDETERMINATE.
  f <- with_robots(validate_robots_sitemap(
    "https://boom.example/sitemap.xml",
    context = robots_context(),
    base = "https://boom.example/sitemap.xml"
  ))
  expect_identical(nrow(f), 0L)
})

test_that("a non-http(s) sitemap source is skipped (no robots.txt governs)", {
  skip_if_no_robots_check()
  # A local file path never reaches the fetcher, so no mock is needed.
  f <- validate_robots_sitemap(
    "/var/tmp/sitemap.xml",
    context = robots_context(),
    base = "/var/tmp/sitemap.xml"
  )
  expect_identical(nrow(f), 0L)
})

test_that("a facts object with nothing evaluated yields no document row", {
  skip_if_no_robots_check()
  # The document check short-circuits on non-consultable facts before it ever
  # reaches for the row view, so a NULL (robots evaluation off) and a facts
  # object carrying no urls both yield the empty producer shape, not an error.
  expect_identical(nrow(robots_sitemap_findings_from_facts(NULL)), 0L)
  expect_identical(
    nrow(robots_sitemap_findings_from_facts(
      structure(
        list(urls = character(0)),
        class = "sitemapr_robots_facts"
      )
    )),
    0L
  )
})

test_that("the document check honors a non-Google robots context", {
  skip_if_no_robots_check()
  # SITE-fsawklnl: this used to abort, because the document-level finding was
  # derived through the sibling's Google-bounded legacy shim. The derivation is
  # sitemapr's own now, so a Yandex context reaches the same verdict.
  facts <- with_robots(robots_evaluate_facts(
    "https://disallow.example/private/sitemap.xml",
    context = robots_context_preset("yandex")
  ))
  f <- robots_sitemap_findings_from_facts(facts, base = "https://s.xml")

  expect_identical(nrow(f), 1L)
  expect_identical(f$code, "ROBOTS_SITEMAP_DISALLOWED")
  expect_identical(f$subject_ref, "https://s.xml")
})

# A transport mock that serves a urlset for any `/sitemap.xml` path and defers
# to mock_robots for the robots.txt requests, so the document-level check can be
# exercised end-to-end through validate_sitemap() on a REMOTE sitemap.
mock_sitemap_and_robots <- function(req) {
  path <- httr2::url_parse(req$url)$path
  if (identical(basename(path), "sitemap.xml")) {
    return(httr2::response(
      status_code = 200L,
      url = req$url,
      headers = list(`content-type` = "application/xml"),
      body = charToRaw(paste0(
        '<urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">',
        "<url><loc>https://allow.example/ok</loc></url></urlset>"
      ))
    ))
  }
  mock_robots(req)
}

test_that("validate_sitemap flags a sitemap its own robots.txt disallows", {
  skip_if_no_robots_check()
  f <- httr2::with_mocked_responses(
    mock_sitemap_and_robots,
    validate_sitemap(
      "https://disallow.example/private/sitemap.xml",
      mode = "non-strict",
      check_robots = TRUE
    )
  )

  doc <- f[f$code == "ROBOTS_SITEMAP_DISALLOWED", , drop = FALSE]
  expect_identical(nrow(doc), 1L)
  expect_identical(doc$subject_type, "source")
  expect_identical(
    doc$subject_ref,
    "https://disallow.example/private/sitemap.xml"
  )
})

test_that("the document check stays off on a default call", {
  skip_if_no_robots_check()
  f <- httr2::with_mocked_responses(
    mock_sitemap_and_robots,
    validate_sitemap(
      "https://disallow.example/private/sitemap.xml",
      mode = "non-strict"
    )
  )
  expect_identical(sum(f$code == "ROBOTS_SITEMAP_DISALLOWED"), 0L)
})

# ---- vectorized derivation column fallback (SITE-wlmodqza) -------------------

test_that("a results table missing a branch's columns reads as NA", {
  # The per-row builders only touched a column inside the branch that needed
  # it, so a table carrying one branch's columns was valid. The vectorized
  # pass reads every column, so the absent ones must fall back to NA rather
  # than error.
  rows <- data.frame(
    url = c("https://e.com/a", "https://e.com/b"),
    stringsAsFactors = FALSE
  )

  expect_identical(
    robots_result_col(rows, "fetch_outcome"),
    c(NA_character_, NA_character_)
  )
  expect_identical(
    robots_result_col(rows, "matched_line", NA_integer_),
    c(NA_integer_, NA_integer_)
  )
  # A present column is returned untouched.
  rows$fetch_outcome <- c("timeout", "ok")
  expect_identical(robots_result_col(rows, "fetch_outcome"), c("timeout", "ok"))
})

test_that("indeterminate-only results derive without matcher columns", {
  facts <- list(
    urls = "https://e.com/a",
    decision = "undetermined",
    view = data.frame(
      url = "https://e.com/a",
      allowed = NA,
      fetch_outcome = "timeout",
      stringsAsFactors = FALSE
    )
  )

  out <- robots_findings_from_facts(facts, base = "https://s.xml")

  expect_identical(nrow(out), 1L)
  expect_identical(out$code, "ROBOTS_INDETERMINATE")
  expect_identical(out$severity, "info")
  expect_match(out$message, "(the request for it timed out)", fixed = TRUE)
})

# --- The engine-failure degrade (SITE-wgifofwc) ------------------------------
#
# A robots.txt carrying a NUL byte makes an old wholesale-installed robotstxtr
# abort in rawToChar(). One malformed robots.txt on a crawled origin must not
# abort the whole validation run, so the robots layer degrades and every other
# layer proceeds. Fixed upstream, but robotstxtr is Suggests and installed
# wholesale, so an already-installed build cannot be repaired by a version pin.
mock_sitemap_and_nul_robots <- function(req) {
  path <- httr2::url_parse(req$url)$path
  if (identical(basename(path), "robots.txt")) {
    return(httr2::response(
      status_code = 200L,
      url = req$url,
      headers = list(`content-type` = "text/plain"),
      body = c(
        charToRaw("User-agent: *\n"),
        as.raw(0),
        charToRaw("Disallow: /tmp\n")
      )
    ))
  }
  # A relative <loc>, so the non-robots layers have something to report: a run
  # that yields their findings proves it continued past the robots degrade
  # rather than merely returning early with an empty tibble.
  httr2::response(
    status_code = 200L,
    url = req$url,
    headers = list(`content-type` = "application/xml"),
    body = charToRaw(paste0(
      '<urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">',
      "<url><loc>not-a-url</loc></url></urlset>"
    ))
  )
}

test_that("a NUL-bearing robots.txt degrades instead of aborting the run", {
  skip_if_no_robots_check()
  # Only an old robotstxtr aborts on the NUL byte; 0.3.0 decodes it (SITE-
  # ubnaeanf). So the engine's abort is mocked, with the error such a build
  # raised, and the degrade path is tested whatever robotstxtr is installed.
  local_mocked_bindings(robotstxtr_takes_settings = function() TRUE)
  local_mocked_bindings(
    robots_evaluate_url_v1 = function(...) {
      stop(simpleError("embedded nul in string: 'User-agent: *\\n\\0'"))
    },
    .package = "robotstxtr"
  )
  run <- function() {
    httr2::with_mocked_responses(
      mock_sitemap_and_nul_robots,
      validate_sitemap(
        "https://nul.example/sitemap.xml",
        mode = "non-strict",
        check_robots = TRUE
      )
    )
  }

  # The engine's abort surfaces as a classed warning, not an error.
  expect_warning(f <- run(), class = "sitemapr_robots_engine_failed")

  # Validation still completed, and the other layers still reported.
  expect_s3_class(f, "tbl_df")
  expect_identical(
    sort(f$code),
    c("PROTOCOL_URL_NOT_ABSOLUTE", "SCHEMA_INVALID")
  )
  # The robots layer contributed nothing rather than a half-decided verdict.
  expect_false(any(startsWith(f$code, "ROBOTS_")))
})

test_that("the engine-failure warning quotes the cause and the upgrade hint", {
  skip_if_no_robots_check()
  cnd <- simpleError("embedded nul in string: 'User-agent: *'")

  w <- tryCatch(
    robots_engine_failed_warn(cnd),
    warning = function(w) w
  )

  expect_s3_class(w, "sitemapr_robots_engine_failed")
  expect_match(conditionMessage(w), "embedded nul in string", fixed = TRUE)
  expect_match(conditionMessage(w), "pak::pak(", fixed = TRUE)
})

# --- Why robots.txt gave no answer, in words (#154) --------------------------

test_that("ROBOTS_INDETERMINATE has the status or the time-out in words", {
  skip_if_no_robots_check()
  scripted_net(list(
    "https://forbidden.test/robots.txt" = net_answer("", status = 403L),
    "https://down.test/robots.txt" = net_answer("", status = 503L),
    "https://slow.test/robots.txt" = net_timeout()
  ))
  urls <- c(
    "https://forbidden.test/a",
    "https://down.test/a",
    "https://slow.test/a",
    "https://dead.test/a"
  )
  out <- validate_robots(urls, robots_context(), base = "https://s.test/s.xml")
  expect_identical(unique(out$code), "ROBOTS_INDETERMINATE")
  said <- c(
    "the server answered HTTP 403",
    "the server answered HTTP 503",
    "the request for it timed out",
    "the request for it failed"
  )
  expect_identical(
    out$message,
    sprintf(
      paste0(
        "robots.txt gave no decision for %s (%s); ",
        "allow/disallow is undetermined."
      ),
      urls,
      said
    )
  )
})

test_that("each outcome of robotstxtr has its words", {
  outcomes <- c(
    "http_error",
    "timeout",
    "network_error",
    "tls_error",
    "redirect_error",
    "body_too_large",
    "partial_response",
    "fetched",
    "supplied",
    "input_invalid"
  )
  said <- robots_undecided_because(data.frame(fetch_outcome = outcomes))
  expect_false(anyNA(said))
  expect_no_match(said, "_|fetch outcome|HTTP NA")
  # One that is new to sitemapr is given as it is.
  expect_identical(
    robots_undecided_because(data.frame(fetch_outcome = "odd_one")),
    "fetch outcome: odd_one"
  )
})
