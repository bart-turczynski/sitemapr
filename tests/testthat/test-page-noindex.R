# Offline tests for the effective-noindex extractor + fold + finding producer
# (R/page-noindex.R; Layer E, Contract B/C, E.3; sitemap-spec §13.2).
#
# The three stages are tested separately — extraction, the crawler-applicability
# filter, and the per-engine fold — then together through the producer, then
# end-to-end through validate_sitemap()/validate_sitemap_ruleset(). Artifacts
# are constructed directly, so no network is involved.

# httr2 serves the mocked responses (Suggests).
skip_if_not_installed("httr2")

pn_art <- function(
  body = "<html><head></head></html>",
  outcome = "usable_body",
  requested = "https://example.com/a",
  headers = list("Content-Type" = "text/html; charset=UTF-8")
) {
  page_fetch_artifact(
    requested_url = requested,
    final_url = requested,
    hops = list(list(url = requested, status = 200L, location = NA_character_)),
    terminal_headers = headers,
    body = charToRaw(body),
    outcome = outcome,
    request_user_agent = "inspector/test"
  )
}

pn_run <- function(art, advertised = art$requested_url) {
  key <- art$requested_url
  entry <- list(fetch_url = key, advertised = advertised, artifact = art)
  entries <- stats::setNames(list(entry), key)
  structure(
    list(artifacts = entries, coverage = list()),
    class = "page_inspection_run"
  )
}

pn_meta <- function(content, name = "robots") {
  sprintf(
    "<html><head><meta name=\"%s\" content=\"%s\"></head></html>",
    name,
    content
  )
}

pn_headers <- function(...) {
  c(list("Content-Type" = "text/html; charset=UTF-8"), list(...))
}

# A header list carrying REPEATED X-Robots-Tag fields, which a named list
# literal cannot express without a duplicate argument.
pn_repeated_xrobots <- function(...) {
  values <- list(...)
  c(
    list("Content-Type" = "text/html; charset=UTF-8"),
    stats::setNames(values, rep("X-Robots-Tag", length(values)))
  )
}

# ---- stage 1: extraction -----------------------------------------------------

test_that("a meta robots noindex is extracted as an unscoped meta fact", {
  ex <- page_noindex_extract(pn_art(pn_meta("noindex")))
  expect_identical(ex$status, "observed")
  expect_length(ex$facts, 1L)
  expect_identical(ex$facts[[1L]]$channel, "meta")
  expect_identical(ex$facts[[1L]]$scope, "*")
  expect_identical(ex$facts[[1L]]$tokens, "noindex")
})

test_that("comma-separated and mixed-case directives normalize to tokens", {
  ex <- page_noindex_extract(pn_art(pn_meta("NoIndex, NoFollow")))
  expect_identical(ex$facts[[1L]]$tokens, c("noindex", "nofollow"))
})

test_that("a crawler-scoped meta name is captured with its scope", {
  ex <- page_noindex_extract(pn_art(pn_meta("noindex", name = "googlebot")))
  expect_identical(ex$facts[[1L]]$scope, "googlebot")
})

test_that("X-Robots-Tag is extracted, bare and crawler-prefixed", {
  ex <- page_noindex_extract(pn_art(
    headers = pn_headers("X-Robots-Tag" = "noindex")
  ))
  expect_identical(ex$facts[[1L]]$channel, "header")
  expect_identical(ex$facts[[1L]]$scope, "*")

  ex2 <- page_noindex_extract(pn_art(
    headers = pn_headers("X-Robots-Tag" = "googlebot: noindex")
  ))
  expect_identical(ex2$facts[[1L]]$scope, "googlebot")
  expect_identical(ex2$facts[[1L]]$tokens, "noindex")
})

test_that("repeated X-Robots-Tag headers each yield a fact", {
  ex <- page_noindex_extract(pn_art(
    # Repeated field names, built positionally: a literal duplicate
    # argument is what the HTTP response actually carries.
    headers = pn_repeated_xrobots("noindex", "bingbot: nofollow")
  ))
  expect_length(ex$facts, 2L)
  expect_setequal(
    vapply(ex$facts, function(f) f$scope, character(1L)),
    c("*", "bingbot")
  )
})

test_that("a rule with a value is not read as a crawler scope", {
  # "unavailable_after: ..." has a colon and names no crawler.
  ex <- page_noindex_extract(pn_art(
    headers = pn_headers("X-Robots-Tag" = "unavailable_after: 2030-01-01")
  ))
  expect_identical(ex$facts[[1L]]$scope, "*")
})

test_that("no directives yields absent; a bodyless outcome not_applicable", {
  expect_identical(page_noindex_extract(pn_art())$status, "absent")
  expect_identical(
    page_noindex_extract(pn_art(outcome = "transport_fail"))$status,
    "not_applicable"
  )
})

test_that("a malformed body degrades to no facts rather than erroring", {
  ex <- page_noindex_extract(pn_art("<html><head><meta name=robots"))
  expect_true(ex$status %in% c("absent", "observed"))
})

# ---- stage 2: the crawler-applicability filter -------------------------------

test_that("unscoped directives always apply; scoped only to their engine", {
  facts <- page_noindex_extract(pn_art(paste0(
    "<html><head>",
    "<meta name=\"robots\" content=\"nofollow\">",
    "<meta name=\"googlebot\" content=\"noindex\">",
    "</head></html>"
  )))$facts
  expect_length(page_noindex_applicable(facts, "google"), 2L)
  # Under Bing the googlebot-scoped directive drops out.
  bing <- page_noindex_applicable(facts, "bing")
  expect_length(bing, 1L)
  expect_identical(bing[[1L]]$scope, "*")
})

test_that("with no engine, only unscoped directives apply", {
  facts <- page_noindex_extract(
    pn_art(pn_meta("noindex", name = "googlebot"))
  )$facts
  # A googlebot-scoped directive is not a fact about "the generic crawler".
  expect_length(page_noindex_applicable(facts, NULL), 0L)
})

# ---- stage 3: the engine fold ------------------------------------------------

test_that("none is a noindex token (shorthand for noindex,nofollow)", {
  facts <- page_noindex_extract(pn_art(pn_meta("none")))$facts
  fold <- page_noindex_fold(facts, "google")
  expect_true(fold$meta_noindex)
  expect_true(fold$effective_noindex)
})

test_that("Google and Bing fold most-restrictive: noindex wins a conflict", {
  facts <- page_noindex_extract(pn_art(
    pn_meta("noindex"),
    headers = pn_headers("X-Robots-Tag" = "index")
  ))$facts
  for (engine in c("google", "bing")) {
    fold <- page_noindex_fold(facts, engine)
    expect_true(fold$effective_noindex, info = engine)
    expect_identical(fold$path, "conflict")
  }
})

test_that("Yandex folds allow-wins: an explicit index overrides noindex", {
  facts <- page_noindex_extract(pn_art(
    pn_meta("noindex"),
    headers = pn_headers("X-Robots-Tag" = "index")
  ))$facts
  fold <- page_noindex_fold(facts, "yandex")
  # The divergence direction that makes a naive fold wrong.
  expect_false(fold$effective_noindex)
  expect_true(fold$explicit_index)
})

test_that("with no opposing directive all three engines agree", {
  facts <- page_noindex_extract(pn_art(pn_meta("noindex")))$facts
  for (engine in c("google", "bing", "yandex")) {
    expect_true(
      page_noindex_fold(facts, engine)$effective_noindex,
      info = engine
    )
  }
})

test_that("the baseline computes no effective verdict", {
  facts <- page_noindex_extract(pn_art(pn_meta("noindex")))$facts
  fold <- page_noindex_fold(facts, NULL)
  expect_true(is.na(fold$effective_noindex))
  # The channel fact is still reported.
  expect_true(fold$meta_noindex)
})

test_that("the fold path distinguishes single- from cross-channel", {
  single <- page_noindex_fold(
    page_noindex_extract(pn_art(pn_meta("noindex")))$facts,
    "google"
  )
  expect_identical(single$path, "single_channel")

  cross <- page_noindex_fold(
    page_noindex_extract(pn_art(
      pn_meta("noindex"),
      headers = pn_headers("X-Robots-Tag" = "noindex")
    ))$facts,
    "google"
  )
  expect_identical(cross$path, "cross_channel")
})

# ---- producer provenance -----------------------------------------------------

test_that("single-channel is documented, cross-channel inferred", {
  single <- page_noindex_fold(
    page_noindex_extract(pn_art(pn_meta("noindex")))$facts,
    "google"
  )
  cross <- page_noindex_fold(
    page_noindex_extract(pn_art(
      pn_meta("noindex"),
      headers = pn_headers("X-Robots-Tag" = "noindex")
    ))$facts,
    "google"
  )
  expect_identical(page_noindex_provenance(single, "google"), "documented")
  # Applying the fold ACROSS channels has no worked example -> diagnostic only.
  expect_identical(page_noindex_provenance(cross, "google"), "inferred")
  # No engine -> no producer provenance; the assembler default stands.
  expect_true(is.na(page_noindex_provenance(single, NULL)))
})

# ---- the producer ------------------------------------------------------------

test_that("a meta noindex emits PAGE_META_ROBOTS_NOINDEX only", {
  f <- page_noindex_findings(pn_run(pn_art(pn_meta("noindex"))))
  expect_identical(nrow(f), 1L)
  expect_identical(f$code, "PAGE_META_ROBOTS_NOINDEX")
  expect_identical(f$layer, "page")
  expect_identical(f$severity, "error")
})

test_that("both channels fire independently when both carry a noindex", {
  f <- page_noindex_findings(pn_run(pn_art(
    pn_meta("noindex"),
    headers = pn_headers("X-Robots-Tag" = "noindex")
  )))
  # D2: the channel codes report provenance-of-signal, so BOTH rows appear.
  expect_setequal(
    f$code,
    c("PAGE_META_ROBOTS_NOINDEX", "PAGE_XROBOTSTAG_NOINDEX")
  )
})

test_that("a clean page emits nothing", {
  expect_identical(nrow(page_noindex_findings(pn_run(pn_art()))), 0L)
  expect_identical(
    nrow(page_noindex_findings(pn_run(pn_art(pn_meta("index, follow"))))),
    0L
  )
})

test_that("the finding carries the structured facts in context", {
  f <- page_noindex_findings(
    pn_run(pn_art(pn_meta("noindex"))),
    ruleset = list(ruleset = "google")
  )
  ctx <- f$context[[1L]]
  expect_identical(ctx$page_noindex_engine, "google")
  expect_true(ctx$page_noindex_effective)
  expect_identical(ctx$page_noindex_fold_path, "single_channel")
  expect_length(ctx$page_noindex_facts, 1L)
  # The raw directive rides evidence$excerpt (free-form), not context only.
  expect_match(f$evidence[[1L]]$excerpt, "noindex", fixed = TRUE)
})

test_that("Yandex allow-wins reaches the message and the verdict", {
  run <- pn_run(pn_art(
    pn_meta("noindex"),
    headers = pn_headers("X-Robots-Tag" = "index")
  ))
  y <- page_noindex_findings(run, ruleset = list(ruleset = "yandex"))
  expect_false(y$context[[1L]]$page_noindex_effective)
  expect_match(y$message[[1L]], "not effectively noindex", fixed = TRUE)

  g <- page_noindex_findings(run, ruleset = list(ruleset = "google"))
  expect_true(g$context[[1L]]$page_noindex_effective)
  expect_match(g$message[[1L]], "effectively noindex", fixed = TRUE)
})

test_that("interpretation does not require robotstxtr", {
  # §0.3: only the ACCESS checks may gate on the Suggests. The fold must run
  # with the sibling stubbed unavailable.
  local_mocked_bindings(robotstxtr_available = function() FALSE)
  f <- page_noindex_findings(
    pn_run(pn_art(pn_meta("noindex"))),
    ruleset = list(ruleset = "google")
  )
  expect_identical(nrow(f), 1L)
  expect_identical(f$context[[1L]]$page_noindex_engine, "google")
})

# ---- integration through the public entry points -----------------------------

pn_local_sitemap <- function(loc = "https://example.com/a") {
  xml <- paste0(
    '<urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">',
    "<url><loc>",
    loc,
    "</loc></url></urlset>"
  )
  path <- tempfile(fileext = ".xml")
  writeLines(xml, path)
  path
}

pn_mock_noindex <- function(url) {
  httr2::response(
    status_code = 200L,
    url = url,
    headers = list(
      "Content-Type" = "text/html; charset=UTF-8",
      "X-Robots-Tag" = "noindex"
    ),
    body = charToRaw(paste0(
      "<html><head><link rel=\"canonical\" href=\"",
      url,
      "\"></head></html>"
    ))
  )
}

test_that("validate_sitemap surfaces a noindex row under inspect_pages", {
  path <- pn_local_sitemap("https://example.com/a")
  httr2::local_mocked_responses(
    list(pn_mock_noindex("https://example.com/a"))
  )
  out <- validate_sitemap(path, inspect_pages = TRUE)
  rows <- out[out$code == "PAGE_XROBOTSTAG_NOINDEX", ]
  expect_identical(nrow(rows), 1L)
  # Baseline still emits the pinned ten columns.
  expect_identical(ncol(out), 10L)
})

test_that("the engine overlay stamps the fold provenance on the row", {
  path <- pn_local_sitemap("https://example.com/a")
  httr2::local_mocked_responses(
    list(pn_mock_noindex("https://example.com/a"))
  )
  out <- validate_sitemap_ruleset(path, "google", inspect_pages = TRUE)
  rows <- out[out$code == "PAGE_XROBOTSTAG_NOINDEX", ]
  expect_identical(nrow(rows), 1L)
  # Single-channel fold -> the producer's `documented`, overriding the
  # assembler's inherited_protocol default for this code.
  expect_identical(rows$provenance, "documented")
  expect_identical(rows$ruleset, "google")
})

test_that("inspect_pages = FALSE stays byte-identical with noindex active", {
  path <- pn_local_sitemap("https://example.com/a")
  off <- validate_sitemap(path)
  explicit_off <- validate_sitemap(path, inspect_pages = FALSE)
  expect_identical(off, explicit_off)
  expect_false("page" %in% off$layer)
})

# ---- guards and skips --------------------------------------------------------
#
# The defensive arms the public paths never reach: empty inputs, an engine with
# no crawler vocabulary, and the per-item `next`es that keep one unusable
# occurrence from aborting a run. Exercised by calling the internals directly.

test_that("an unknown engine answers to no crawler names", {
  # The switch default. Scoping is a local constant, so an engine outside the
  # three overlays scopes nothing rather than erroring.
  expect_identical(page_engine_crawlers("duckduckbot"), character(0))
})

test_that("an absent directive value tokenizes to nothing", {
  expect_identical(page_directive_tokens(NULL), character(0))
  expect_identical(page_directive_tokens(character(0)), character(0))
})

test_that("an empty body yields no meta facts", {
  expect_identical(page_meta_robots_facts(NULL), list())
  expect_identical(page_meta_robots_facts(raw(0)), list())
})

test_that("an unparseable body yields no meta facts", {
  # read_html() is lenient enough that no byte sequence reliably fails it, so
  # the parse-failure guard is forced with a stubbed parser.
  facts <- with_mocked_bindings(
    page_meta_robots_facts(charToRaw("<html></html>")),
    read_html = function(...) stop("unparseable"),
    .package = "xml2"
  )
  expect_identical(facts, list())
})

test_that("a meta name we do not recognize is skipped", {
  # `description` carries a name and a content, so it reaches the loop and is
  # rejected there rather than by the XPath.
  ex <- page_noindex_extract(pn_art(paste0(
    "<html><head>",
    "<meta name=\"description\" content=\"noindex\">",
    "</head></html>"
  )))
  expect_identical(ex$status, "absent")
})

test_that("an X-Robots-Tag carrying no tokens is skipped", {
  facts <- page_xrobots_facts(list("X-Robots-Tag" = c("", "noindex")))
  expect_length(facts, 1L)
  expect_identical(facts[[1L]]$raw, "noindex")
})

test_that("no facts survive the applicability filter trivially", {
  expect_identical(page_noindex_applicable(list(), "google"), list())
})

test_that("the baseline ruleset selects no engine", {
  # Both spellings of "no engine fold" (§13.4).
  expect_null(page_noindex_engine(list(ruleset = "sitemaps.org")))
  expect_null(page_noindex_engine(list()))
})

test_that("a channel with no raw directive excerpts as its own name", {
  expect_identical(page_noindex_excerpt(list(), "meta"), "meta")
  meta_only <- list(list(channel = "meta", raw = "noindex"))
  expect_identical(page_noindex_excerpt(meta_only, "header"), "header")
})

test_that("a run with no artifacts produces no findings", {
  run <- structure(
    list(artifacts = list(), coverage = list()),
    class = "page_inspection_run"
  )
  expect_identical(nrow(page_noindex_findings(run)), 0L)
})

test_that("a subject with no fetched artifact is skipped, not fatal", {
  run <- pn_run(pn_art(pn_meta("noindex")))
  subjects <- list(
    loc = c("https://example.com/never-fetched", "https://example.com/a"),
    base = c("https://example.com/s.xml", "https://example.com/s.xml")
  )
  f <- page_noindex_findings(run, subjects = subjects)
  # The unfetched loc drops out; the fetched one still reports.
  expect_identical(nrow(f), 1L)
  expect_identical(f$code, "PAGE_META_ROBOTS_NOINDEX")
})

# ---- rules for other crawlers (#154) -----------------------------------------

# What one X-Robots-Tag value says, as "scope: rule | rule" for each crawler.
pn_header_rules <- function(value) {
  vapply(
    page_xrobots_facts(list("X-Robots-Tag" = value)),
    function(f) paste0(f$scope, ": ", paste(f$tokens, collapse = " | ")),
    ""
  )
}

pn_engine_findings <- function(art, engine) {
  page_noindex_findings(pn_run(art), ruleset = list(ruleset = engine))
}

test_that("a rule for Google News or Images is none for Google Search", {
  # "`googlebot`: for all text results. `googlebot-news`: for news results",
  # and other names "are ignored" (Google, robots meta tag).
  for (name in c("googlebot-news", "googlebot-image", "google")) {
    tag <- pn_art(pn_meta("noindex", name = name))
    expect_identical(nrow(pn_engine_findings(tag, "google")), 0L, info = name)
    header <- pn_art(
      headers = pn_headers("X-Robots-Tag" = paste0(name, ": noindex"))
    )
    expect_identical(
      nrow(pn_engine_findings(header, "google")),
      0L,
      info = name
    )
  }
  for (name in c("robots", "googlebot", "Googlebot")) {
    found <- pn_engine_findings(pn_art(pn_meta("noindex", name)), "google")
    expect_identical(found$code, "PAGE_META_ROBOTS_NOINDEX", info = name)
    expect_identical(found$severity, "error", info = name)
  }
})

test_that("rules for an unknown crawler count for nobody", {
  for (value in c("otherbot: nofollow, noindex", "otherbot: noindex, all")) {
    art <- pn_art(headers = pn_headers("X-Robots-Tag" = value))
    for (engine in c("google", "bing", "yandex", "sitemaps.org")) {
      expect_identical(
        nrow(pn_engine_findings(art, engine)),
        0L,
        info = paste(engine, value)
      )
    }
  }
  # Each header starts anew.
  art <- pn_art(headers = pn_repeated_xrobots("otherbot: nofollow", "noindex"))
  expect_identical(
    pn_engine_findings(art, "google")$code,
    "PAGE_XROBOTSTAG_NOINDEX"
  )
})

test_that("a crawler's name holds for the rules up to the next name", {
  expect_identical(
    pn_header_rules(
      "nofollow, googlebot: noarchive, NoIndex, OtherBot/2.0: none, 360bot:all"
    ),
    c(
      "*: nofollow",
      "googlebot: noarchive | noindex",
      "otherbot/2.0: none",
      "360bot: all"
    )
  )
  raw <- vapply(
    page_xrobots_facts(list("X-Robots-Tag" = "all, googlebot: none, nofollow")),
    `[[`,
    "",
    "raw"
  )
  expect_identical(raw, c("all", "googlebot: none, nofollow"))
  expect_identical(pn_header_rules("googlebot:, noindex"), "googlebot: noindex")
  expect_identical(pn_header_rules("otherbot:"), character(0))
})

test_that("a value or a date with a colon is no crawler's name", {
  dates <- c(
    "25 Jun 2010 15:00:00 PST",
    "Fri, 25 Jun 2010 15:00:00 GMT",
    "Friday, 25-Jun-10 15:00:00 UTC",
    "2010-06-25T15:00:00Z",
    "Fri, 2010-06-25T15:00:00Z"
  )
  rules <- c(
    paste("unavailable_after:", dates),
    "max-snippet: 50",
    "Max-Image-Preview:large",
    "max-video-preview : -1"
  )
  for (rule in rules) {
    said <- pn_header_rules(paste0(rule, ", noindex"))
    expect_length(said, 1L)
    expect_match(said, "^[*]: .*[|] noindex$", info = rule)
    # Behind a name they are rules of that crawler.
    said <- pn_header_rules(paste0("otherbot: ", rule, ", noindex"))
    expect_length(said, 1L)
    expect_match(said, "^otherbot: .*[|] noindex$", info = rule)
  }
})

test_that("a header with text outside ASCII has its rules read all the same", {
  value <- "otherbot: \u00e9, googlebot: noindex"
  facts <- page_xrobots_facts(list("X-Robots-Tag" = value))
  expect_identical(vapply(facts, `[[`, "", "scope"), c("otherbot", "googlebot"))
})

test_that("the message names the noindex, the evidence what counts", {
  art <- pn_art(
    paste0(
      "<html><head>",
      "<meta name=\"robots\" content=\"nofollow\">",
      "<meta name=\"Googlebot\" content=\"noindex\">",
      "<meta name=\"bingbot\" content=\"noarchive\">",
      "</head></html>"
    ),
    headers = pn_repeated_xrobots(
      "googlebot: none, bingbot: nosnippet",
      "noindex"
    )
  )
  found <- pn_engine_findings(art, "google")
  excerpt <- vapply(found$evidence, `[[`, "", "excerpt")

  expect_match(
    found$message[[1L]],
    "carries a noindex in <meta name=\"googlebot\">;",
    fixed = TRUE
  )
  expect_identical(excerpt[[1L]], "nofollow; noindex")
  expect_match(
    found$message[[2L]],
    paste(
      "carries a noindex in the X-Robots-Tag header for googlebot and",
      "the X-Robots-Tag header;"
    ),
    fixed = TRUE
  )
  expect_identical(excerpt[[2L]], "googlebot: none; noindex")

  plain <- page_noindex_findings(pn_run(pn_art(pn_meta("noindex"))))
  expect_identical(
    plain$message,
    paste(
      "Advertised page https://example.com/a carries a noindex in",
      "<meta name=\"robots\">."
    )
  )
})

test_that("a News rule leaves a page of a validation without a finding", {
  path <- pn_local_sitemap("https://example.com/a")
  httr2::local_mocked_responses(function(req) {
    httr2::response(
      status_code = 200L,
      url = req$url,
      headers = list(
        "Content-Type" = "text/html",
        "X-Robots-Tag" = "googlebot-image: noindex"
      ),
      body = charToRaw(pn_meta("noindex", name = "googlebot-news"))
    )
  })
  out <- validate_sitemap_ruleset(path, "google", inspect_pages = TRUE)
  noindex <- c("PAGE_META_ROBOTS_NOINDEX", "PAGE_XROBOTSTAG_NOINDEX")
  expect_identical(nrow(found(out, noindex)), 0L)
})
