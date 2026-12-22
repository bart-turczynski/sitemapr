# Engine-conformance matrix (SITE-rmjfmatv): the per-engine format-acceptance
# and index-child scope differences of docs/sitemap-spec.md 12.3 and 12.2(b),
# run offline across all four sitemap_rulesets().
#
# Every matrix row keeps two things apart:
#   - `expected`: the externally justified verdict of the spec cell, bound to
#     its ADR-009 provenance tag, the docs/references.md evidence URL, the spec
#     section and the ruleset revision it was checked against;
#   - `observed`: what the package does today, read from its own producers.
# A row's status is then "pass", "gap" (a recorded, unsettled difference,
# pinned at today's value) or "not_evaluated" (no origin, a host-less child,
# a dormant producer). A not_evaluated row is never a pass.
#
# Recorded gaps, pinned and NOT fixed here (each changes public output, so the
# fix is the owner's call):
#   baseline-dormant: sitemaps.org documents same-site index children
#     (12.2b), but index_child_scope_findings() returns empty under the
#     baseline (NULL spec), so a cross-site child under sitemaps.org yields no
#     finding. The predicate's own baseline verdict is shown separately.
#   yandex-index-child-feed: yandex rejects RSS/Atom (12.3), but only the
#     top-level feed path calls validate_engine_format(), so a feed listed as
#     an index child gets no ENGINE_UNSUPPORTED_SITEMAP_FORMAT.
#   empty-index-origin: an empty-string index URL has no authority, yet the
#     predicate flags every hosted child as out of scope under an overlay.
#     The pipeline guards only NA (validate_index_parts()), not "".
#
# When a gap closes or moves, its row goes red: re-pin it here.

conf_fixture <- function(name) test_path("fixtures", name)

conf_revision <- "2026-07-16"

# Evidence: docs/references.md rows. URLs split to keep 80 columns.
ev_protocol <- "https://www.sitemaps.org/protocol.html"
ev_google <- paste0(
  "https://developers.google.com/search/docs/",
  "crawling-indexing/sitemaps/"
)
ev_google_build <- paste0(ev_google, "build-sitemap")
ev_google_large <- paste0(ev_google, "large-sitemaps")
ev_bing <- "https://www.bing.com/webmasters/help/Sitemaps-3b5cf6ed"
ev_yandex <- "https://yandex.com/support/webmaster/en/"
ev_yandex_formats <- paste0(ev_yandex, "controlling-robot/sitemap")

conf_provenance_tags <- c(
  "documented",
  "inherited_protocol",
  "application_choice",
  "inferred",
  "documentation_gap",
  "documentation_conflict",
  "advisory"
)

conf_spec <- function(ruleset) {
  findings_ruleset_spec(ruleset, ruleset_context())
}

# One named-by-ruleset vector, in sitemap_rulesets() order.
by_ruleset <- function(so, google, bing, yandex) {
  c("sitemaps.org" = so, google = google, bing = bing, yandex = yandex)
}

# Status of each row. A not_evaluated observation is never a pass, and a
# recorded gap is never a pass either, whatever it observes.
conformance_status <- function(m) {
  status <- rep("fail", nrow(m))
  status[m$observed == m$expected] <- "pass"
  status[!is.na(m$gap)] <- "gap"
  status[m$observed == "not_evaluated"] <- "not_evaluated"
  status
}

# Every way a matrix can be wrong, as one character vector (empty when the
# matrix holds), so a check is a single expectation and expect_failure() can
# wrap it.
conformance_problems <- function(m) {
  status <- conformance_status(m)
  label <- paste(m$ruleset, m$case, sep = " x ")
  bad <- status == "fail"
  moved <- !is.na(m$gap) & m$observed != m$pinned
  closed <- !is.na(m$gap) & m$observed == m$expected
  unevaluated <- is.na(m$gap) &
    m$observed == "not_evaluated" &
    m$expected != "not_evaluated"
  c(
    sprintf(
      "%s: expected %s, observed %s",
      label,
      m$expected,
      m$observed
    )[bad],
    sprintf(
      "%s: gap %s moved to %s (pinned %s)",
      label,
      m$gap,
      m$observed,
      m$pinned
    )[moved],
    sprintf("%s: gap %s closed; re-pin", label, m$gap)[closed],
    sprintf(
      "%s: expected %s, not evaluated",
      label,
      m$expected
    )[unevaluated]
  )
}

expect_conformance <- function(m) {
  expect_identical(conformance_problems(m), character(0))
}

# ---- Format axis (spec 12.3) -------------------------------------------------
#
# Expected states and provenance per 12.3. The sitemaps.org column is
# inherited_protocol; an overlay cell its engine's current format list states
# is documented; Google Atom 0.3 is absent from Google's list, so it is
# not_documented with a documentation_gap tag (ADR-009 section 0: confirmed
# absent, diagnostic only), never "supported".

format_fixtures <- c(
  urlset = "valid-minimal.xml",
  index = "valid-index.xml",
  text = "valid-text.txt",
  rss2.0 = "feed-rss2.xml",
  atom1.0 = "feed-atom10.xml",
  atom0.3 = "feed-atom03.xml"
)
feed_formats <- c("rss2.0", "atom1.0", "atom0.3")

format_expected <- list(
  urlset = by_ruleset("supported", "supported", "supported", "supported"),
  index = by_ruleset("supported", "supported", "supported", "supported"),
  text = by_ruleset("supported", "supported", "supported", "supported"),
  rss2.0 = by_ruleset("supported", "supported", "supported", "unsupported"),
  atom1.0 = by_ruleset("supported", "supported", "supported", "unsupported"),
  atom0.3 = by_ruleset(
    "supported",
    "not_documented",
    "supported",
    "unsupported"
  )
)

format_provenance <- function(ruleset, format) {
  if (identical(ruleset, "sitemaps.org")) {
    return("inherited_protocol")
  }
  if (identical(ruleset, "google") && identical(format, "atom0.3")) {
    return("documentation_gap")
  }
  "documented"
}

format_evidence <- by_ruleset(
  ev_protocol,
  ev_google_build,
  ev_bing,
  ev_yandex_formats
)

# What the package says for one (ruleset, format): the engine support table for
# a feed dialect, cross-checked against the end-to-end finding. XML and text
# have no rejection path, so for them only the finding can speak. An
# inconsistent pair (table says unsupported, no finding, or the reverse) is
# its own observation, so it can never read as a pass.
observe_format <- function(ruleset, format) {
  path <- conf_fixture(format_fixtures[[format]])
  codes <- validate_sitemap_ruleset(path, ruleset)$code
  finding <- "ENGINE_UNSUPPORTED_SITEMAP_FORMAT" %in% codes
  support <- if (format %in% feed_formats) {
    engine_format_support(parse_feed(path)$variant, conf_spec(ruleset))
  } else if (finding) {
    "unsupported"
  } else {
    "supported"
  }
  if (finding != identical(support, "unsupported")) {
    return("inconsistent")
  }
  support
}

format_matrix <- function() {
  grid <- expand.grid(
    ruleset = sitemap_rulesets(),
    case = names(format_fixtures),
    stringsAsFactors = FALSE
  )
  n <- nrow(grid)
  idx <- seq_len(n)
  grid$axis <- rep("format", n)
  grid$expected <- vapply(
    idx,
    function(i) format_expected[[grid$case[i]]][[grid$ruleset[i]]],
    character(1)
  )
  grid$provenance <- vapply(
    idx,
    function(i) format_provenance(grid$ruleset[i], grid$case[i]),
    character(1)
  )
  grid$spec_section <- rep("12.3", n)
  grid$evidence <- unname(format_evidence[grid$ruleset])
  grid$evidence_note <- rep(NA_character_, n)
  grid$revision <- vapply(grid$ruleset, ruleset_revision, character(1))
  grid$gap <- rep(NA_character_, n)
  grid$pinned <- rep(NA_character_, n)
  grid$observed <- vapply(
    idx,
    function(i) observe_format(grid$ruleset[i], grid$case[i]),
    character(1)
  )
  grid
}

test_that("the format matrix matches spec 12.3 under all four rulesets", {
  m <- format_matrix()
  expect_identical(nrow(m), 24L)
  expect_setequal(unique(m$ruleset), sitemap_rulesets())
  expect_conformance(m)
  expect_identical(conformance_status(m), rep("pass", 24L))
})

test_that("bing accepts Atom 0.3; google leaves it not_documented", {
  m <- format_matrix()
  cell <- function(r, f) m[m$ruleset == r & m$case == f, ]
  bing <- cell("bing", "atom0.3")
  expect_identical(bing$observed, "supported")
  expect_identical(bing$provenance, "documented")
  expect_identical(bing$evidence, ev_bing)

  # Google Atom 0.3 emits no finding, and the matrix must not read that
  # silence as "supported": the observation comes from the support table.
  google <- cell("google", "atom0.3")
  expect_identical(google$observed, "not_documented")
  expect_identical(google$provenance, "documentation_gap")
  path <- conf_fixture("feed-atom03.xml")
  expect_false(
    "ENGINE_UNSUPPORTED_SITEMAP_FORMAT" %in%
      validate_sitemap_ruleset(path, "google")$code
  )
})

test_that("yandex extracts feed rows yet rejects the feed format", {
  # Extraction (parse capability) is ruleset-free: parse_feed() takes no
  # ruleset. Acceptance is per engine: the same bytes fire the yandex format
  # finding. Both facts sit on the same row of evidence.
  for (dialect in feed_formats) {
    path <- conf_fixture(format_fixtures[[dialect]])
    parsed <- parse_feed(path)
    expect_identical(parsed$variant, dialect)
    expect_gt(nrow(parsed$rows), 0L)
    out <- validate_sitemap_ruleset(path, "yandex")
    fmt <- out[out$code == "ENGINE_UNSUPPORTED_SITEMAP_FORMAT", ]
    expect_identical(nrow(fmt), 1L)
    expect_identical(fmt$provenance, "documented")
    expect_identical(fmt$ruleset, "yandex")
    expect_identical(fmt$ruleset_revision, conf_revision)
  }
  # The extracted RSS rows still reach the protocol layer under yandex: the
  # fixture's RFC-822 pubDate surfaces as a lastmod finding next to the
  # rejection.
  rss <- validate_sitemap_ruleset(conf_fixture("feed-rss2.xml"), "yandex")
  expect_true("PROTOCOL_LASTMOD_INVALID" %in% rss$code)
})

test_that("a yandex feed listed as an index child gets no format finding", {
  # Gap yandex-index-child-feed. Offline: the index and its feed child are
  # served by an httr2 mock through the fake ssrfr bridge.
  skip_if_not_installed("httr2")
  root <- "https://example.com/sitemap.xml"
  child <- "https://example.com/feed.xml"
  bodies <- list()
  bodies[[root]] <- paste0(
    "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n",
    "<sitemapindex xmlns=\"http://www.sitemaps.org/schemas/sitemap/0.9\">",
    "<sitemap><loc>",
    child,
    "</loc></sitemap></sitemapindex>\n"
  )
  bodies[[child]] <- paste(
    readLines(conf_fixture("feed-rss2.xml"), encoding = "UTF-8"),
    collapse = "\n"
  )
  seen <- new.env()
  seen$urls <- character(0)
  httr2::local_mocked_responses(function(req) {
    seen$urls <- c(seen$urls, req$url)
    body <- bodies[[req$url]]
    if (is.null(body)) {
      return(httr2::response(status_code = 404, url = req$url))
    }
    httr2::response(
      status_code = 200,
      url = req$url,
      headers = list("Content-Type" = "application/xml; charset=UTF-8"),
      body = charToRaw(body)
    )
  })

  codes <- validate_sitemap_ruleset(root, "yandex")$code
  # The child was reached, so the silence is the gap, not a fetch failure.
  expect_true(child %in% seen$urls)
  finding <- "ENGINE_UNSUPPORTED_SITEMAP_FORMAT" %in% codes
  m <- data.frame(
    ruleset = "yandex",
    case = "index_child_feed",
    axis = "format",
    expected = "unsupported",
    provenance = "documented",
    spec_section = "12.3",
    evidence = ev_yandex_formats,
    evidence_note = NA_character_,
    revision = ruleset_revision("yandex"),
    gap = "yandex-index-child-feed",
    pinned = "not_evaluated",
    observed = if (finding) "unsupported" else "not_evaluated",
    stringsAsFactors = FALSE
  )
  expect_conformance(m)
  # The gap row is labeled, and its silence is not_evaluated, not a pass.
  expect_identical(conformance_status(m), "not_evaluated")
})

# ---- Index-child scope axis (spec 12.2b) -------------------------------------
#
# Paired cases against one index, each pair differing in ONE thing:
#   same_dir / above_dir: directory only (same host);
#   above_dir / cross_site_above, same_dir / cross_site_same_dir: origin only;
#   same_dir / scheme_http: scheme only; same_dir / upper_host: host case only.
# not_evaluable cases: a host-less child, an NA index URL (a local file with no
# origin), and an empty index URL (gap empty-index-origin).

scope_index <- "https://example.com/deep/sitemap-index.xml"

scope_cases <- list(
  same_dir = list(
    index = scope_index,
    child = "https://example.com/deep/child.xml",
    expected = by_ruleset("in_scope", "in_scope", "in_scope", "in_scope")
  ),
  above_dir = list(
    index = scope_index,
    child = "https://example.com/child.xml",
    expected = by_ruleset("in_scope", "out_of_scope", "in_scope", "in_scope")
  ),
  cross_site_above = list(
    index = scope_index,
    child = "https://other.example.net/child.xml",
    expected = rep("out_of_scope", 4L)
  ),
  cross_site_same_dir = list(
    index = scope_index,
    child = "https://other.example.net/deep/child.xml",
    expected = rep("out_of_scope", 4L)
  ),
  scheme_http = list(
    index = scope_index,
    child = "http://example.com/deep/child.xml",
    expected = rep("out_of_scope", 4L)
  ),
  # Host comparison is case-insensitive (RFC 3986 3.2.2); the URL adapter
  # lowercases the host before the authority comparison.
  upper_host = list(
    index = scope_index,
    child = "https://EXAMPLE.COM/deep/child.xml",
    expected = rep("in_scope", 4L)
  ),
  hostless_child = list(
    index = scope_index,
    child = "/deep/child.xml",
    expected = rep("not_evaluated", 4L)
  ),
  na_index = list(
    index = NA_character_,
    child = "https://example.com/deep/child.xml",
    expected = rep("not_evaluated", 4L)
  ),
  empty_index = list(
    index = "",
    child = "https://example.com/deep/child.xml",
    expected = rep("not_evaluated", 4L)
  )
)
evaluable_cases <- c(
  "same_dir",
  "above_dir",
  "cross_site_above",
  "cross_site_same_dir",
  "scheme_http",
  "upper_host"
)

scope_provenance <- by_ruleset(
  "documented",
  "documented",
  "inherited_protocol",
  "documented"
)
scope_evidence <- by_ruleset(
  ev_protocol,
  ev_google_large,
  ev_protocol,
  ev_protocol
)

# Keep the provenance from 12.2b for comparison with the emitted finding.
# The error dictionary's location message concerns page scope (12.2a).
# Record the limit of our evidence separately from that published tag.
yandex_scope_note <- paste(
  "Protocol evidence only.",
  "No Yandex source for same-site index children identified in references.md."
)

# The recorded gap (and its pinned observation) for one (ruleset, case), or NA.
scope_gap <- function(ruleset, case) {
  if (identical(ruleset, "sitemaps.org") && case %in% evaluable_cases) {
    return(c(gap = "baseline-dormant", pinned = "not_evaluated"))
  }
  if (!identical(ruleset, "sitemaps.org") && identical(case, "empty_index")) {
    return(c(gap = "empty-index-origin", pinned = "out_of_scope"))
  }
  c(gap = NA_character_, pinned = NA_character_)
}

scope_has_host <- function(url) {
  if (is.na(url) || !nzchar(url)) {
    return(FALSE)
  }
  host <- as.character(parse_url_adapter(url)$host)
  !is.na(host) && nzchar(host)
}

# Preserve actual findings even for a missing origin (empty-index-origin).
# Interpret silence only for hosted pairs and an active producer. A known
# cross-site child tests activity under the same spec, including NULL.
observe_scope <- function(ruleset, case) {
  cs <- scope_cases[[case]]
  spec <- conf_spec(ruleset)
  flagged <- function(pair) {
    out <- index_child_scope_findings(pair$index, pair$child, scope_index, spec)
    "INDEX_CHILD_OUT_OF_SCOPE" %in% out$code
  }
  if (flagged(cs)) {
    return("out_of_scope")
  }
  evaluable <- scope_has_host(cs$index) &&
    scope_has_host(cs$child) &&
    flagged(scope_cases$cross_site_same_dir)
  if (evaluable) "in_scope" else "not_evaluated"
}

# The predicate's own verdict with the ruleset named directly, so the baseline's
# expected verdict shows even though its producer is dormant.
predicate_scope <- function(ruleset, case) {
  cs <- scope_cases[[case]]
  oos <- index_child_out_of_scope(cs$index, cs$child, list(ruleset = ruleset))
  if (oos) "out_of_scope" else "in_scope"
}

scope_matrix <- function() {
  grid <- expand.grid(
    ruleset = sitemap_rulesets(),
    case = names(scope_cases),
    stringsAsFactors = FALSE
  )
  n <- nrow(grid)
  idx <- seq_len(n)
  grid$axis <- rep("index_child_scope", n)
  grid$expected <- vapply(
    idx,
    function(i) {
      unname(scope_cases[[grid$case[i]]]$expected[
        match(grid$ruleset[i], sitemap_rulesets())
      ])
    },
    character(1)
  )
  not_evaluable <- grid$expected == "not_evaluated"
  # A not-evaluable row is sitemapr's own choice (the spec is silent on a
  # child with no host or an index with no origin), so it has no engine
  # evidence URL.
  grid$provenance <- ifelse(
    not_evaluable,
    "application_choice",
    unname(scope_provenance[grid$ruleset])
  )
  grid$spec_section <- rep("12.2b", n)
  grid$evidence <- unname(scope_evidence[grid$ruleset])
  grid$evidence[not_evaluable] <- NA_character_
  grid$evidence_note <- rep(NA_character_, n)
  grid$evidence_note[grid$ruleset == "yandex" & !not_evaluable] <-
    yandex_scope_note
  grid$revision <- vapply(grid$ruleset, ruleset_revision, character(1))
  gaps <- lapply(idx, function(i) scope_gap(grid$ruleset[i], grid$case[i]))
  grid$gap <- vapply(gaps, `[[`, character(1), "gap")
  grid$pinned <- vapply(gaps, `[[`, character(1), "pinned")
  grid$observed <- vapply(
    idx,
    function(i) observe_scope(grid$ruleset[i], grid$case[i]),
    character(1)
  )
  grid
}

test_that("the index-child scope matrix matches spec 12.2b", {
  m <- scope_matrix()
  expect_identical(nrow(m), 36L)
  expect_setequal(unique(m$ruleset), sitemap_rulesets())
  expect_conformance(m)
  status <- conformance_status(m)
  expect_identical(sum(status == "pass"), 18L)
  expect_identical(sum(status == "gap"), 3L)
  expect_identical(sum(status == "not_evaluated"), 15L)
})

test_that("a same-host child above the index dir splits baseline and google", {
  m <- scope_matrix()
  cell <- function(r, cs) m[m$ruleset == r & m$case == cs, ]
  # Google: out of scope, a documented finding fires.
  expect_identical(cell("google", "above_dir")$observed, "out_of_scope")
  # Baseline: in scope by the documented rule (no directory restriction on
  # index children), shown by the predicate; the producer is dormant.
  expect_identical(cell("sitemaps.org", "above_dir")$expected, "in_scope")

  baseline <- cell("sitemaps.org", "above_dir")
  expect_identical(predicate_scope("sitemaps.org", "above_dir"), "in_scope")
  expect_identical(baseline$observed, "not_evaluated")
  expect_identical(baseline$gap, "baseline-dormant")
  # Bing and yandex agree with the baseline rule.
  expect_identical(cell("bing", "above_dir")$observed, "in_scope")
  expect_identical(cell("yandex", "above_dir")$observed, "in_scope")
})

test_that("the predicate gives the spec verdict for every evaluable row", {
  # This is where the baseline-dormant gap shows its expected verdict: the
  # predicate already knows the sitemaps.org same-site rule.
  m <- scope_matrix()
  rows <- m[m$case %in% evaluable_cases, ]
  predicted <- vapply(
    seq_len(nrow(rows)),
    function(i) predicate_scope(rows$ruleset[i], rows$case[i]),
    character(1)
  )
  expect_identical(predicted, rows$expected)
})

test_that("a missing origin or host-less child never counts as a pass", {
  m <- scope_matrix()
  rows <- m[m$case %in% c("hostless_child", "na_index"), ]
  expect_identical(nrow(rows), 8L)
  expect_identical(rows$observed, rep("not_evaluated", 8L))
  expect_identical(conformance_status(rows), rep("not_evaluated", 8L))
  # The producer is silent on these rows, and the bare predicate even calls the
  # host-less child in scope: silence alone would have read as a pass.
  hl <- scope_cases$hostless_child
  na <- scope_cases$na_index
  for (r in sitemap_rulesets()) {
    expect_false(
      index_child_out_of_scope(hl$index, hl$child, list(ruleset = r))
    )
    out <- index_child_scope_findings(
      na$index,
      na$child,
      scope_index,
      conf_spec(r)
    )
    expect_identical(nrow(out), 0L)
  }
})

test_that("a missing verdict fails an evaluable scope row without a gap", {
  m <- scope_matrix()
  row <- m[m$ruleset == "google" & m$case == "same_dir", ]
  expect_conformance(row)

  row$observed <- "not_evaluated"
  expect_identical(
    conformance_problems(row),
    "google x same_dir: expected in_scope, not evaluated"
  )
  expect_failure(expect_conformance(row))
})

test_that("an empty index URL flags every hosted child (gap pinned)", {
  m <- scope_matrix()
  rows <- m[m$case == "empty_index", ]
  expect_identical(
    rows$observed,
    c("not_evaluated", "out_of_scope", "out_of_scope", "out_of_scope")
  )
  expect_identical(
    conformance_status(rows),
    c("not_evaluated", "gap", "gap", "gap")
  )
})

test_that("a silent producer cannot put an empty index in scope", {
  real <- index_child_scope_findings
  local_mocked_bindings(
    index_child_scope_findings = function(index_url, ...) {
      if (identical(index_url, "")) {
        return(empty_index_findings())
      }
      real(index_url, ...)
    }
  )
  m <- scope_matrix()
  rows <- m[m$case == "empty_index", ]
  expect_identical(rows$observed, rep("not_evaluated", 4L))
  expect_identical(conformance_status(rows), rep("not_evaluated", 4L))
  problems <- conformance_problems(rows)
  closed <- grep("gap empty-index-origin closed", problems, fixed = TRUE)
  expect_length(closed, 3L)
})

test_that("an active baseline can pass even with a NULL spec", {
  real <- index_child_scope_findings
  local_mocked_bindings(
    index_child_scope_findings = function(index, child, base, ruleset) {
      if (is.null(ruleset)) {
        ruleset <- list(ruleset = "sitemaps.org")
      }
      real(index, child, base, ruleset)
    }
  )
  m <- scope_matrix()
  rows <- m[m$ruleset == "sitemaps.org" & m$case %in% evaluable_cases, ]
  expect_identical(rows$observed, rows$expected)
  problems <- conformance_problems(rows)
  closed <- grep("gap baseline-dormant closed", problems, fixed = TRUE)
  expect_length(closed, 6L)
  rows$gap <- rows$pinned <- NA_character_
  expect_conformance(rows)
  expect_identical(conformance_status(rows), rep("pass", 6L))
})

test_that("Yandex index children disclose the limit of protocol evidence", {
  m <- scope_matrix()
  rows <- m[m$ruleset == "yandex" & m$case %in% evaluable_cases, ]
  expect_identical(rows$evidence, rep(ev_protocol, 6L))
  expect_identical(rows$evidence_note, rep(yandex_scope_note, 6L))
  expect_identical(sum(!is.na(m$evidence_note)), 6L)
})

# ---- Provenance and evidence binding -----------------------------------------

# Validate scope_index, served offline with `child` as its one child, through
# the public entry point, and return the INDEX_CHILD_OUT_OF_SCOPE rows the
# assembler emitted (provenance column included).
emitted_scope_findings <- function(ruleset, child) {
  skip_if_not_installed("httr2")
  index_body <- paste0(
    "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n",
    "<sitemapindex xmlns=\"http://www.sitemaps.org/schemas/sitemap/0.9\">",
    "<sitemap><loc>",
    child,
    "</loc></sitemap></sitemapindex>\n"
  )
  child_body <- paste(
    readLines(conf_fixture("valid-minimal.xml"), encoding = "UTF-8"),
    collapse = "\n"
  )
  httr2::local_mocked_responses(function(req) {
    body <- if (identical(req$url, scope_index)) index_body else child_body
    httr2::response(
      status_code = 200,
      url = req$url,
      headers = list("Content-Type" = "application/xml; charset=UTF-8"),
      body = charToRaw(body)
    )
  })
  out <- validate_sitemap_ruleset(scope_index, ruleset)
  out[out$code == "INDEX_CHILD_OUT_OF_SCOPE", ]
}

test_that("a fired scope finding carries the row's provenance tag", {
  # Every fired, non-gap row is re-run through validate_sitemap_ruleset(), so
  # the provenance compared is the one written on the emitted finding.
  m <- scope_matrix()
  fired <- m[m$observed == "out_of_scope" & is.na(m$gap), ]
  expect_identical(nrow(fired), 10L)
  expect_setequal(unique(fired$ruleset), c("google", "bing", "yandex"))
  for (i in seq_len(nrow(fired))) {
    row <- fired[i, ]
    out <- emitted_scope_findings(row$ruleset, scope_cases[[row$case]]$child)
    label <- paste(row$ruleset, row$case, sep = " x ")
    expect_identical(nrow(out), 1L, label = label)
    expect_identical(out$provenance, row$provenance, label = label)
    expect_identical(out$ruleset, row$ruleset, label = label)
    expect_identical(out$ruleset_revision, row$revision, label = label)
  }
})

conf_bindings_absent <- paste(
  "spec-section and references.md bindings not checked:",
  "docs/ is absent (built package)"
)

# Check that the cited spec sections and evidence URLs still exist under
# `root`/docs. docs/ is .Rbuildignore'd, so under R CMD check it is absent:
# then this says so in one message, never silently. Returns whether it checked.
expect_doc_bindings <- function(m, root = test_path("..", "..")) {
  docs <- file.path(root, "docs")
  if (!dir.exists(docs)) {
    message(conf_bindings_absent)
    return(invisible(FALSE))
  }
  spec <- readLines(file.path(docs, "sitemap-spec.md"), encoding = "UTF-8")
  refs <- readLines(file.path(docs, "references.md"), encoding = "UTF-8")
  headings <- c("### 12.2 ", "**(b) sitemap index", "### 12.3 ")
  found <- vapply(headings, function(h) any(startsWith(spec, h)), logical(1))
  urls <- unique(m$evidence[!is.na(m$evidence)])
  cited <- vapply(
    urls,
    function(u) any(grepl(u, refs, fixed = TRUE)),
    logical(1)
  )
  problems <- c(
    sprintf("spec heading missing: %s", headings[!found]),
    sprintf("evidence URL not in references.md: %s", urls[!cited])
  )
  expect_identical(problems, character(0))
  invisible(TRUE)
}

# A stand-in source tree whose docs/ holds just the cited headings and URLs,
# so both branches run in a built package too. `spec_lines` overrides the
# spec headings.
local_docs_tree <- function(
  m,
  spec_lines = c(
    "### 12.2 Scope",
    "**(b) sitemap index -> child**",
    "### 12.3 Formats"
  ),
  env = parent.frame()
) {
  root <- withr::local_tempdir(.local_envir = env)
  dir.create(file.path(root, "docs"))
  writeLines(spec_lines, file.path(root, "docs", "sitemap-spec.md"))
  urls <- unique(m$evidence[!is.na(m$evidence)])
  writeLines(urls, file.path(root, "docs", "references.md"))
  root
}

test_that("every row binds to a live spec section, evidence and revision", {
  m <- rbind(format_matrix(), scope_matrix())
  expect_true(all(m$provenance %in% conf_provenance_tags))
  expect_true(all(m$spec_section %in% c("12.2b", "12.3")))
  # Only a sitemapr product decision may lack an external source.
  expect_identical(
    is.na(m$evidence),
    m$provenance == "application_choice"
  )
  # The revision each row was checked against is the one the package
  # publishes today; a silent ruleset change turns this red.
  expect_identical(
    ruleset_revisions(),
    by_ruleset(conf_revision, conf_revision, conf_revision, conf_revision)
  )
  expect_identical(unname(m$revision), rep(conf_revision, nrow(m)))

  # The cited sections and URLs must still exist in the source tree's docs/.
  # Under R CMD check docs/ is absent and this emits conf_bindings_absent.
  expect_doc_bindings(m)
})

test_that("an absent docs/ says the bindings went unchecked", {
  m <- rbind(format_matrix(), scope_matrix())
  root <- withr::local_tempdir()
  expect_message(
    checked <- expect_doc_bindings(m, root),
    conf_bindings_absent,
    fixed = TRUE
  )
  expect_false(checked)
})

test_that("a present docs/ checks every cited heading and URL", {
  m <- rbind(format_matrix(), scope_matrix())
  expect_true(expect_doc_bindings(m, local_docs_tree(m)))
  broken <- local_docs_tree(
    m,
    c("### 12.2 Scope", "**(b) sitemap index -> child**", "### 12.9 Formats")
  )
  expect_failure(expect_doc_bindings(m, broken))
  uncited <- local_docs_tree(m)
  writeLines("none", file.path(uncited, "docs", "references.md"))
  expect_failure(expect_doc_bindings(m, uncited))
})

# ---- A wrong profile mapping must fail ---------------------------------------

test_that("swapping two engines' format support fails the format matrix", {
  real <- engine_format_support
  swap <- c(google = "yandex", yandex = "google")
  local_mocked_bindings(
    engine_format_support = function(variant, ruleset) {
      if (!is.null(ruleset) && ruleset$ruleset %in% names(swap)) {
        ruleset$ruleset <- swap[[ruleset$ruleset]]
      }
      real(variant, ruleset)
    }
  )
  expect_failure(expect_conformance(format_matrix()))
})

test_that("treating google like bing fails the index-child scope matrix", {
  real <- index_child_out_of_scope
  local_mocked_bindings(
    index_child_out_of_scope = function(index_url, child_locs, ruleset) {
      if (identical(ruleset$ruleset, "google")) {
        ruleset$ruleset <- "bing"
      }
      real(index_url, child_locs, ruleset)
    }
  )
  expect_failure(expect_conformance(scope_matrix()))
})
