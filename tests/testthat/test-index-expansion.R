# httr2 serves the mocked responses (Suggests).
skip_if_not_installed("httr2")

test_that("index_limits() returns the documented defaults with correct types", {
  withr::local_options(list(
    sitemapr.max_index_depth = NULL,
    sitemapr.max_index_children = NULL
  ))

  lim <- index_limits()

  expect_identical(lim$max_depth, 3L)
  expect_identical(lim$max_children, 50000L)

  expect_type(lim$max_depth, "integer")
  expect_type(lim$max_children, "integer")
})

test_that("index_limits() arguments override the defaults", {
  withr::local_options(list(
    sitemapr.max_index_depth = NULL,
    sitemapr.max_index_children = NULL
  ))

  lim <- index_limits(max_depth = 1L, max_children = 2L)

  expect_identical(lim$max_depth, 1L)
  expect_identical(lim$max_children, 2L)
})

test_that("index_limits() falls back to sitemapr.* options", {
  withr::local_options(list(
    sitemapr.max_index_depth = 5L,
    sitemapr.max_index_children = 9L
  ))

  lim <- index_limits()

  expect_identical(lim$max_depth, 5L)
  expect_identical(lim$max_children, 9L)
})

test_that("index_loc_key() canonicalizes for cycle detection and dedup", {
  # Default port collapses to no port (identity-equivalent).
  expect_identical(
    index_loc_key("https://example.com:443/sitemap.xml"),
    index_loc_key("https://example.com/sitemap.xml")
  )
  # Query is significant (a paginated index child is a distinct resource).
  expect_false(identical(
    index_loc_key("https://example.com/sitemap.xml?page=1"),
    index_loc_key("https://example.com/sitemap.xml?page=2")
  ))
})

# ---- Recursive expansion engine ---------------------------------------------
#
# All fetches go through httr2's native mocking, so the real network is never
# hit (CRAN-safe). The dispatcher serves a URL -> XML-body map and records every
# requested URL so "fetched exactly once" can be asserted.

urlset_xml <- function(...) {
  locs <- c(...)
  entries <- paste0("  <url><loc>", locs, "</loc></url>", collapse = "\n")
  paste0(
    "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n",
    "<urlset xmlns=\"http://www.sitemaps.org/schemas/sitemap/0.9\">\n",
    entries,
    "\n</urlset>\n"
  )
}

index_xml <- function(...) {
  locs <- c(...)
  entries <- paste0(
    "  <sitemap><loc>",
    locs,
    "</loc></sitemap>",
    collapse = "\n"
  )
  paste0(
    "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n",
    "<sitemapindex xmlns=\"http://www.sitemaps.org/schemas/sitemap/0.9\">\n",
    entries,
    "\n</sitemapindex>\n"
  )
}

# Install a mock that serves `map` (URL -> XML string) and tracks fetched URLs.
# Returns the tracker environment; a URL absent from the map 404s.
local_index_server <- function(map, env = parent.frame()) {
  tracker <- new.env(parent = emptyenv())
  tracker$urls <- character(0)
  httr2::local_mocked_responses(
    function(req) {
      u <- req$url
      tracker$urls <- c(tracker$urls, u)
      body <- map[[u]]
      if (is.null(body)) {
        return(httr2::response(status_code = 404, url = u))
      }
      httr2::response(
        status_code = 200,
        url = u,
        headers = list("Content-Type" = "application/xml; charset=UTF-8"),
        body = charToRaw(body)
      )
    },
    env = env
  )
  tracker
}

# Parse a root index body to its child table, then expand it from depth 0.
expand_root <- function(root_url, root_body, ...) {
  children <- parse_sitemap_xml(charToRaw(root_body))$children
  expand_index(root_url, children, ...)
}

test_that("a two-child index expands both children with depth-1 provenance", {
  root <- "https://example.com/sitemap.xml"
  map <- list(
    "https://example.com/child-1.xml" = urlset_xml("https://example.com/a"),
    "https://example.com/child-2.xml" = urlset_xml("https://example.com/b")
  )
  local_index_server(map)

  res <- expand_root(root, index_xml(names(map)[[1]], names(map)[[2]]))

  expect_setequal(
    res$rows$loc,
    c("https://example.com/a", "https://example.com/b")
  )
  expect_identical(nrow(res$tree), 2L)
  expect_true(all(res$tree$depth == 1L))
  expect_true(all(res$tree$parent_sitemap == root))
  expect_true(all(res$tree$provenance == "child-of-index"))
  expect_true(all(res$tree$status == "accepted"))
  expect_identical(nrow(res$problems), 0L)
})

test_that("a throttle state paces index children on a shared host bucket", {
  # A virtual clock: records slept-for delays and advances, so the suite paces
  # the traversal deterministically without any real wall-clock sleep.
  cl <- new.env(parent = emptyenv())
  cl$t <- 1000
  cl$slept <- numeric(0)
  cl$now <- function() cl$t
  cl$sleep <- function(seconds) {
    cl$slept <- c(cl$slept, seconds)
    cl$t <- cl$t + seconds
  }

  root <- "https://example.com/sitemap.xml"
  map <- list(
    "https://example.com/child-1.xml" = urlset_xml("https://example.com/a"),
    "https://example.com/child-2.xml" = urlset_xml("https://example.com/b"),
    "https://example.com/child-3.xml" = urlset_xml("https://example.com/c")
  )
  local_index_server(map)

  state <- throttle_state_new(
    request_throttle(min_interval = 5),
    now = cl$now,
    sleep = cl$sleep
  )
  expand_root(
    root,
    index_xml(names(map)[[1]], names(map)[[2]], names(map)[[3]]),
    throttle_state = state
  )

  # All three children share the one example.com bucket: the first fetch is
  # free, each of the next two waits a full interval on the shared bucket.
  expect_identical(cl$slept, c(5, 5))
})

test_that("a duplicate child URL is fetched and expanded exactly once", {
  root <- "https://example.com/sitemap.xml"
  child <- "https://example.com/child.xml"
  map <- list()
  map[[child]] <- urlset_xml("https://example.com/a")
  tracker <- local_index_server(map)

  res <- expand_root(root, index_xml(child, child))

  expect_identical(sum(tracker$urls == child), 1L)
  expect_identical(nrow(res$tree), 1L)
  expect_identical(nrow(res$rows), 1L)
})

test_that("a blank loc cannot hide a relative child in the same index", {
  root <- "https://example.com/index.xml"
  tracker <- local_index_server(list())
  res <- expand_root(root, index_xml(" ", "/rel.xml", "/rel.xml"))

  expect_identical(res$tree$sitemap_url, c(NA_character_, "/rel.xml"))
  expect_identical(res$problems$subject_ref, c(NA_character_, "/rel.xml"))
  expect_identical(res$problems$category, c("fetch", "fetch"))
  expect_length(tracker$urls, 0L)
})

test_that("hostless children in nested indexes do not form cycles", {
  root <- "https://example.com/index.xml"
  nested <- "https://example.com/nested.xml"
  leaf <- "https://example.com/ok.xml"
  map <- list()
  map[[root]] <- index_xml("/rel.xml", nested)
  map[[nested]] <- index_xml("/rel2.xml", "/rel.xml", leaf)
  map[[leaf]] <- urlset_xml("https://example.com/a")
  tracker <- local_index_server(map)

  res <- expand_root(root, map[[root]])
  rejected <- res$tree[res$tree$status == "rejected", ]
  expect_identical(rejected$sitemap_url, c("/rel.xml", "/rel2.xml", "/rel.xml"))
  expect_identical(rejected$parent_sitemap, c(root, nested, nested))
  expect_identical(rejected$reason, rep("unfetchable", 3L))
  expect_identical(res$rows$loc, "https://example.com/a")
  expect_identical(tracker$urls, c(nested, leaf))

  findings <- suppressWarnings(validate_sitemap(root))
  expect_false("INDEX_CYCLE_DETECTED" %in% findings$code)
  expect_true("PROTOCOL_URL_NOT_ABSOLUTE" %in% findings$code)
})

test_that("a self-referential index is detected and not followed", {
  root <- "https://example.com/sitemap.xml"
  tracker <- local_index_server(list()) # root never re-fetched

  res <- expand_root(root, index_xml(root))

  expect_false(root %in% tracker$urls)
  expect_true(any(
    res$problems$category == "index-expansion" &
      grepl("cycle", res$problems$message, fixed = TRUE)
  ))
  expect_true(any(res$tree$reason == "cycle"))
})

test_that("an A -> B -> A cross-index cycle terminates without recursion", {
  a <- "https://example.com/a.xml"
  b <- "https://example.com/b.xml"
  map <- list()
  map[[b]] <- index_xml(a) # B points back at A
  tracker <- local_index_server(map)

  res <- expand_root(a, index_xml(b))

  # B is fetched once; the loop back to A is caught, A is never fetched.
  expect_identical(sum(tracker$urls == b), 1L)
  expect_false(a %in% tracker$urls)
  expect_true(any(grepl("cycle", res$problems$message, fixed = TRUE)))
})

test_that("the recursion depth limit is enforced; deeper nodes unfetched", {
  root <- "https://example.com/root.xml"
  lvl1 <- "https://example.com/lvl1.xml" # depth 1 (accepted, nested)
  lvl2 <- "https://example.com/lvl2.xml" # depth 2 -> exceeds max_depth 1
  map <- list()
  map[[lvl1]] <- index_xml(lvl2)
  map[[lvl2]] <- urlset_xml("https://example.com/deep")
  tracker <- local_index_server(map)

  res <- expand_root(
    root,
    index_xml(lvl1),
    limits = index_limits(max_depth = 1L)
  )

  expect_true(lvl1 %in% tracker$urls)
  expect_false(lvl2 %in% tracker$urls)
  expect_true(any(grepl("depth limit", res$problems$message, fixed = TRUE)))
  expect_true(any(res$tree$reason == "depth-exceeded"))
})

test_that("the per-index child-count cap truncates and records one event", {
  root <- "https://example.com/sitemap.xml"
  c1 <- "https://example.com/c1.xml"
  c2 <- "https://example.com/c2.xml"
  c3 <- "https://example.com/c3.xml"
  map <- list()
  map[[c1]] <- urlset_xml("https://example.com/1")
  map[[c2]] <- urlset_xml("https://example.com/2")
  map[[c3]] <- urlset_xml("https://example.com/3")
  tracker <- local_index_server(map)

  res <- expand_root(
    root,
    index_xml(c1, c2, c3),
    limits = index_limits(max_children = 2L)
  )

  expect_length(tracker$urls, 2L)
  expect_true(any(grepl("cap", res$problems$message, fixed = TRUE)))
})

test_that("a child the SSRF guard blocks is recorded as blocked", {
  # fetch_source aborts (sitemapr_ssrf_blocked) before any network call when a
  # child resolves to a blocked address; expansion catches it, records a fetch
  # problem, and marks the tree node rejected/blocked rather than crashing: a
  # refusal, not an unfetchable or invalid child (ADR-013 §3).
  root <- "https://example.com/sitemap.xml"
  blocked <- "http://127.0.0.1/child.xml"
  local_index_server(list()) # child never reaches the network

  res <- expand_root(root, index_xml(blocked))

  expect_identical(nrow(res$tree), 1L)
  expect_identical(res$tree$status, "rejected")
  expect_identical(res$tree$reason, "blocked")
  expect_true(any(
    res$problems$category == "fetch" &
      grepl("refused by the fetch policy", res$problems$message, fixed = TRUE)
  ))
  expect_identical(nrow(res$rows), 0L)
})

test_that("an index with no children yields an empty tree", {
  # A childless <sitemapindex> (built inline; index_xml() with no args would
  # instead emit a single empty-<loc> child). With nothing to iterate, the
  # accumulator stays empty and the engine returns the empty-tree template.
  root <- "https://example.com/sitemap.xml"
  empty_index <- paste0(
    "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n",
    "<sitemapindex xmlns=\"http://www.sitemaps.org/schemas/sitemap/0.9\">\n",
    "</sitemapindex>\n"
  )
  local_index_server(list())

  res <- expand_root(root, empty_index)

  expect_identical(nrow(res$tree), 0L)
  expect_identical(colnames(res$tree), colnames(empty_sitemap_tree()))
  expect_identical(nrow(res$rows), 0L)
})

test_that("index_limits() defaults to finite aggregate budgets", {
  withr::local_options(list(
    sitemapr.max_total_sitemaps = NULL,
    sitemapr.max_total_urls = NULL
  ))

  lim <- index_limits()

  expect_identical(lim$max_total_sitemaps, 50000)
  expect_identical(lim$max_total_urls, 25e6)
  # Kept double so a caller can still opt back out with Inf.
  expect_type(lim$max_total_sitemaps, "double")
  expect_type(lim$max_total_urls, "double")
})

test_that("index_limits() still accepts Inf to opt out of the budgets", {
  withr::local_options(list(
    sitemapr.max_total_sitemaps = NULL,
    sitemapr.max_total_urls = NULL
  ))

  lim <- index_limits(max_total_sitemaps = Inf, max_total_urls = Inf)

  expect_identical(lim$max_total_sitemaps, Inf)
  expect_identical(lim$max_total_urls, Inf)
})

test_that("max_total_sitemaps stops at the exact total with a partial result", {
  root <- "https://example.com/sitemap.xml"
  c1 <- "https://example.com/c1.xml"
  c2 <- "https://example.com/c2.xml"
  c3 <- "https://example.com/c3.xml"
  map <- list()
  map[[c1]] <- urlset_xml("https://example.com/1")
  map[[c2]] <- urlset_xml("https://example.com/2")
  map[[c3]] <- urlset_xml("https://example.com/3")
  tracker <- local_index_server(map)

  res <- expand_root(
    root,
    index_xml(c1, c2, c3),
    limits = index_limits(max_total_sitemaps = 2)
  )

  # Exactly two child sitemaps fetched; the third is never requested.
  expect_length(tracker$urls, 2L)
  expect_false(c3 %in% tracker$urls)
  # Partial result is internally consistent: sources, tree, and rows all align.
  expect_identical(nrow(res$sources), 2L)
  expect_identical(nrow(res$tree), 2L)
  expect_true(all(res$tree$status == "accepted"))
  expect_setequal(
    res$rows$loc,
    c("https://example.com/1", "https://example.com/2")
  )
  # The partial-result problem is exposed for later finding mapping.
  expect_true(any(
    res$problems$category == "index-expansion" &
      grepl("Aggregate sitemap budget", res$problems$message, fixed = TRUE)
  ))
})

test_that("max_total_urls stops at the exact total, leaving rows consistent", {
  root <- "https://example.com/sitemap.xml"
  c1 <- "https://example.com/c1.xml"
  c2 <- "https://example.com/c2.xml"
  c3 <- "https://example.com/c3.xml"
  map <- list()
  map[[c1]] <- urlset_xml("https://example.com/1", "https://example.com/2")
  map[[c2]] <- urlset_xml("https://example.com/3", "https://example.com/4")
  map[[c3]] <- urlset_xml("https://example.com/5", "https://example.com/6")
  local_index_server(map)

  res <- expand_root(
    root,
    index_xml(c1, c2, c3),
    limits = index_limits(max_total_urls = 2)
  )

  # The first leaf fills the budget exactly; no partial leaf is ever emitted.
  expect_identical(nrow(res$rows), 2L)
  expect_setequal(
    res$rows$loc,
    c("https://example.com/1", "https://example.com/2")
  )
  # The over-budget leaf is recorded as rejected, not silently dropped.
  expect_true(any(
    res$tree$status == "rejected" & res$tree$reason == "url-budget"
  ))
  expect_true(any(
    res$problems$category == "index-expansion" &
      grepl("Aggregate URL budget", res$problems$message, fixed = TRUE)
  ))
})

test_that("default aggregate budgets expand every child unchanged", {
  root <- "https://example.com/sitemap.xml"
  c1 <- "https://example.com/c1.xml"
  c2 <- "https://example.com/c2.xml"
  map <- list()
  map[[c1]] <- urlset_xml("https://example.com/1")
  map[[c2]] <- urlset_xml("https://example.com/2")
  local_index_server(map)

  res <- expand_root(root, index_xml(c1, c2))

  expect_identical(nrow(res$rows), 2L)
  expect_identical(nrow(res$tree), 2L)
  expect_false(any(grepl("budget", res$problems$message, fixed = TRUE)))
})

test_that("a nested sitemapindex warns but is still expanded", {
  root <- "https://example.com/root.xml"
  nested <- "https://example.com/nested.xml"
  leaf <- "https://example.com/leaf.xml"
  map <- list()
  map[[nested]] <- index_xml(leaf)
  map[[leaf]] <- urlset_xml("https://example.com/deep")
  local_index_server(map)

  res <- expand_root(root, index_xml(nested))

  expect_true(any(
    res$problems$category == "index-expansion" &
      grepl("[Nn]ested", res$problems$message)
  ))
  expect_true("https://example.com/deep" %in% res$rows$loc)
})

# ---- Chunked row sink (SITE-lzynozgl) ---------------------------------------
#
# A caller-supplied sink consumes each completed leaf as it lands, so the
# combined tibble is never materialized. The default (NULL) sink retains rows in
# the accumulator exactly as before; these tests pin both behaviors.

test_that("a caller row sink streams each leaf once, retaining no rows", {
  root <- "https://example.com/sitemap.xml"
  c1 <- "https://example.com/child-1.xml"
  c2 <- "https://example.com/child-2.xml"
  map <- list()
  map[[c1]] <- urlset_xml("https://example.com/a", "https://example.com/b")
  map[[c2]] <- urlset_xml("https://example.com/c")
  local_index_server(map)

  seen <- new.env(parent = emptyenv())
  seen$rows <- list()
  seen$srcs <- character(0)
  sink <- function(rows, source, ...) {
    seen$rows[[length(seen$rows) + 1L]] <- rows
    seen$srcs <- c(seen$srcs, as.character(source$final_url))
  }

  res <- expand_root(root, index_xml(c1, c2), sink = sink)

  # The sink saw each completed leaf exactly once, with its source provenance.
  expect_length(seen$rows, 2L)
  expect_setequal(seen$srcs, c(c1, c2))
  # The combined result retains NO rows (bounded retention), yet the tree and
  # per-source metadata are still recorded.
  expect_identical(nrow(res$rows), 0L)
  expect_identical(nrow(res$tree), 2L)
  expect_identical(nrow(res$sources), 2L)

  # The streamed rows are exactly what the default in-memory sink collects.
  streamed <- do.call(rbind, seen$rows)
  default <- expand_root(root, index_xml(c1, c2))$rows
  expect_identical(nrow(streamed), nrow(default))
  expect_setequal(streamed$loc, default$loc)
})

test_that("stream_emit_leaf wraps a callback error with leaf context", {
  src <- tibble::tibble(final_url = "https://example.com/leaf.xml")
  cb <- function(rows, source) stop("kaboom")

  expect_error(
    stream_emit_leaf(cb, data.frame(), src),
    class = "sitemapr_stream_callback_error"
  )

  cnd <- rlang::catch_cnd(stream_emit_leaf(cb, data.frame(), src))
  expect_identical(cnd$leaf, "https://example.com/leaf.xml")
  expect_identical(conditionMessage(cnd$parent), "kaboom")
})

# --- (b) index-child scope (§12.2b) ---
#
# The (b) index-child scope axis (§12.2b) is a SEPARATE scope relation from the
# (a) page-scope axis. Pure evaluators, tested directly (no network): baseline /
# bing / yandex require the child on the same site as the index; google adds the
# same-or-lower-directory dimension. Emitted only under an engine overlay.

idx_deep <- "https://example.com/deep/sitemap-index.xml"
idx_base <- "https://example.com/deep/sitemap-index.xml"

test_that("index_child_out_of_scope flags a cross-site child (google)", {
  google_spec <- findings_ruleset_spec("google", ruleset_context())
  oos <- index_child_out_of_scope(
    idx_deep,
    c("https://example.com/deep/child.xml", "https://other.com/child.xml"),
    google_spec
  )
  # Same-site, same-directory child is in scope; cross-site child is not.
  expect_identical(oos, c(FALSE, TRUE))
})

test_that("google waives the same site for a cross-site submission only", {
  # "The referenced sitemaps must be hosted on the same site as your sitemap
  # index file. This requirement is waived if you set up cross-site submission."
  children <- c(
    "https://other.com/deep/child.xml",
    "https://other.com/child.xml",
    "https://third.com/deep/child.xml",
    "https://example.com/child.xml"
  )
  oos <- function(engine, context) {
    spec <- findings_ruleset_spec(engine, context)
    index_child_out_of_scope(idx_deep, children, spec)
  }
  covers <- gsc_submission("https://other.com/")
  # The waiver holds for the property's site, and not for the directory.
  expect_identical(oos("google", covers), c(FALSE, TRUE, TRUE, TRUE))
  # A property that covers the index alone waives nothing.
  own <- gsc_submission("https://example.com/")
  expect_identical(oos("google", own), rep(TRUE, 4L))
  # Being in the property set is no submission.
  unsent <- ruleset_context(
    property_scope = "https://other.com/",
    authority_evidence = "verified_property_set"
  )
  expect_identical(oos("google", unsent), rep(TRUE, 4L))
  # A robots.txt is the other route that Google documents.
  expect_identical(
    oos("google", robots_cross_submission()),
    c(FALSE, TRUE, FALSE, TRUE)
  )
  for (engine in c("bing", "yandex")) {
    expect_identical(oos(engine, covers), c(TRUE, TRUE, TRUE, FALSE))
  }

  out <- index_child_scope_findings(
    idx_deep,
    children,
    idx_base,
    findings_ruleset_spec("google", covers)
  )
  # The message names only what the child fails.
  expect_identical(
    grepl("(same-or-lower directory;", out$message, fixed = TRUE),
    c(TRUE, FALSE, FALSE)
  )
})

test_that("only google adds the same-or-lower-directory dimension", {
  google_spec <- findings_ruleset_spec("google", ruleset_context())
  yandex_spec <- findings_ruleset_spec("yandex", ruleset_context())
  bing_spec <- findings_ruleset_spec("bing", ruleset_context())
  # Same-site child ABOVE the index directory (index at /deep/).
  above <- "https://example.com/child.xml"
  expect_true(index_child_out_of_scope(idx_deep, above, google_spec))
  expect_false(index_child_out_of_scope(idx_deep, above, yandex_spec))
  expect_false(index_child_out_of_scope(idx_deep, above, bing_spec))
})

test_that("index_child_scope_findings is dormant on the baseline path", {
  out <- index_child_scope_findings(
    idx_deep,
    "https://other.com/child.xml",
    idx_base,
    NULL
  )
  expect_identical(nrow(out), 0L)
})

test_that("index_child_scope_findings emits one row per out-of-scope child", {
  google_spec <- findings_ruleset_spec("google", ruleset_context())
  out <- index_child_scope_findings(
    idx_deep,
    "https://other.com/child.xml",
    idx_base,
    google_spec
  )
  expect_identical(nrow(out), 1L)
  expect_identical(out$code, "INDEX_CHILD_OUT_OF_SCOPE")
  expect_identical(out$severity, "warning")
  expect_true(grepl("#index-child:", out$subject_ref, fixed = TRUE))
})

test_that("bing inherits the same-site rule (cross-site child out of scope)", {
  bing_spec <- findings_ruleset_spec("bing", ruleset_context())
  expect_true(
    index_child_out_of_scope(idx_deep, "https://other.com/child.xml", bing_spec)
  )
})

test_that("an in-scope child under an engine overlay emits nothing", {
  # The overlay is active and the children are real, but none is out of scope:
  # distinct from the baseline dormancy above, which never evaluates scope.
  google_spec <- findings_ruleset_spec("google", ruleset_context())
  out <- index_child_scope_findings(
    idx_deep,
    c(
      "https://example.com/deep/child-1.xml",
      "https://example.com/deep/lower/child-2.xml"
    ),
    idx_base,
    google_spec
  )
  expect_identical(nrow(out), 0L)
})

# ---- Child-failure and scheduler guards --------------------------------------
#
# The defensive arms of the traversal: a child that fetches but does not parse,
# and the pre-fetch scheduler's depth / budget / already-visited gates. The
# scheduler helpers take the accumulator directly, so they are driven with a
# minimal stand-in rather than through a full expansion.

test_that("a child that fetches but does not parse is rejected, not fatal", {
  root <- "https://example.com/sitemap.xml"
  broken <- "https://example.com/broken.xml"
  # A urlset whose closing tag is missing: it sniffs as a urlset, then fails to
  # parse — the shape that reaches the not-well-formed child path.
  truncated <- paste0(
    "<urlset xmlns=\"http://www.sitemaps.org/schemas/sitemap/0.9\">",
    "<url><loc>https://example.com/a</loc></url>"
  )
  local_index_server(stats::setNames(list(truncated), broken))

  res <- expand_root(root, index_xml(broken))

  expect_identical(res$problems$category, "classification")
  expect_match(
    res$problems$message,
    "could not be parsed as XML: ",
    fixed = TRUE
  )
  expect_identical(res$tree$reason, "unparseable")
  expect_identical(res$tree$status, "rejected")
  # The traversal completes and simply contributes no rows.
  expect_identical(nrow(res$rows), 0L)
})

test_that("a child that fails to parse is one outcome, with its cause", {
  root <- "https://example.com/sitemap.xml"
  map <- list(
    "https://example.com/page.xml" = "<html><body>gone</body></html>",
    "https://example.com/root.xml" = "<foo/>",
    "https://example.com/empty.xml" = ""
  )
  local_index_server(map)

  res <- expand_root(root, do.call(index_xml, as.list(names(map))))

  expect_identical(res$problems$category, rep("classification", 3L))
  # One outcome per child, with what its finding needs: nothing, the root name,
  # the XML parser's message.
  outcomes <- res$outcomes
  expect_identical(
    outcome_field(outcomes, "kind"),
    c("html-page", "unsupported-root", "other-format")
  )
  expect_identical(outcome_field(outcomes, "listed"), names(map))
  expect_identical(outcome_field(outcomes, "final"), names(map))
  expect_null(outcomes[[1L]]$detail$cause)
  expect_identical(outcomes[[2L]]$detail$cause, "foo")
  empty_detail <- tryCatch(
    read_sitemap_xml(raw(0L)),
    sitemapr_xml_parse_error = xml_parse_detail
  )
  expect_identical(outcomes[[3L]]$detail$cause, empty_detail)
  # The problem keeps the generic wording; only a not-well-formed body is
  # worded with the parser's message.
  expect_match(
    res$problems$message,
    "could not be parsed; skipped.",
    fixed = TRUE
  )
})

# A stand-in accumulator carrying only the fields the pre-fetch scheduler reads.
ix_prefetch_acc <- function(visited = character(0), total = 0L) {
  acc <- new.env(parent = emptyenv())
  acc$visited <- new.env(parent = emptyenv())
  visit(visited, acc)
  acc$total_sitemaps <- total
  acc$max_active <- 1L
  acc$fetch_cache <- new.env(parent = emptyenv())
  acc$throttle_state <- NULL
  acc
}

test_that("an empty batch fetches nothing", {
  acc <- ix_prefetch_acc()
  expect_null(fetch_batch_into_cache(
    character(0),
    2L,
    "ua",
    fetch_limits(),
    request_policy(),
    acc
  ))
  expect_length(ls(acc$fetch_cache), 0L)
})

test_that("children past the depth limit are never dispatched", {
  acc <- ix_prefetch_acc()
  prefetch_index_children(
    "https://example.com/c1.xml",
    "k1",
    9L,
    "ua",
    index_limits(max_depth = 1L),
    fetch_limits(),
    request_policy(),
    acc
  )
  expect_length(ls(acc$fetch_cache), 0L)
})

test_that("an already-visited child is skipped by the scheduler", {
  acc <- ix_prefetch_acc(visited = "k1")
  prefetch_index_children(
    "https://example.com/c1.xml",
    "k1",
    1L,
    "ua",
    index_limits(),
    fetch_limits(),
    request_policy(),
    acc
  )
  expect_length(ls(acc$fetch_cache), 0L)
})

test_that("dispatch stops at the remaining sitemap-count budget", {
  local_index_server(list(
    "https://example.com/c1.xml" = urlset_xml("https://example.com/a"),
    "https://example.com/c2.xml" = urlset_xml("https://example.com/b")
  ))
  # One slot left in the aggregate budget: reserve-before-dispatch (§3) warms
  # the first child only.
  acc <- ix_prefetch_acc(total = 4L)
  covered <- prefetch_index_children(
    c("https://example.com/c1.xml", "https://example.com/c2.xml"),
    c("k1", "k2"),
    1L,
    "ua",
    index_limits(max_total_sitemaps = 5L),
    fetch_limits(),
    request_policy(),
    acc
  )
  expect_identical(ls(acc$fetch_cache), "https://example.com/c1.xml")
  expect_identical(covered, 1L)
})

test_that("an Inf sitemap budget dispatches the whole batch", {
  # The budgets are finite by default (SITE-wlmodqza), so the opt-out path is
  # only reachable when a caller passes Inf: the slots that are left are then
  # infinite, and the whole batch fits in them.
  local_index_server(list(
    "https://example.com/c1.xml" = urlset_xml("https://example.com/a"),
    "https://example.com/c2.xml" = urlset_xml("https://example.com/b")
  ))
  acc <- ix_prefetch_acc(total = 4L)
  prefetch_index_children(
    c("https://example.com/c1.xml", "https://example.com/c2.xml"),
    c("k1", "k2"),
    1L,
    "ua",
    index_limits(max_total_sitemaps = Inf),
    fetch_limits(),
    request_policy(),
    acc
  )
  expect_setequal(
    ls(acc$fetch_cache),
    c("https://example.com/c1.xml", "https://example.com/c2.xml")
  )
})

test_that("a leaf reference with no fetch record reports NA", {
  # The callback-error message must still name something when the source row is
  # absent or shaped without a final_url.
  expect_identical(stream_leaf_ref(NULL), NA_character_)
  expect_identical(stream_leaf_ref(list(requested_url = "x")), NA_character_)
})

test_that("invalid ports cannot hide another child or a missing loc", {
  a <- "https://a.com:99999/a.xml"
  b <- "https://b.com:65536/b.xml"
  kept <- dedup_and_cap_children(
    c(a, b, NA_character_, a),
    "https://a.com/",
    1L,
    list(limits = list(max_children = 10L))
  )
  expect_identical(kept$locs, c(a, b, NA_character_))
})

# ---- Foreign-namespace locs (SITE-mhpogeou) ----------------------------------
#
# A loc outside the index root's namespace is not the entry's loc, so it is
# never fetched. These pin the mocked request log.

mh_foreign_loc <- function(url) {
  paste0('<x:loc xmlns:x="urn:other">', url, "</x:loc>")
}
mh_index_open <-
  '<sitemapindex xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">'
mh_index_body <- function(...) {
  paste0(mh_index_open, ..., "</sitemapindex>")
}
mh_root <- "https://ex.com/index.xml"
mh_nested <- "https://ex.com/nested.xml"
mh_ok <- "https://ex.com/ok.xml"
mh_f <- "https://ex.com/f.xml"
mh_r <- "https://ex.com/r.xml"
mh_map <- function(root_body, nested_body = NULL) {
  list(
    "https://ex.com/index.xml" = root_body,
    "https://ex.com/nested.xml" = nested_body,
    "https://ex.com/ok.xml" = urlset_xml("https://ex.com/a"),
    "https://ex.com/f.xml" = urlset_xml("https://ex.com/f"),
    "https://ex.com/r.xml" = urlset_xml("https://ex.com/r")
  )
}

test_that("an index entry's foreign loc, before or after, is never fetched", {
  core_loc <- paste0("<loc>", mh_r, "</loc>")
  for (entry in c(
    paste0(mh_foreign_loc(mh_f), core_loc),
    paste0(core_loc, mh_foreign_loc(mh_f))
  )) {
    body <- mh_index_body("<sitemap>", entry, "</sitemap>")
    tracker <- local_index_server(mh_map(body))
    res <- expand_root(mh_root, body)
    expect_identical(tracker$urls, mh_r)
    expect_identical(res$rows$loc, "https://ex.com/r")
    rec <- suppressWarnings(read_sitemap(mh_root))
    expect_identical(tracker$urls, c(mh_r, mh_root, mh_r))
    expect_identical(rec$loc, "https://ex.com/r")
  }
})

test_that("a foreign-only index entry is a missing loc, never fetched", {
  body <- mh_index_body(
    "<sitemap><loc>",
    mh_ok,
    "</loc></sitemap><sitemap>",
    mh_foreign_loc(mh_f),
    "</sitemap>"
  )
  tracker <- local_index_server(mh_map(body))
  res <- expand_root(mh_root, body)
  expect_identical(tracker$urls, mh_ok)
  expect_identical(nrow(res$problems), 1L)
  expect_match(res$problems$message, "empty or missing <loc>", fixed = TRUE)
  rec <- suppressWarnings(read_sitemap(mh_root))
  expect_identical(tracker$urls, c(mh_ok, mh_root, mh_ok))
  expect_identical(rec$loc, "https://ex.com/a")
  # urn:other stops the XSD check at the namespace, so the root's findings are
  # that warning alone: the foreign loc is neither fetched nor a subject.
  for (f in list(
    suppressWarnings(validate_sitemap(mh_root)),
    audit_findings(suppressWarnings(audit_sitemap(mh_root)))
  )) {
    expect_true("SCHEMA_UNKNOWN_NAMESPACE" %in% f$code)
    expect_false(any(grepl(mh_f, f$subject_ref, fixed = TRUE)))
  }
  expect_false(mh_f %in% tracker$urls)
})


# A nested index with a good entry and an entry whose only loc is foreign:
# in urn:other (where the XSD check stops at the namespace), in the image
# namespace, or reset to no namespace (where the XSD check runs).
mh_nested_body <- function(foreign_loc = mh_foreign_loc(mh_f)) {
  mh_index_body(
    "<sitemap><loc>",
    mh_ok,
    "</loc></sitemap><sitemap>",
    foreign_loc,
    "</sitemap>"
  )
}
mh_nested_map <- function(foreign_loc) {
  mh_map(
    mh_index_body("<sitemap><loc>", mh_nested, "</loc></sitemap>"),
    mh_nested_body(foreign_loc)
  )
}

test_that("a foreign-only entry is stripped with the no-loc entries", {
  # Matched as parse_sitemapindex() matches it: an entry with no core loc.
  docs <- index_missing_loc_docs(
    decode_document(charToRaw(mh_nested_body()), NA)
  )
  expect_length(xml2::xml_children(xml2::xml_root(docs$full)), 2L)
  expect_length(xml2::xml_children(xml2::xml_root(docs$stripped)), 1L)
})

test_that("a nested foreign-only entry is as the nested index's XSD says", {
  for (foreign_loc in c(
    paste0(
      '<i:loc xmlns:i="http://www.google.com/schemas/sitemap-image/1.1">',
      mh_f,
      "</i:loc>"
    ),
    paste0('<loc xmlns="">', mh_f, "</loc>")
  )) {
    tracker <- local_index_server(mh_nested_map(foreign_loc))
    standalone <- suppressWarnings(validate_sitemap(mh_nested))
    expect_nested_checks(standalone, "nested")
    own <- nested_loc_rows(standalone)
    expect_identical(nrow(own), 1L)
    for (f in list(
      suppressWarnings(validate_sitemap(mh_root)),
      audit_findings(suppressWarnings(audit_sitemap(mh_root)))
    )) {
      expect_nested_checks(f, "root")
      expect_identical(nested_loc_rows(f), own)
      expect_false("FETCH_FAILED" %in% f$code)
    }
    expect_false(mh_f %in% tracker$urls)
  }
})

# The index_missing_loc_docs() entry match is the core one: a foreign
# <x:sitemap> wrapper is no entry, so it is never stripped as a no-loc entry.
test_that("a foreign sitemap wrapper is not stripped as a no-loc entry", {
  body <- mh_index_body(
    "<sitemap><loc>",
    mh_ok,
    "</loc></sitemap>",
    '<x:sitemap xmlns:x="urn:other">note</x:sitemap>',
    "<sitemap>",
    mh_foreign_loc(mh_f),
    "</sitemap>"
  )
  docs <- index_missing_loc_docs(decode_document(charToRaw(body), NA))
  kept <- xml2::xml_children(xml2::xml_root(docs$stripped))
  expect_identical(xml2::xml_name(kept), c("sitemap", "sitemap"))
  expect_identical(
    xml2::xml_text(kept),
    c(mh_ok, "note")
  )
})

# A 0.9 entry is core under a root outside 0.9: read, audited and fetched
# alongside the entries in the root's own namespace.
mh_ns <- "http://www.sitemaps.org/schemas/sitemap/0.9"

test_that("a 0.9 entry under a root outside 0.9 is read and audited", {
  r <- "https://ex.com/r"
  f <- "https://ex.com/f"
  cases <- list(
    list(
      body = paste0(
        '<urlset><url xmlns="',
        mh_ns,
        '"><loc>',
        r,
        "</loc></url></urlset>"
      ),
      locs = r
    ),
    list(
      body = paste0(
        '<urlset xmlns:sm="',
        mh_ns,
        '"><sm:url><sm:loc>',
        r,
        "</sm:loc></sm:url></urlset>"
      ),
      locs = r
    ),
    list(
      body = paste0(
        '<x:urlset xmlns:x="urn:other" xmlns="',
        mh_ns,
        '"><url><loc>',
        r,
        "</loc></url><x:url><x:loc>",
        f,
        "</x:loc></x:url></x:urlset>"
      ),
      locs = c(r, f)
    )
  )
  for (case in cases) {
    local_index_server(list("https://ex.com/index.xml" = case$body))
    rec <- suppressWarnings(read_sitemap(mh_root))
    expect_identical(rec$loc, case$locs)
    a <- suppressWarnings(audit_sitemap(mh_root))
    expect_identical(audit_urls(a)$loc, case$locs)
  }
})

test_that("a foreign index root fetches its own and its 0.9 entries", {
  body <- paste0(
    '<x:sitemapindex xmlns:x="urn:other"><x:sitemap><x:loc>',
    mh_f,
    '</x:loc></x:sitemap><sitemap xmlns="',
    mh_ns,
    '"><loc>',
    mh_r,
    "</loc></sitemap></x:sitemapindex>"
  )
  both <- c("https://ex.com/f", "https://ex.com/r")
  tracker <- local_index_server(mh_map(body))
  res <- expand_root(mh_root, body)
  expect_identical(tracker$urls, c(mh_f, mh_r))
  expect_identical(res$rows$loc, both)
  rec <- suppressWarnings(read_sitemap(mh_root))
  expect_identical(rec$loc, both)
})

test_that("an index of 50,000 sitemaps is read with a few parses", {
  seen <- new.env()
  seen$parses <- 0L
  parse <- parse_url_adapter
  local_mocked_bindings(parse_url_adapter = function(urls, ...) {
    seen$parses <- seen$parses + 1L
    parse(urls, ...)
  })
  locs <- sprintf("https://a.test/s%d.xml", seq_len(3000L))
  odd <- c(
    "https://a.test:443/s1.xml",
    "https://a.test/s1.xml#a",
    NA,
    "",
    " ",
    "/b",
    "/b",
    "https://a.test:9x/",
    "ftp://a.test/",
    "https://u:p@a.test/s1.xml",
    "https://u@a.test/s1.xml"
  )
  kept <- distinct_children(c(locs, odd))
  expect_identical(seen$parses, 1L)
  one <- vapply(c(locs[1L], odd), index_loc_key, "", USE.NAMES = FALSE)
  expect_identical(index_loc_key(c(locs[1L], odd)), one)
  expect_identical(kept$locs, c(locs, odd[c(3L, 6L, 8L:10L)]))
  expect_identical(index_loc_key(character()), character())
})

test_that("an index child with a wrong Content-Encoding says so (#143)", {
  child <- "https://example.com/child-1.xml"
  sender <- "https://cdn.example.com/bad.xml"
  root <- index_xml(child, "https://example.com/child-2.xml")
  httr2::local_mocked_responses(function(req) {
    if (identical(req$url, child)) {
      return(httr2::response(
        status_code = 302,
        url = child,
        headers = list(Location = sender)
      ))
    }
    if (identical(req$url, sender)) {
      return(fake_failure(
        "protocol-error",
        check = "content-coding",
        status = 200L
      ))
    }
    httr2::response(
      url = req$url,
      body = charToRaw(urlset_xml("https://example.com/b"))
    )
  })
  res <- expand_root("https://example.com/sitemap.xml", root)
  expect_identical(res$rows$loc, "https://example.com/b")
  expect_match(
    res$problems$message,
    paste(sender, "could not be read, as the answer (HTTP 200) cannot be"),
    fixed = TRUE
  )
  expect_match(res$problems$message, "Content-Encoding header", fixed = TRUE)
})
