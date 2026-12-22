base <- "https://example.com/sitemap.xml"
sm_url <- "https://example.com/sitemap.xml"

# Build rows whose faithful `lastmod` column holds the given raw strings.
rows_with_lastmod <- function(loc, lastmod) {
  sitemap_rows(loc = loc, lastmod = lastmod)
}

# An ASCII URL of exactly `bytes` bytes; R caps a variable name at 10,000.
oversize_url <- function(bytes) {
  paste0("https://example.org/", strrep("a", bytes - 20L))
}

# ---- index-entry lastmod (sitemap-spec 12.7) ---------------------------------

index_children <- function(loc, lastmod) {
  tibble::tibble(loc = loc, lastmod = lastmod)
}

test_that("an invalid index-entry lastmod produces LASTMOD_INVALID", {
  out <- validate_index_lastmod(
    index_children(
      c("https://example.com/a.xml", "https://example.com/b.xml"),
      c("2004-12-23T18:00:15+00:00", "not-a-date")
    ),
    base
  )
  expect_identical(nrow(out), 1L)
  expect_identical(out$code, "PROTOCOL_LASTMOD_INVALID")
  expect_identical(out$severity, "error")
  expect_identical(out$layer, "protocol")
  # Named by child AND by position: the ref says WHICH sitemap is wrong and
  # where it sits, so a repeated child is still addressable. The URL payload is
  # percent-encoded, which is what makes the ref parseable back apart.
  expect_identical(
    out$subject_ref,
    paste0(base, "#index-child:2:https%3A%2F%2Fexample.com%2Fb.xml")
  )
  expect_identical(out$evidence[[1L]]$excerpt, "not-a-date")
})

test_that("a date-only index-entry lastmod is strict-only info", {
  out <- validate_index_lastmod(
    index_children("https://example.com/a.xml", "2004-12-23"),
    base
  )
  expect_identical(out$code, "PROTOCOL_LASTMOD_DATE_ONLY")
  expect_identical(out$severity, "info")
  expect_true(out$is_strict_only)
})

test_that("index-entry lastmod messaging names the child sitemap file", {
  out <- validate_index_lastmod(
    index_children("https://example.com/a.xml", "not-a-date"),
    base
  )
  # Spec 12.7: an index <lastmod> dates the child FILE, not a page in it, so
  # the page-level wording must not be reused verbatim.
  expect_match(out$message, "^Child sitemap <lastmod>")
})

test_that("absent and valid index-entry lastmods produce nothing", {
  out <- validate_index_lastmod(
    index_children(
      c("https://example.com/a.xml", "https://example.com/b.xml"),
      c(NA_character_, "2004-12-23T18:00:15+00:00")
    ),
    base
  )
  expect_identical(nrow(out), 0L)
  expect_named(out, names(empty_protocol_findings()))
})

test_that("an index with no children produces nothing", {
  out <- validate_index_lastmod(
    index_children(character(0), character(0)),
    base
  )
  expect_identical(nrow(out), 0L)
})

test_that("index and urlset agree on the same lastmod values", {
  vals <- c("not-a-date", "2004-12-23", "2004-12-23T18:00:15+00:00")
  n <- seq_along(vals)
  idx <- validate_index_lastmod(
    index_children(sprintf("https://example.com/%d.xml", n), vals),
    base
  )
  url <- validate_protocol(
    rows_with_lastmod(sprintf("https://example.com/%d", seq_along(vals)), vals),
    sitemap_url = sm_url
  )
  url <- url[grepl("^PROTOCOL_LASTMOD_(INVALID|DATE_ONLY)$", url$code), ]
  expect_setequal(idx$code, url$code)
  expect_setequal(idx$severity, url$severity)
})

# ---- index-entry <loc> protocol rules (SITE-dcbsvpjf) ------------------------

# A sitemap index IS a sitemap document, so its child <loc> values carry the
# same protocol constraints as a urlset's. Before this, only the XSD's
# maxLength 2048 reached them; fragment/userinfo/escaping/scheme and duplicates
# were all silent.

test_that("an index child <loc> gets the per-loc protocol rules", {
  out <- validate_index_locs(
    index_children(
      c("https://example.com/a.xml", "https://example.com/b.xml#part"),
      c(NA_character_, NA_character_)
    ),
    base
  )
  expect_identical(nrow(out), 1L)
  expect_identical(out$code, "PROTOCOL_URL_FRAGMENT")
  expect_identical(out$layer, "protocol")
  # The child URL itself contains a `#`. Encoded as %23 it can no longer be
  # mistaken for the ref's own fragment delimiter — the defect the encoding rule
  # exists to fix.
  expect_identical(
    out$subject_ref,
    paste0(base, "#index-child:2:https%3A%2F%2Fexample.com%2Fb.xml%23part")
  )
})

test_that("a duplicate index child is reported, not silently deduped", {
  dup <- "https://example.com/d.xml"
  out <- validate_index_locs(
    index_children(c(dup, dup), c(NA_character_, NA_character_)),
    base
  )
  expect_identical(out$code, "PROTOCOL_DUPLICATE_LOC")
  expect_identical(out$severity, "warning")
  # The ordinal is what makes this addressable at all: both occurrences carry
  # the same child URL, so a URL-only ref could not say which one is the repeat.
  # This finding is about the SECOND occurrence.
  expect_identical(
    out$subject_ref,
    paste0(base, "#index-child:2:", ref_encode_payload(dup))
  )
})

test_that("index children that differ only canonically are EQUIVALENT", {
  out <- validate_index_locs(
    index_children(
      c("https://example.com/e.xml", "https://EXAMPLE.com/e.xml"),
      c(NA_character_, NA_character_)
    ),
    base
  )
  expect_identical(out$code, "PROTOCOL_URL_EQUIVALENT")
})

test_that("a clean index child produces nothing", {
  out <- validate_index_locs(
    index_children("https://example.com/a.xml", NA_character_),
    base
  )
  expect_identical(nrow(out), 0L)
  expect_named(out, names(empty_protocol_findings()))
})

test_that("an index with no children produces no <loc> findings", {
  out <- validate_index_locs(
    index_children(character(0), character(0)),
    base
  )
  expect_identical(nrow(out), 0L)
})

test_that("index-child <loc> scope is never judged on the page-scope axis", {
  # sitemap-spec 12.2b (index-child scope, INDEX_CHILD_OUT_OF_SCOPE) is a
  # SEPARATE axis from 12.2 (page scope, PROTOCOL_URL_OUT_OF_SCOPE) and the two
  # are never collapsed. validate_index_locs() passes sitemap_url = NA, which
  # makes the page-scope evaluator inert by construction.
  out <- validate_index_locs(
    index_children("https://elsewhere.example.org/c.xml", NA_character_),
    base,
    ruleset = findings_ruleset_spec("google", ruleset_context())
  )
  expect_false("PROTOCOL_URL_OUT_OF_SCOPE" %in% out$code)
})

test_that("index-child refs are remapped by position, not by parsing", {
  # index_child_refs() rebuilds the mapping the same way protocol_url_finding()
  # composes a ref, so the two cannot drift. A ref with no matching child
  # position yields NA rather than a silently wrong child.
  locs <- c("https://example.com/a.xml", "https://example.com/b.xml")
  out <- index_child_refs(
    paste0(base, c("#entry:2", "#entry:1", "#entry:9")),
    locs,
    base
  )
  # The entry ordinal carries over into the index-child fragment rather than
  # being discarded: entry 2 becomes index-child 2.
  expect_identical(
    out,
    c(
      paste0(base, "#index-child:2:", ref_encode_payload(locs[[2L]])),
      paste0(base, "#index-child:1:", ref_encode_payload(locs[[1L]])),
      NA_character_
    )
  )
})

test_that("an index child <loc> with a bad port is PROTOCOL_URL_BAD_PORT", {
  out <- validate_index_locs(
    tibble::tibble(
      loc = c("https://example.com:99999/a.xml", "https://:80/b.xml"),
      lastmod = c(NA_character_, NA_character_)
    ),
    base
  )
  expect_identical(
    out$code,
    c("PROTOCOL_URL_BAD_PORT", "PROTOCOL_URL_NO_HOST")
  )
})

test_that("a repeated 10,001-byte index child is reported by ordinal", {
  long <- oversize_url(10001L)
  out <- validate_index_locs(
    tibble::tibble(loc = rep(long, 2L), lastmod = NA_character_),
    base
  )
  expect_identical(
    out$code,
    c(
      "PROTOCOL_URL_TOO_LONG",
      "PROTOCOL_URL_TOO_LONG",
      "PROTOCOL_DUPLICATE_LOC"
    )
  )
  expect_identical(
    out$subject_ref[[3L]],
    paste0(base, "#index-child:2:", ref_encode_payload(long))
  )
})
