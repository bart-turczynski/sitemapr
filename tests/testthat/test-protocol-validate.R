base <- "https://example.com/sitemap.xml"
sm_url <- "https://example.com/sitemap.xml"

rows_for <- function(loc) sitemap_rows(loc = loc)

# --- Shape, refs, determinism ----------------------------------------------

test_that("findings carry the protocol layer and entry-scoped subject_ref", {
  out <- validate_protocol(
    rows_for(c("https://example.com/a", "/relative")),
    sitemap_url = sm_url
  )
  not_abs <- out[out$code == "PROTOCOL_URL_NOT_ABSOLUTE", ]
  expect_identical(not_abs$layer, "protocol")
  expect_identical(not_abs$subject_type, "entry")
  expect_identical(not_abs$subject_ref, paste0(base, "#entry:2"))
  expect_identical(not_abs$evidence[[1]]$excerpt, "/relative")
})

test_that("subject_ref is fragment-only when the sitemap URL is unknown", {
  out <- validate_protocol(rows_for("/relative"))
  expect_identical(out$subject_ref, "#entry:1")
})

test_that("empty input yields a zero-row protocol-findings tibble", {
  out <- validate_protocol(empty_sitemap_rows())
  expect_s3_class(out, "tbl_df")
  expect_identical(nrow(out), 0L)
  expect_identical(out$layer, character(0))
})

test_that("the same input produces an identical finding set twice", {
  loc <- c(
    "https://example.com/a",
    "ftp://example.com/b",
    "https://other.com/c",
    "https://example.com/a#frag",
    "https://example.com/a"
  )
  a <- validate_protocol(rows_for(loc), sitemap_url = sm_url)
  b <- validate_protocol(rows_for(loc), sitemap_url = sm_url)
  expect_identical(a, b)
})

# --- combined shape + determinism ------------------------------------------

test_that("count, field, and corpus findings combine in one tibble", {
  rows <- sitemap_rows(
    loc = c("https://example.com/a", "https://example.com/b"),
    changefreq = c("daily", "sometimes"),
    priority = c(0.5, 2),
    lastmod = c("2024-01-01", "2024-01-01")
  )
  out <- validate_protocol(
    rows,
    sitemap_url = sm_url,
    limits = protocol_limits(max_url_count = 1L)
  )
  expect_setequal(
    out$code,
    c(
      "PROTOCOL_URL_COUNT_EXCEEDED",
      "PROTOCOL_PRIORITY_OUT_OF_RANGE",
      "PROTOCOL_CHANGEFREQ_INVALID",
      "PROTOCOL_LASTMOD_DATE_ONLY",
      "PROTOCOL_LASTMOD_ALL_IDENTICAL"
    )
  )
  expect_identical(unique(out$layer), "protocol")
})

test_that("D.2 rules are deterministic across repeated calls", {
  rows <- sitemap_rows(
    loc = c("https://example.com/a", "https://example.com/b"),
    changefreq = c("daily", "nope"),
    priority = c(0.5, 2),
    lastmod = c("bad", "2024-01-01")
  )
  call <- function() {
    validate_protocol(
      rows,
      sitemap_url = sm_url
    )
  }
  expect_identical(call(), call())
})

test_that("validate_protocol keeps cross-family finding order", {
  link <- structure(
    list(),
    rel = "alternate",
    hreflang = "de",
    href = "https://example.com/b"
  )
  rows <- sitemap_rows(
    loc = c("https://example.com/a", "https://example.com/b#frag"),
    priority = c("2", NA),
    changefreq = c(NA, "sometimes"),
    lastmod = c("2024-01-01", "2024-01-01"),
    alternates = list(list(link), list()),
    images = list(list(list(), list()), list())
  )
  out <- validate_protocol(
    rows,
    sitemap_url = sm_url,
    source_meta = source_meta(
      bom_encoding = "UTF-8",
      declared_encoding = "UTF-16"
    ),
    limits = protocol_limits(max_url_count = 1L, max_images_per_url = 1L)
  )
  expect_identical(
    out$code,
    c(
      "ENCODING_NOT_UTF8",
      "ENCODING_BOM_DETECTED",
      "ENCODING_BOM_DECLARATION_CONFLICT",
      "PROTOCOL_URL_FRAGMENT",
      "PROTOCOL_URL_COUNT_EXCEEDED",
      "PROTOCOL_PRIORITY_OUT_OF_RANGE",
      "PROTOCOL_CHANGEFREQ_INVALID",
      "PROTOCOL_LASTMOD_DATE_ONLY",
      "PROTOCOL_LASTMOD_DATE_ONLY",
      "PROTOCOL_LASTMOD_ALL_IDENTICAL",
      "HREFLANG_XDEFAULT_MISSING",
      "HREFLANG_MISSING_SELF_REFERENCE",
      "HREFLANG_NON_RECIPROCAL",
      "PROTOCOL_IMAGE_COUNT_EXCEEDED",
      "PROTOCOL_IMAGE_FIELD_INVALID",
      "PROTOCOL_IMAGE_FIELD_INVALID"
    )
  )
})

# --- D.6 classification diagnostics: unsupported input ---------------------

test_that("an unsupported root yields a classification UNSUPPORTED_ROOT", {
  out <- validate_protocol(
    empty_sitemap_rows(),
    subject_ref = base,
    source_meta = source_meta(unsupported_root = "rss")
  )
  ur <- out[out$code == "UNSUPPORTED_ROOT", ]
  expect_identical(nrow(ur), 1L)
  expect_identical(ur$layer, "classification")
  expect_identical(ur$severity, "error")
  expect_identical(ur$subject_type, "source")
  expect_identical(ur$subject_ref, base)
  expect_match(ur$message, "<rss>")
})

test_that("HTML at a sitemap URL yields UNSUPPORTED_HTML_MASQUERADE", {
  out <- validate_protocol(
    empty_sitemap_rows(),
    subject_ref = base,
    source_meta = source_meta(html_masquerade = TRUE)
  )
  hm <- out[out$code == "UNSUPPORTED_HTML_MASQUERADE", ]
  expect_identical(nrow(hm), 1L)
  expect_identical(hm$layer, "classification")
  expect_identical(hm$severity, "error")
})

test_that("feed children each yield an index-child UNSUPPORTED_FEED", {
  children <- c("https://example.com/feed.xml", "https://example.com/atom")
  out <- validate_protocol(
    empty_sitemap_rows(),
    subject_ref = base,
    source_meta = source_meta(feed_children = children)
  )
  uf <- out[out$code == "UNSUPPORTED_FEED", ]
  expect_identical(nrow(uf), 2L)
  expect_true(all(uf$subject_type == "index-child"))
  # Ordinal `-`: these come from an index expansion, which records a
  # child that may sit arbitrarily deep BELOW `base`, so its position in the
  # base document does not exist to be recorded.
  expect_identical(
    uf$subject_ref,
    paste0(base, "#index-child:-:", ref_encode_payload(children))
  )
  # RSS 2.0 and Atom are read (#154).
  expect_identical(
    uf$message[[1L]],
    paste(
      "Sitemap-index child 'https://example.com/feed.xml' is a feed in a",
      "format that is not read; RSS 2.0, Atom 1.0 and Atom 0.3 are."
    )
  )
})

test_that("diagnostics are produced even with no rows", {
  out <- validate_protocol(
    empty_sitemap_rows(),
    subject_ref = base,
    source_meta = source_meta(unsupported_root = "feed")
  )
  expect_identical(out$code, "UNSUPPORTED_ROOT")
})

test_that("no source_meta yields no classification diagnostics", {
  out <- validate_protocol(rows_for("https://example.com/a"))
  expect_false(any(out$layer == "classification"))
  expect_false(any(grepl("^UNSUPPORTED_|^ENCODING_", out$code)))
})

test_that("an all-default source_meta yields no diagnostics", {
  out <- validate_protocol(
    empty_sitemap_rows(),
    subject_ref = base,
    source_meta = source_meta()
  )
  expect_identical(nrow(out), 0L)
})

test_that("diagnostics co-exist with protocol findings over real rows", {
  out <- validate_protocol(
    sitemap_rows(loc = "https://example.com/a", changefreq = "fortnightly"),
    subject_ref = base,
    source_meta = source_meta(
      bom_encoding = "UTF-8",
      declared_encoding = "UTF-16"
    )
  )
  expect_true("PROTOCOL_CHANGEFREQ_INVALID" %in% out$code)
  expect_true("ENCODING_BOM_DECLARATION_CONFLICT" %in% out$code)
  expect_setequal(out$layer, c("protocol", "classification"))
})

# --- D.6 classification diagnostics: encoding conflicts --------------------

# The conflict rows only. `validate_encoding()` also produces the UTF-8
# conformance and BOM-presence codes, which are about the document rather than
# about two signals disagreeing and are covered in test-encoding-facts.R. These
# tests are about the CONFLICT predicate, so they look at nothing else — a
# non-UTF-8 BOM necessarily accompanies most conflict cases and would otherwise
# be asserted over and over here for no gain.
enc_conflicts <- function(out) out[endsWith(out$code, "CONFLICT"), ]

test_that("BOM vs XML declaration is the specialized conflict (info)", {
  out <- enc_conflicts(validate_encoding(
    source_meta(bom_encoding = "UTF-8", declared_encoding = "UTF-16"),
    base
  ))
  expect_identical(out$code, "ENCODING_BOM_DECLARATION_CONFLICT")
  expect_identical(out$severity, "info")
  expect_false(out$is_strict_only)
  expect_identical(out$layer, "classification")
})

test_that("an HTTP-charset disagreement is the general ENCODING_CONFLICT", {
  out <- enc_conflicts(validate_encoding(
    source_meta(declared_encoding = "UTF-8", http_charset = "ISO-8859-1"),
    base
  ))
  expect_identical(out$code, "ENCODING_CONFLICT")
  expect_identical(out$severity, "info")
})

test_that("a three-way mismatch emits both encoding findings", {
  out <- enc_conflicts(validate_encoding(
    source_meta(
      bom_encoding = "UTF-16",
      declared_encoding = "UTF-8",
      http_charset = "UTF-8"
    ),
    base
  ))
  expect_setequal(
    out$code,
    c("ENCODING_BOM_DECLARATION_CONFLICT", "ENCODING_CONFLICT")
  )
})

test_that("equivalent encoding spellings do not conflict", {
  out <- validate_encoding(
    source_meta(
      bom_encoding = "UTF-8",
      declared_encoding = "utf8",
      http_charset = "utf-8"
    ),
    base
  )
  # All three agree AND all three are UTF-8, so nothing at all is reported
  # except the mark's own presence.
  expect_identical(out$code, "ENCODING_BOM_DETECTED")
})

# --- SITE-zarjabyz: the comparison is family-aware ------------------------

test_that("a byte-order-neutral declaration matches either UTF-16 BOM", {
  # XML 1.0 §4.3.3: a UTF-16 entity must begin with a BOM, and it is the MARK,
  # not the declaration, that fixes the byte order. encoding="UTF-16" plus a
  # UTF-16 BOM is therefore the canonical form, not a conflict.
  for (bom in c("UTF-16LE", "UTF-16BE")) {
    out <- validate_encoding(
      source_meta(bom_encoding = bom, declared_encoding = "UTF-16"),
      base
    )
    expect_identical(nrow(enc_conflicts(out)), 0L)
  }
})

test_that("a byte-order-specific declaration still conflicts with the BOM", {
  out <- enc_conflicts(validate_encoding(
    source_meta(bom_encoding = "UTF-16LE", declared_encoding = "UTF-16BE"),
    base
  ))
  expect_identical(out$code, "ENCODING_BOM_DECLARATION_CONFLICT")
})

test_that("UTF-32 compares on the same terms as UTF-16", {
  neutral <- validate_encoding(
    source_meta(bom_encoding = "UTF-32LE", declared_encoding = "UTF-32"),
    base
  )
  expect_identical(nrow(enc_conflicts(neutral)), 0L)
  crossed <- enc_conflicts(validate_encoding(
    source_meta(bom_encoding = "UTF-32LE", declared_encoding = "UTF-32BE"),
    base
  ))
  expect_identical(crossed$code, "ENCODING_BOM_DECLARATION_CONFLICT")
})

test_that("the HTTP-charset arm is family-aware too", {
  ok <- validate_encoding(
    source_meta(bom_encoding = "UTF-16LE", http_charset = "UTF-16"),
    base
  )
  expect_identical(nrow(enc_conflicts(ok)), 0L)
  crossed <- enc_conflicts(validate_encoding(
    source_meta(bom_encoding = "UTF-16LE", http_charset = "UTF-16BE"),
    base
  ))
  expect_identical(crossed$code, "ENCODING_CONFLICT")
})

test_that("a compatible declaration leaves the resolved encoding alone", {
  # Only the finding goes away; the BOM still wins the resolution cascade, so
  # the resolved label keeps naming the byte order the document actually has.
  meta <- source_meta(bom_encoding = "UTF-16LE", declared_encoding = "UTF-16")
  expect_identical(
    resolve_encoding(
      norm_encoding(meta$bom_encoding),
      norm_encoding(meta$declared_encoding),
      NA_character_,
      meta
    ),
    "UTF-16LE"
  )
})

test_that("only UTF-16/UTF-32 labels split off a byte-order suffix", {
  # Guard against over-widening: an unrelated label that happens to end in
  # "le"/"be" is its own family and must not compare equal to its stem.
  expect_identical(encoding_family("utf8")$family, "utf8")
  expect_true(is.na(encoding_family("utf8")$order))
  expect_identical(encoding_family("shiftjisbe")$family, "shiftjisbe")
  expect_true(encoding_conflict("shiftjis", "shiftjisbe"))
  expect_true(is.na(encoding_family(NA_character_)$family))
})

test_that("a single encoding signal never conflicts", {
  out <- validate_encoding(source_meta(declared_encoding = "UTF-8"), base)
  expect_identical(nrow(out), 0L)
})

test_that("NULL source_meta producers return empty classification findings", {
  expect_identical(nrow(validate_classification(NULL, base)), 0L)
  expect_identical(nrow(validate_encoding(NULL, base)), 0L)
})

test_that("HTTP charset alone resolves encoding without a conflict", {
  # bom + declaration both absent: resolution falls through to the HTTP-charset
  # branch and, with a single signal, emits no finding.
  out <- validate_encoding(source_meta(http_charset = "UTF-8"), base)
  expect_identical(nrow(out), 0L)
})

test_that("NA / empty feed children are skipped", {
  out <- validate_classification(
    source_meta(feed_children = c(NA_character_, "")),
    base
  )
  expect_identical(nrow(out), 0L)
})

test_that("encoding normalization helpers handle absent input", {
  # norm_encoding maps missing input to NA; encoding_signal_label renders it as
  # the literal "absent" for diagnostic messages.
  expect_true(is.na(norm_encoding(NULL)))
  expect_true(is.na(norm_encoding(character(0))))
  expect_identical(encoding_signal_label(NULL), "absent")
  expect_identical(encoding_signal_label(character(0)), "absent")
})

test_that("classification diagnostics are deterministic across calls", {
  meta <- source_meta(
    unsupported_root = "rss",
    feed_children = c("https://example.com/a", "https://example.com/b"),
    bom_encoding = "UTF-8",
    declared_encoding = "UTF-16"
  )
  call <- function() {
    validate_protocol(
      empty_sitemap_rows(),
      subject_ref = base,
      source_meta = meta
    )
  }
  expect_identical(call(), call())
})
