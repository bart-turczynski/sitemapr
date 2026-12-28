# Tests for the pure hreflang graph primitive (R/hreflang-graph.R).
# Fixtures are built in-line so each graph is deterministic and self-contained.
# No findings/severity are asserted here — this is the data structure only.

# One <xhtml:link> as the parser emits it: an empty list carrying rel/hreflang/
# href as R attributes (the xml2::as_list() shape).
mk_link <- function(hreflang, href, rel = "alternate") {
  structure(list(), rel = rel, hreflang = hreflang, href = href)
}

# A faithful row tibble from parallel loc / alternates lists.
mk_rows <- function(loc, alternates) {
  sitemap_rows(loc = loc, alternates = alternates)
}

test_that("a corpus with no alternates yields the empty graph shape", {
  rows <- mk_rows(
    loc = c("https://a.com/x", "https://a.com/y"),
    alternates = list(NULL, NULL)
  )
  g <- build_hreflang_graph(rows)
  expect_identical(nrow(g$nodes), 0L)
  expect_identical(nrow(g$edges), 0L)
  expect_named(g$nodes, c("url_key", "url_raw", "node_kind"))
  expect_named(g$edges, c("source_key", "target_key", "hreflang"))
})

test_that("a reciprocal pair has both directed edges", {
  rows <- mk_rows(
    loc = c("https://a.com/en", "https://a.com/de"),
    alternates = list(
      list(
        mk_link("en", "https://a.com/en"),
        mk_link("de", "https://a.com/de")
      ),
      list(
        mk_link("en", "https://a.com/en"),
        mk_link("de", "https://a.com/de")
      )
    )
  )
  g <- build_hreflang_graph(rows)
  expect_identical(nrow(g$nodes), 2L)
  expect_true(all(g$nodes$node_kind == "internal"))
  # en->en, en->de, de->en, de->de : four directed edges.
  expect_identical(nrow(g$edges), 4L)
})

test_that("external targets are represented explicitly, not dropped", {
  rows <- mk_rows(
    loc = "https://a.com/en",
    alternates = list(list(
      mk_link("de", "https://other.com/de"),
      mk_link("fr", "https://other.com/fr")
    ))
  )
  g <- build_hreflang_graph(rows)
  ext <- g$nodes[g$nodes$node_kind == "external", ]
  expect_identical(nrow(ext), 2L)
  expect_setequal(
    ext$url_key,
    c("https://other.com/de", "https://other.com/fr")
  )
})

test_that("duplicate edges collapse, and a node keeps one spelling", {
  # Two rows whose loc canonicalizes to the same key (default-port collapse),
  # each declaring the same target/token -> one edge.
  rows <- mk_rows(
    loc = c("https://a.com:443/en", "https://a.com/en"),
    alternates = list(
      list(mk_link("de", "https://a.com/de")),
      list(mk_link("de", "https://a.com/de"))
    )
  )
  g <- build_hreflang_graph(rows)
  expect_identical(nrow(g$edges), 1L)
  expect_identical(g$edges$source_key, "https://a.com/en")
  # The smallest raw string by its bytes, whatever the row order.
  expect_identical(
    g$nodes$url_raw[g$nodes$url_key == "https://a.com/en"],
    "https://a.com/en"
  )
})

test_that("the graph is the same in every locale (#155)", {
  # By bytes "B" comes before "_" and that before "a". Elsewhere "_" is first
  # and "a" comes before "B".
  loc <- paste0("https://a.com/", c("a", "B", "_c"))
  spelled <- c("HTTPS://a.com/z", "https://A.com/z", "https://a.com/z")
  rows <- mk_rows(
    loc = loc,
    alternates = lapply(spelled, function(z) {
      list(mk_link("de", z), mk_link("DE", z), mk_link("de", loc[[1L]]))
    })
  )
  for (locale in c("C", "en_US.UTF-8", "tr_TR.UTF-8")) {
    suppressWarnings(withr::local_locale(c(LC_COLLATE = locale)))
    g <- build_hreflang_graph(rows)
    expect_identical(
      g$nodes$url_raw,
      c(loc[c(2L, 3L, 1L)], "HTTPS://a.com/z"),
      info = locale
    )
    expect_identical(
      g$edges$source_key,
      rep(loc[c(2L, 3L, 1L)], each = 3L),
      info = locale
    )
    expect_identical(
      g$edges$hreflang,
      rep(c("de", "DE", "de"), 3L),
      info = locale
    )
  }
})

test_that("an asymmetric link is one edge between two nodes", {
  # a declares b as an alternate; b declares nothing back.
  rows <- mk_rows(
    loc = c("https://a.com/a", "https://a.com/b"),
    alternates = list(
      list(mk_link("de", "https://a.com/b")),
      NULL
    )
  )
  g <- build_hreflang_graph(rows)
  expect_identical(nrow(g$edges), 1L)
  expect_identical(g$edges$source_key, "https://a.com/a")
  expect_identical(g$edges$target_key, "https://a.com/b")
  expect_setequal(g$nodes$url_key, c("https://a.com/a", "https://a.com/b"))
})

test_that("a missing hreflang token still forms an edge with NA token", {
  rows <- mk_rows(
    loc = "https://a.com/en",
    alternates = list(list(
      structure(list(), rel = "alternate", href = "https://a.com/de")
    ))
  )
  g <- build_hreflang_graph(rows)
  expect_identical(nrow(g$edges), 1L)
  expect_true(is.na(g$edges$hreflang))
})

test_that("a relative href becomes a distinct external node (raw fallback)", {
  rows <- mk_rows(
    loc = "https://a.com/en",
    alternates = list(list(mk_link("de", "/de")))
  )
  g <- build_hreflang_graph(rows)
  target <- g$nodes[g$nodes$node_kind == "external", ]
  expect_identical(nrow(target), 1L)
  # No absolute canonical form, so the trimmed raw bytes key the node.
  expect_identical(target$url_key, "/de")
})

test_that("the graph is invariant to input row order", {
  rows <- mk_rows(
    loc = c("https://a.com/en", "https://a.com/de", "https://a.com/fr"),
    alternates = list(
      list(
        mk_link("de", "https://a.com/de"),
        mk_link("fr", "https://a.com/fr")
      ),
      list(mk_link("en", "https://a.com/en")),
      list(mk_link("x-default", "https://ext.com/root"))
    )
  )
  g1 <- build_hreflang_graph(rows)
  g2 <- build_hreflang_graph(rows[c(3L, 1L, 2L), ])
  expect_identical(g1, g2)
})

test_that("it consumes real parser output (alternates list-column shape)", {
  xml <- paste0(
    '<urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9" ',
    'xmlns:xhtml="http://www.w3.org/1999/xhtml">',
    "<url><loc>https://a.com/en</loc>",
    '<xhtml:link rel="alternate" hreflang="de" href="https://a.com/de"/>',
    "</url></urlset>"
  )
  rows <- parse_sitemap_xml(xml)$rows
  g <- build_hreflang_graph(rows)
  expect_identical(nrow(g$edges), 1L)
  expect_identical(g$edges$hreflang, "de")
  expect_setequal(g$nodes$url_key, c("https://a.com/en", "https://a.com/de"))
})

test_that("a URL on a host rurl warns about is keyed canonically", {
  # SITE-xuhfmlvu: warning-invalid-tld is a usable parse, so `%41` is decoded
  # in the key rather than kept as the raw-bytes fallback.
  expect_identical(
    hreflang_graph_key(c("https://example.test/a%41", "https://localhost/b")),
    c("https://example.test/aA", "https://localhost/b")
  )
})

test_that("no usable URL yields all-NA keys without parsing", {
  expect_identical(hreflang_graph_key(c(NA, "  ")), c(NA_character_, NA))
})

test_that("invalid endpoint encodings leave valid graph evidence intact", {
  bad <- "https://a.com/\xff"
  Encoding(bad) <- "UTF-8"
  bytes <- bad
  Encoding(bytes) <- "bytes"
  expect_identical(
    hreflang_graph_key(c(bad, " /caf\u00e9 ", bytes)),
    c(NA, "/caf\u00e9", NA)
  )

  en <- "https://a.com/en"
  de <- "https://a.com/de"
  link <- mk_link("de", "https://a.com:443/de")
  rows <- mk_rows(
    loc = c(bad, en, de, bytes),
    alternates = list(
      list(mk_link("en", en)),
      list(mk_link("fr", bad), link),
      NULL,
      NULL
    )
  )
  clean <- mk_rows(c(NA, en, de), list(NULL, list(link), NULL))
  expect_identical(build_hreflang_graph(rows), build_hreflang_graph(clean))
})

test_that("an occurrence with an unkeyable endpoint drops out entirely", {
  # A row with no loc still produces an occurrence (the alternate carries an
  # href), so the zero-occurrence guard does not fire. Its source key is NA, the
  # edge is dropped, and the graph collapses to empty at the second guard.
  # A non-absolute URL is NOT unkeyable — it keys to its own trimmed raw string
  # — so an absent loc is the way in.
  rows <- mk_rows(
    loc = NA_character_,
    alternates = list(list(mk_link("en", "https://other.com/de")))
  )
  g <- build_hreflang_graph(rows)
  expect_identical(nrow(g$nodes), 0L)
  expect_identical(nrow(g$edges), 0L)
})

test_that("a relative alternate stays distinct from a self link", {
  urls <- c("example.test/a", "http://example.test/a")
  expect_identical(hreflang_graph_key(urls), urls)
})

# Gaps before valid rows (NULL, NULL, then links; an empty list() between),
# malformed links (whitespace, absent and blank href) beside valid ones, an NA
# loc on a row with alternates, and an absent rel.
gapped_rows <- function() {
  mk_rows(
    loc = c(
      "https://a.com/a",
      "https://a.com/b",
      "https://a.com/en",
      "https://a.com/c",
      "https://a.com/de",
      NA,
      "https://a.com/fr"
    ),
    alternates = list(
      NULL,
      NULL,
      list(
        mk_link("en", "https://a.com/en"),
        mk_link("de", "https://a.com/de")
      ),
      list(),
      list(
        mk_link("en", "https://a.com/en"),
        mk_link("de", " "),
        mk_link("de", NULL),
        mk_link("de", "https://a.com/de")
      ),
      list(mk_link("x", "https://a.com/x")),
      list(
        mk_link("fr", ""),
        mk_link(" fr ", "https://a.com/fr", rel = NULL)
      )
    )
  )
}

test_that("empty inputs keep the exact empty shapes", {
  zero <- mk_rows(loc = character(0), alternates = list())
  expect_identical(build_hreflang_graph(zero), hreflang_graph_empty())
  none <- mk_rows(
    loc = c("https://a.com/x", "https://a.com/y", "https://a.com/z"),
    alternates = list(NULL, list(), list(mk_link("en", "  ")))
  )
  expect_identical(build_hreflang_graph(none), hreflang_graph_empty())
})

test_that("a gapped corpus builds the exact expected graph", {
  g <- build_hreflang_graph(gapped_rows())
  de <- "https://a.com/de"
  en <- "https://a.com/en"
  fr <- "https://a.com/fr"
  expected <- list(
    nodes = tibble::tibble(
      url_key = c(de, en, fr),
      url_raw = c(de, en, fr),
      node_kind = rep("internal", 3L)
    ),
    edges = tibble::tibble(
      source_key = c(de, de, en, en, fr),
      target_key = c(de, en, de, en, fr),
      hreflang = c("de", "en", "de", "en", "fr")
    )
  )
  expect_identical(g, expected)
})

test_that("links are read with their entry and position", {
  links <- hreflang_link_table(gapped_rows()$alternates)
  expect_identical(links$entry, c(3L, 3L, 5L, 5L, 5L, 5L, 6L, 7L, 7L))
  expect_identical(links$link, c(1L, 2L, 1L, 2L, 3L, 4L, 1L, 1L, 2L))
  expect_identical(links$href[4:5], c(" ", NA))
  expect_identical(links$rel[8:9], c("alternate", NA))
  none <- hreflang_link_table(list(NULL, list()))
  expect_identical(lengths(none, use.names = FALSE), rep(0L, 5L))
})

test_that("a combination of values has one number, NA apart from \"NA\"", {
  expect_identical(
    combination_id(c("a", "a", "b", "a"), c("x", NA, "x", "NA")),
    c(1L, 2L, 3L, 4L)
  )
  expect_identical(
    combination_id(c("a", "b", "a"), c(NA, "x", NA)),
    c(1L, 2L, 1L)
  )
})

test_that("combinations stay apart past the largest integer", {
  # 50,000 values squared is over 2^31 - 1; 24,000 entries can reach it.
  x <- seq_len(50000L)
  expect_no_warning(id <- combination_id(x, rev(x), x))
  expect_identical(id, x)
})
