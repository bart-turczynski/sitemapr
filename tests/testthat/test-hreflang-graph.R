# Tests for the pure hreflang cluster graph primitive (R/hreflang-graph.R).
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
  expect_identical(nrow(g$clusters), 0L)
  expect_named(
    g$nodes,
    c("url_key", "url_raw", "node_kind", "cluster")
  )
  expect_named(
    g$edges,
    c("source_key", "target_key", "hreflang", "n_occurrences", "occurrences")
  )
})

test_that("a reciprocal pair is one cluster with both directed edges", {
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
  expect_length(unique(g$nodes$cluster), 1L)
  # en->en, en->de, de->en, de->de : four directed edges.
  expect_identical(nrow(g$edges), 4L)
  expect_identical(g$clusters$size, 2L)
  expect_identical(g$clusters$n_internal, 2L)
  expect_identical(g$clusters$n_external, 0L)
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
  # Source and its external targets share one cluster.
  expect_length(unique(g$nodes$cluster), 1L)
  expect_identical(g$clusters$n_external, 2L)
  expect_identical(g$clusters$n_internal, 1L)
})

test_that("duplicate edges collapse and retain every occurrence", {
  # Two rows whose loc canonicalizes to the same key (default-port collapse),
  # each declaring the same target/token -> one edge, two occurrences.
  rows <- mk_rows(
    loc = c("https://a.com/en", "https://a.com:443/en"),
    alternates = list(
      list(mk_link("de", "https://a.com/de")),
      list(mk_link("de", "https://a.com/de"))
    )
  )
  g <- build_hreflang_graph(rows)
  edge <- g$edges[
    g$edges$source_key == "https://a.com/en" &
      g$edges$target_key == "https://a.com/de",
  ]
  expect_identical(nrow(edge), 1L)
  expect_identical(edge$n_occurrences, 2L)
  ev <- edge$occurrences[[1L]]
  expect_identical(nrow(ev), 2L)
  # Raw evidence is retained, including the distinct raw source bytes.
  expect_setequal(
    ev$source_raw,
    c("https://a.com/en", "https://a.com:443/en")
  )
  expect_setequal(ev$row, c(1L, 2L))
})

test_that("an asymmetric link still clusters both URLs (undirected)", {
  # a declares b as an alternate; b declares nothing back.
  rows <- mk_rows(
    loc = c("https://a.com/a", "https://a.com/b"),
    alternates = list(
      list(mk_link("de", "https://a.com/b")),
      NULL
    )
  )
  g <- build_hreflang_graph(rows)
  # Only one directed edge exists.
  expect_identical(nrow(g$edges), 1L)
  expect_identical(g$edges$source_key, "https://a.com/a")
  expect_identical(g$edges$target_key, "https://a.com/b")
  # But both nodes are present and in the same cluster.
  expect_setequal(g$nodes$url_key, c("https://a.com/a", "https://a.com/b"))
  expect_length(unique(g$nodes$cluster), 1L)
})

test_that("disjoint alternate sets form separate, stably-ordered clusters", {
  rows <- mk_rows(
    loc = c("https://z.com/1", "https://a.com/1"),
    alternates = list(
      list(mk_link("de", "https://z.com/2")),
      list(mk_link("de", "https://a.com/2"))
    )
  )
  g <- build_hreflang_graph(rows)
  expect_identical(nrow(g$clusters), 2L)
  # Cluster ids are ordered by the smallest member key: a.com before z.com.
  members1 <- g$clusters$members[[1L]]
  members2 <- g$clusters$members[[2L]]
  expect_true(all(startsWith(members1, "https://a.com/")))
  expect_true(all(startsWith(members2, "https://z.com/")))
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
  expect_identical(g1$nodes, g2$nodes)
  # Edge core (identity + count) is order-independent; the occurrences' `row`
  # column tracks the input tibble and so is intentionally not compared.
  core <- c("source_key", "target_key", "hreflang", "n_occurrences")
  expect_identical(g1$edges[core], g2$edges[core])
  expect_identical(g1$clusters, g2$clusters)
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

# One evidence tibble, as an edge's `occurrences` entry carries it.
mk_ev <- function(row, src, tgt, hl, rel = "alternate") {
  tibble::tibble(
    row = row,
    source_raw = src,
    target_raw = tgt,
    hreflang = hl,
    rel = rel
  )
}

test_that("empty inputs keep the exact empty shapes", {
  zero <- mk_rows(loc = character(0), alternates = list())
  expect_identical(
    hreflang_graph_occurrences(zero),
    hreflang_occurrence_frame()
  )
  expect_identical(build_hreflang_graph(zero), hreflang_graph_empty())
  none <- mk_rows(
    loc = c("https://a.com/x", "https://a.com/y", "https://a.com/z"),
    alternates = list(NULL, list(), list(mk_link("en", "  ")))
  )
  expect_identical(
    hreflang_graph_occurrences(none),
    hreflang_occurrence_frame()
  )
  expect_identical(build_hreflang_graph(none), hreflang_graph_empty())
})

test_that("gapped occurrences keep their input row", {
  occ <- hreflang_graph_occurrences(gapped_rows())
  expected <- data.frame(
    row = c(3L, 3L, 5L, 5L, 6L, 7L),
    source_raw = c(
      rep("https://a.com/en", 2L),
      rep("https://a.com/de", 2L),
      NA,
      "https://a.com/fr"
    ),
    target_raw = c(
      "https://a.com/en",
      "https://a.com/de",
      "https://a.com/en",
      "https://a.com/de",
      "https://a.com/x",
      "https://a.com/fr"
    ),
    hreflang = c("en", "de", "en", "de", "x", "fr"),
    rel = c(rep("alternate", 5L), NA),
    stringsAsFactors = FALSE
  )
  expect_identical(occ, expected)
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
      node_kind = rep("internal", 3L),
      cluster = c(1L, 1L, 2L)
    ),
    edges = tibble::tibble(
      source_key = c(de, de, en, en, fr),
      target_key = c(de, en, de, en, fr),
      hreflang = c("de", "en", "de", "en", "fr"),
      n_occurrences = rep(1L, 5L),
      occurrences = list(
        mk_ev(5L, de, de, "de"),
        mk_ev(5L, de, en, "en"),
        mk_ev(3L, en, de, "de"),
        mk_ev(3L, en, en, "en"),
        mk_ev(7L, fr, fr, "fr", rel = NA_character_)
      )
    ),
    clusters = tibble::tibble(
      cluster = c(1L, 2L),
      size = c(2L, 1L),
      n_internal = c(2L, 1L),
      n_external = c(0L, 0L),
      members = list(c(de, en), fr)
    )
  )
  expect_identical(g, expected)
})

test_that("rows without alternates cost no per-row work", {
  calls <- new.env()
  calls$n <- 0L
  real <- hreflang_row_occurrences
  local_mocked_bindings(
    hreflang_row_occurrences = function(...) {
      calls$n <- calls$n + 1L
      real(...)
    }
  )
  n <- 2000L
  loc <- sprintf("https://a.com/p%d", seq_len(n))
  empty <- mk_rows(loc = loc, alternates = vector("list", n))
  expect_identical(build_hreflang_graph(empty), hreflang_graph_empty())
  expect_identical(calls$n, 0L)

  alts <- vector("list", n)
  alts[c(10L, 500L)] <- list(list())
  alts[[7L]] <- list(mk_link("en", loc[[7L]]))
  alts[[1000L]] <- list(mk_link("de", loc[[1000L]]))
  alts[[1999L]] <- list(mk_link("fr", loc[[1999L]]))
  calls$n <- 0L
  g <- build_hreflang_graph(mk_rows(loc = loc, alternates = alts))
  expect_identical(calls$n, 3L)
  rows <- vapply(g$edges$occurrences, function(o) o$row, integer(1))
  expect_identical(sort(rows), c(7L, 1000L, 1999L))
})
