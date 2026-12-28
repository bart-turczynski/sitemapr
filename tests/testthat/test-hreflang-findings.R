# Tests for the whole-sitemap hreflang findings producer
# (R/hreflang-findings.R). Fixtures are built in-line from parallel loc /
# alternates lists so each corpus is deterministic and self-contained. This
# producer is standalone (like the graph primitive it consumes); it is not run
# through validate_sitemap() here.

# One <xhtml:link> as the parser emits it (xml2::as_list() shape).
mk_link <- function(hreflang, href, rel = "alternate") {
  structure(list(), rel = rel, hreflang = hreflang, href = href)
}

mk_rows <- function(loc, alternates) {
  sitemap_rows(loc = loc, alternates = alternates)
}

codes_of <- function(findings) sort(findings$code)

# A sitemap of `loc`, each with its own links and the `also` ones: vectors of
# addresses named by their hreflang.
urlset_xml_links <- function(loc, links, also = character()) {
  body <- vapply(
    seq_along(loc),
    function(i) {
      own <- c(links[[i]], also)
      paste0(
        "<url><loc>",
        loc[[i]],
        "</loc>",
        paste0(
          '<xhtml:link rel="alternate" hreflang="',
          names(own),
          '" href="',
          own,
          '"/>',
          collapse = ""
        ),
        "</url>"
      )
    },
    character(1L)
  )
  c(
    '<urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9"',
    'xmlns:xhtml="http://www.w3.org/1999/xhtml">',
    body,
    "</urlset>"
  )
}

test_that("a fully reciprocal, self-referencing cluster yields no findings", {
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
  f <- validate_hreflang_graph(rows, base = "https://a.com/s.xml")
  expect_identical(nrow(f), 0L)
})

test_that("a corpus with no alternates yields no findings", {
  rows <- mk_rows(
    loc = c("https://a.com/x", "https://a.com/y"),
    alternates = list(NULL, NULL)
  )
  expect_identical(nrow(validate_hreflang_graph(rows)), 0L)
})

test_that("invalid href and loc do not mask valid graph findings", {
  bad <- "https://a.com/\xff"
  Encoding(bad) <- "UTF-8"
  en <- "https://a.com/en"
  de <- "https://a.com/de"
  rows <- mk_rows(
    loc = c(en, de, bad),
    alternates = list(
      list(mk_link("en", en), mk_link("de", de), mk_link("fr", bad)),
      NULL,
      list(mk_link("fr", de))
    )
  )
  f <- validate_hreflang_graph(rows)
  expect_identical(f$code, "HREFLANG_NON_RECIPROCAL")
  expect_identical(f$evidence[[1L]]$excerpt, paste(en, "->", de))
})

test_that("a URL missing its self-reference is flagged", {
  # en declares only a link to de (no self-ref); de self-refs and links back.
  rows <- mk_rows(
    loc = c("https://a.com/en", "https://a.com/de"),
    alternates = list(
      list(mk_link("de", "https://a.com/de")),
      list(
        mk_link("en", "https://a.com/en"),
        mk_link("de", "https://a.com/de")
      )
    )
  )
  f <- validate_hreflang_graph(rows, base = "https://a.com/s.xml")
  expect_identical(codes_of(f), "HREFLANG_MISSING_SELF_REFERENCE")
  expect_identical(f$severity, "warning")
  expect_identical(f$layer, "protocol")
  expect_identical(f$subject_type, "document")
  expect_identical(f$subject_ref, "https://a.com/s.xml")
  expect_true(grepl("https://a.com/en", f$message[[1L]], fixed = TRUE))
  expect_identical(f$evidence[[1L]]$excerpt, "https://a.com/en")
})

test_that("a one-way internal alternate is flagged as non-reciprocal", {
  # a self-refs and links to b; b self-refs but never links back to a.
  rows <- mk_rows(
    loc = c("https://a.com/a", "https://a.com/b"),
    alternates = list(
      list(
        mk_link("en", "https://a.com/a"),
        mk_link("de", "https://a.com/b")
      ),
      list(mk_link("de", "https://a.com/b"))
    )
  )
  f <- validate_hreflang_graph(rows, base = "https://a.com/s.xml")
  expect_identical(codes_of(f), "HREFLANG_NON_RECIPROCAL")
  expect_true(grepl("reciprocal", f$message[[1L]], fixed = TRUE))
  expect_identical(
    f$evidence[[1L]]$excerpt,
    "https://a.com/a -> https://a.com/b"
  )
})

test_that("an external alternate target is not a false non-reciprocity", {
  # The only non-self alternate points outside the corpus -> unknown, not a
  # violation (corpus-boundary policy).
  rows <- mk_rows(
    loc = "https://a.com/en",
    alternates = list(list(
      mk_link("en", "https://a.com/en"),
      mk_link("de", "https://other.com/de")
    ))
  )
  f <- validate_hreflang_graph(rows, base = "https://a.com/s.xml")
  expect_identical(nrow(f), 0L)
})

test_that("conflicting language tokens for one target are flagged", {
  # Two internal pages label the same (external) target differently.
  rows <- mk_rows(
    loc = c("https://a.com/1", "https://a.com/2"),
    alternates = list(
      list(
        mk_link("de", "https://a.com/1"),
        mk_link("en", "https://a.com/target")
      ),
      list(
        mk_link("de", "https://a.com/2"),
        mk_link("fr", "https://a.com/target")
      )
    )
  )
  f <- validate_hreflang_graph(rows, base = "https://a.com/s.xml")
  expect_identical(codes_of(f), "HREFLANG_INCONSISTENT_LANGUAGE")
  expect_true(grepl("https://a.com/target", f$message[[1L]], fixed = TRUE))
  expect_true(grepl("'en'", f$message[[1L]], fixed = TRUE))
  expect_true(grepl("'fr'", f$message[[1L]], fixed = TRUE))
})

test_that("a pure casing difference is not a language conflict", {
  # en-US vs en-us: same tag (BCP 47 case-insensitive) -> no conflict.
  rows <- mk_rows(
    loc = c("https://a.com/1", "https://a.com/2"),
    alternates = list(
      list(
        mk_link("de", "https://a.com/1"),
        mk_link("en-US", "https://a.com/target")
      ),
      list(
        mk_link("de", "https://a.com/2"),
        mk_link("en-us", "https://a.com/target")
      )
    )
  )
  f <- validate_hreflang_graph(rows, base = "https://a.com/s.xml")
  expect_false("HREFLANG_INCONSISTENT_LANGUAGE" %in% f$code)
})

test_that("which tokens may share a URL (#97)", {
  # What the finding names when one URL has `tokens`, from one page or several.
  named <- function(...) {
    links <- lapply(c(...), mk_link, "https://a.com/target")
    pages <- paste0("https://a.com/", seq_along(links))
    split <- mk_rows(pages, lapply(links, list))
    joined <- mk_rows("https://a.com/target", list(links))
    found <- lapply(list(split, joined), function(rows) {
      f <- validate_hreflang_graph(rows, base = "https://a.com/s.xml")
      f$message[f$code == "HREFLANG_INCONSISTENT_LANGUAGE"]
    })
    expect_identical(found[[1L]], found[[2L]])
    sub(".*sitemap: (.*)[.]$", "\\1", found[[1L]])
  }
  # Google: x-default may point to the page of a language, and the page for a
  # whole language may be that of one region.
  expect_identical(named("en", "x-default"), character())
  expect_identical(named("X-Default", "en-GB"), character())
  expect_identical(named("en", "en-GB"), character())
  expect_identical(named("EN", "en-gb", "x-default"), character())
  # Two languages or two regions are a conflict, whatever stands beside them.
  expect_identical(named("en", "de"), "'de', 'en'")
  expect_identical(named("en", "de", "x-default"), "'de', 'en'")
  expect_identical(named("en-GB", "en-US"), "'en-GB', 'en-US'")
  expect_identical(named("en", "en-GB", "en-US"), "'en', 'en-GB', 'en-US'")
  expect_identical(named("en", "de-AT"), "'de-AT', 'en'")
  expect_identical(named("en", "en-GB", "de"), "'de', 'en', 'en-GB'")
  # A script is like a region (#153).
  expect_identical(named("zh", "zh-Hans"), character())
  expect_identical(named("SR", "sr-latn", "x-default"), character())
  expect_identical(named("zh", "zh-Hant", "zh-Hant-TW"), character())
  expect_identical(named("zh-TW", "zh-Hant-TW"), character())
  expect_identical(named("zh-Hans", "zh-Hant"), "'zh-Hans', 'zh-Hant'")
  expect_identical(
    named("zh", "zh-Hans", "zh-Hant"),
    "'zh', 'zh-Hans', 'zh-Hant'"
  )
  expect_identical(
    named("zh-Hant", "zh-Hant-TW", "de"),
    "'de', 'zh-Hant', 'zh-Hant-TW'"
  )
  expect_identical(named("zh-HK", "zh-Hant-TW"), "'zh-HK', 'zh-Hant-TW'")
  expect_identical(named("en", "zh-Hans"), "'en', 'zh-Hans'")
})

test_that("a language page that is also x-default is no conflict (#97)", {
  links <- paste0(
    '<xhtml:link rel="alternate" hreflang="',
    c("en", "de", "x-default"),
    '" href="https://example.com/',
    c("en", "de", "en"),
    '"/>',
    collapse = ""
  )
  path <- withr::local_tempfile(fileext = ".xml")
  writeLines(
    c(
      '<urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9"',
      'xmlns:xhtml="http://www.w3.org/1999/xhtml">',
      sprintf(
        "<url><loc>https://example.com/%s</loc>%s</url>",
        c("en", "de"),
        links
      ),
      "</urlset>"
    ),
    path
  )
  expect_identical(nrow(validate_sitemap(path)), 0L)
})

test_that("findings are invariant to input row order", {
  loc <- c("https://a.com/a", "https://a.com/b", "https://a.com/c")
  alternates <- list(
    list(mk_link("de", "https://a.com/b")),
    list(mk_link("de", "https://a.com/b")),
    list(
      mk_link("en", "https://a.com/target"),
      mk_link("fr", "https://a.com/target")
    )
  )
  rows <- mk_rows(loc, alternates)
  perm <- c(3L, 1L, 2L)
  f1 <- validate_hreflang_graph(rows, base = "https://a.com/s.xml")
  f2 <- validate_hreflang_graph(
    mk_rows(loc[perm], alternates[perm]),
    base = "https://a.com/s.xml"
  )
  expect_identical(f1, f2)
  # It exercises all three codes at once.
  expect_setequal(
    unique(f1$code),
    c(
      "HREFLANG_MISSING_SELF_REFERENCE",
      "HREFLANG_NON_RECIPROCAL",
      "HREFLANG_INCONSISTENT_LANGUAGE"
    )
  )
})

test_that("the findings and the cap are the same in every locale (#155)", {
  # Three pages without a link to themselves or a link back, under one shared
  # address with two languages, and the same again under another.
  loc <- paste0("https://a.com/", c("a", "B", "_c"))
  shared <- paste0("https://b.com/", c("a", "B"))
  xml <- urlset_xml_links(
    loc,
    lapply(c(2L, 3L, 1L), function(to) {
      c(fr = loc[[to]], de = shared[[1L]], EN = shared[[1L]], it = shared[[2L]])
    }),
    c(en = shared[[2L]])
  )
  path <- withr::local_tempfile(fileext = ".xml")
  writeLines(xml, path)
  withr::local_options(list(sitemapr.max_findings_per_code = 1L))
  first <- NULL
  for (locale in c("C", "en_US.UTF-8", "tr_TR.UTF-8")) {
    suppressWarnings(withr::local_locale(c(LC_COLLATE = locale)))
    out <- validate_sitemap(path)
    shown <- function(code) {
      vapply(out$evidence[out$code == code], `[[`, "", "excerpt")
    }
    expect_identical(shown("HREFLANG_MISSING_SELF_REFERENCE"), loc[[2L]])
    expect_identical(
      shown("HREFLANG_NON_RECIPROCAL"),
      paste(loc[[2L]], "->", loc[[3L]])
    )
    expect_identical(shown("HREFLANG_INCONSISTENT_LANGUAGE"), shared[[2L]])
    expect_match(
      out$message[out$code == "HREFLANG_INCONSISTENT_LANGUAGE"],
      "'en', 'it'",
      fixed = TRUE
    )
    first <- if (is.null(first)) out else first
    expect_identical(out, first, info = locale)
  }
})

test_that("the producer emits the contract-shaped producer columns", {
  rows <- mk_rows(
    loc = c("https://a.com/a", "https://a.com/b"),
    alternates = list(
      list(mk_link("de", "https://a.com/b")),
      list(mk_link("de", "https://a.com/b"))
    )
  )
  f <- validate_hreflang_graph(rows, base = "https://a.com/s.xml")
  expect_named(
    f,
    c(
      "code",
      "severity",
      "layer",
      "subject_type",
      "subject_ref",
      "message",
      "evidence",
      "is_strict_only"
    )
  )
  expect_false(any(f$is_strict_only))
})

test_that("a key absent from the graph represents itself", {
  nodes <- tibble::tibble(url_key = "https://example.com/a", url_raw = "A")
  expect_identical(
    hreflang_node_raw(nodes, "https://example.com/zzz"),
    "https://example.com/zzz"
  )
})

test_that("rows without alternates leave findings unchanged", {
  # Gapped: a NULL row before the first links, an empty list() between, and a
  # whitespace href. The same corpus without those rows must give the same
  # findings frame, attributes included.
  loc <- c(
    "https://a.com/a",
    "https://a.com/en",
    "https://a.com/b",
    "https://a.com/de",
    "https://a.com/fr"
  )
  alts <- list(
    NULL,
    list(
      mk_link("en", "https://a.com/en"),
      mk_link("de", "https://a.com/de")
    ),
    list(),
    list(mk_link("de", " "), mk_link("en", "https://a.com/en")),
    list(
      mk_link("fr", "https://a.com/fr"),
      mk_link("en", "https://a.com/en")
    )
  )
  base <- "https://a.com/s.xml"
  gapped <- validate_hreflang_graph(mk_rows(loc, alts), base = base)
  keep <- c(2L, 4L, 5L)
  dense <- validate_hreflang_graph(
    mk_rows(loc[keep], alts[keep]),
    base = base
  )
  expect_identical(
    gapped$code,
    c("HREFLANG_MISSING_SELF_REFERENCE", "HREFLANG_NON_RECIPROCAL")
  )
  expect_identical(
    vapply(gapped$evidence, function(e) e$excerpt, character(1)),
    c("https://a.com/de", "https://a.com/fr -> https://a.com/en")
  )
  expect_identical(gapped, dense)
})
