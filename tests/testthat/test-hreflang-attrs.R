test_that("link attributes are read exactly and without normalization", {
  link <- structure(
    list(),
    rel = "Alternate",
    hreflang = " en-us ",
    href_extra = "https://example.com/a"
  )
  expect_identical(
    hreflang_link_attrs(link),
    list(rel = "Alternate", hreflang = " en-us ", href = NULL, media = NULL)
  )
})

test_that("a link with media and no hreflang is no hreflang link (#153)", {
  link <- function(...) structure(list(), rel = "alternate", ...)
  small <- "only screen and (max-width: 640px)"
  alternates <- list(
    list(
      link(media = small, href = "https://m.a.test/1"),
      link(hreflang = "de", href = "https://a.test/de")
    ),
    list(link(media = small, href = "https://m.a.test/2")),
    # With hreflang it is one, and so is a link with neither.
    list(
      link(media = small, hreflang = "en", href = "https://a.test/en"),
      link(href = "https://a.test/x")
    )
  )
  links <- hreflang_link_table(alternates)
  expect_identical(links$entry, c(1L, 3L, 3L))
  # The position counts all links of the entry.
  expect_identical(links$link, c(2L, 1L, 2L))
  expect_identical(links$hreflang, c("de", "en", NA))
})

# Two pages, each with its page for small screens, which the sitemap lists too.
mobile_sitemap <- function(env = parent.frame()) {
  link <- '<xhtml:link rel="alternate" media="only screen" href="%s"/>'
  path <- withr::local_tempfile(fileext = ".xml", .local_envir = env)
  pages <- c("https://www.a.test/1", "https://www.a.test/2")
  small <- c("https://m.a.test/1", "https://m.a.test/2")
  writeLines(
    c(
      '<urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9"',
      'xmlns:xhtml="http://www.w3.org/1999/xhtml">',
      sprintf("<url><loc>%s</loc>%s</url>", pages, sprintf(link, small)),
      sprintf("<url><loc>%s</loc></url>", small),
      "</urlset>"
    ),
    path
  )
  path
}

test_that("links to pages for small screens give no hreflang finding (#153)", {
  out <- validate_sitemap(mobile_sitemap())
  expect_identical(nrow(out), 0L)
  # And no hreflang check says that it had something to look at.
  rows <- evidence_rows(findings_manifest(out)$rulesets[[1L]]$evidence)
  stages <- rows[rows$stage %in% check_stage_groups$hreflang, ]
  expect_gt(nrow(stages), 0L)
  expect_identical(unique(stages$state), "excluded")
  expect_identical(unique(stages$reason), "No hreflang links")
  # The page check agrees.
  alternates <- read_sitemap(mobile_sitemap())$alternates
  expect_identical(
    page_hreflang_declared_set(alternates[[1L]], "https://www.a.test/1"),
    character()
  )
})
