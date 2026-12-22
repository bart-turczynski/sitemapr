test_that("engine format checks use each parsed child once", {
  root <- "https://example.com/index.xml"
  rss <- "https://example.com/one.txt"
  atom <- "https://example.com/two"
  xml <- "https://example.com/three.rss"
  txt <- "https://example.com/four.atom"
  unknown <- "https://example.com/unknown"
  bodies <- list()
  bodies[[root]] <- index_xml(rss, rss, atom, xml, txt, unknown)
  bodies[[rss]] <- paste(
    readLines(test_path("fixtures", "feed-rss2.xml"), encoding = "UTF-8"),
    collapse = "\n"
  )
  bodies[[atom]] <- '<feed xmlns="http://purl.org/atom/ns#"/>'
  bodies[[xml]] <- urlset_xml("https://example.com/page")
  bodies[[txt]] <- "https://example.com/other\n"
  bodies[[unknown]] <- '<feed xmlns="urn:unknown"/>'
  seen <- local_index_server(bodies)

  for (engine in sitemap_rulesets()) {
    seen$urls <- character()
    out <- validate_sitemap_ruleset(root, engine)
    expect_identical(seen$urls, names(bodies))
    expect_equal(sum(out$code == "UNSUPPORTED_FEED"), 1L)
    fmt <- out[out$code == "ENGINE_UNSUPPORTED_SITEMAP_FORMAT", ]
    if (engine == "yandex") {
      expect_identical(nrow(fmt), 2L)
      expect_setequal(fmt$subject_ref, c(rss, atom))
      expect_true(all(fmt$subject_type == "source"))
      expect_true(all(fmt$severity == "error"))
      expect_true(all(fmt$layer == "classification"))
      expect_true(all(fmt$provenance == "documented"))
      expect_true(all(fmt$ruleset == engine))
      expect_identical(
        fmt$context,
        rep(list(unclass(ruleset_context_for_child())), 2L)
      )
      dialects <- vapply(fmt$evidence, `[[`, character(1L), "excerpt")
      expect_identical(dialects[fmt$subject_ref == rss], "rss2.0")
      expect_identical(dialects[fmt$subject_ref == atom], "atom0.3")
      expect_true("PROTOCOL_LASTMOD_INVALID" %in% out$code)
    } else {
      expect_identical(nrow(fmt), 0L)
    }
  }

  # Submitting a child directly too must not duplicate its format finding.
  batch <- validate_sitemap_ruleset(c(root, rss), "yandex")
  refs <- batch$subject_ref[batch$code == "ENGINE_UNSUPPORTED_SITEMAP_FORMAT"]
  expect_identical(sort(refs), sort(c(rss, atom)))
})

test_that("a redirected gzip feed with no entries uses its final source", {
  skip_if_not_installed("httr2")
  root <- "https://example.com/index.xml"
  child <- "https://example.com/child"
  final <- "https://example.com/final"
  feed <- '<feed xmlns="http://www.w3.org/2005/Atom"/>'
  path <- withr::local_tempfile()
  con <- gzfile(path, "wb")
  writeBin(charToRaw(feed), con)
  close(con)
  gz <- readBin(path, "raw", n = file.size(path))
  httr2::local_mocked_responses(function(req) {
    if (req$url == child) {
      return(httr2::response(
        status_code = 302,
        url = child,
        headers = list(Location = final)
      ))
    }
    body <- if (req$url == root) {
      charToRaw(index_xml(child))
    } else {
      gz
    }
    httr2::response(status_code = 200, url = req$url, body = body)
  })
  parent <- ruleset_context(
    submission_channel = "search_console_api",
    property_scope = "https://example.com/",
    authority_evidence = "verified_property_set"
  )
  out <- validate_sitemap_ruleset(root, "yandex", context = parent)
  fmt <- out[out$code == "ENGINE_UNSUPPORTED_SITEMAP_FORMAT", ]
  expect_identical(fmt$subject_ref, final)
  expect_identical(fmt$context, list(unclass(ruleset_context_for_child())))
  expect_match(fmt$message, "atom1.0", fixed = TRUE)

  # A separate submission supplies evidence for the feed itself.
  for (inputs in list(c(root, final), c(final, root))) {
    batch <- validate_sitemap_ruleset(inputs, "yandex", context = parent)
    fmt <- batch[batch$code == "ENGINE_UNSUPPORTED_SITEMAP_FORMAT", ]
    expect_identical(fmt$subject_ref, final)
    expect_identical(fmt$context, list(unclass(parent)))
  }
})
