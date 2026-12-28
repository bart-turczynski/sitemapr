skip_on_cran()

coverage_site <- "https://example.com/"
coverage_index <- paste0(coverage_site, "index.xml")
coverage_children <- paste0(coverage_site, c("a.xml", "b.xml"))

coverage_xml <- function(root, entry, loc) {
  paste0(
    "<",
    root,
    ' xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">',
    paste0(
      "<",
      entry,
      "><loc>",
      loc,
      "</loc></",
      entry,
      ">",
      recycle0 = TRUE,
      collapse = ""
    ),
    "</",
    root,
    ">"
  )
}

coverage_capture <- function(
  a = c("one", "both", "twice", "twice"),
  b = c("two", "both"),
  children = coverage_children,
  root = coverage_index,
  coverage = TRUE,
  transform_xml = identity,
  ...
) {
  skip_if_not_installed("httr2")
  mock <- function(req) {
    if (identical(req$url, coverage_index)) {
      body <- coverage_xml("sitemapindex", "sitemap", children)
    } else {
      pages <- list(a, b)[[match(req$url, coverage_children)]]
      if (is.null(pages)) {
        return(httr2::response(status_code = 404L, url = req$url))
      }
      body <- coverage_xml(
        "urlset",
        "url",
        paste0(coverage_site, pages, recycle0 = TRUE)
      )
    }
    httr2::response(
      status_code = 200L,
      url = req$url,
      body = charToRaw(transform_xml(body)),
      headers = list("Content-Type" = "application/xml")
    )
  }
  httr2::local_mocked_responses(mock)
  audit_sitemap(root, coverage = coverage, ...)
}

coverage_diff <- function(old, new) {
  compare_sitemap_audits(old, new, coverage = TRUE)
}

test_that("coverage is opt-in and does not change component semantics", {
  old <- coverage_capture()
  new <- coverage_capture(a = "twice")
  plain <- compare_sitemap_audits(old, new)
  expect_named(plain, c("components", "unlisted", "settings", "rulesets"))
  expect_identical(plain, compare_sitemap_audits(old, new, coverage = FALSE))
  d <- coverage_diff(old, new)
  expect_identical(plain$components, d$components)
  expect_identical(summary(plain), summary(d))
  expect_identical(audit_unchanged(plain), audit_unchanged(d))
  expect_false(audit_unchanged(d))
  expect_identical(d$coverage$comparison, "comparable")
  expect_identical(
    d$missing_urls,
    tibble::tibble(
      source_sitemap = rep(coverage_children[1L], 3L),
      loc = paste0(coverage_site, c("both", "one", "twice")),
      old_count = c(1L, 1L, 2L),
      new_count = c(0L, 0L, 1L),
      status = c("absent_from_source", "confirmed_absent", "fewer_occurrences")
    )
  )
  fewer <- coverage_diff(old, coverage_capture(a = c("one", "both", "twice")))
  expect_identical(
    fewer$components$urls$removed$loc,
    paste0(coverage_site, "twice")
  )
  expect_identical(fewer$missing_urls$status, "fewer_occurrences")
})

test_that("a discovered index also reconciles its declared child count", {
  capture <- function(a) {
    coverage_capture(
      a = a,
      root = coverage_site,
      from = "root",
      use_known_paths = FALSE,
      robots_txt = paste("Sitemap:", coverage_index)
    )
  }
  old <- capture(c("one", "two"))
  new <- capture("two")
  expect_identical(
    coverage_diff(old, new)$missing_urls$status,
    "confirmed_absent"
  )
  new$tree$page_count[new$tree$depth == 0L] <- 3L
  expect_identical(coverage_diff(old, new)$coverage$new, "incomplete")
})

test_that("empty accepted children confirm all copies missing by source", {
  old <- coverage_capture()
  new <- coverage_capture(a = character(), b = character())
  d <- coverage_diff(old, new)
  expect_identical(d$coverage$new, "complete")
  expect_identical(d$missing_urls$status, rep("confirmed_absent", 5L))
  expect_equal(sum(d$missing_urls$old_count), nrow(old$urls))
  both <- d$missing_urls$loc == paste0(coverage_site, "both")
  expect_identical(d$missing_urls$source_sitemap[both], coverage_children)
})

test_that("source counts ignore timing and order, including repeated URLs", {
  old <- coverage_capture()
  same <- coverage_diff(old, old)
  expect_true(audit_unchanged(same))
  expect_equal(nrow(same$missing_urls), 0L)
  reverse <- function(x) {
    for (nm in names(x)) {
      x[[nm]] <- x[[nm]][rev(seq_len(nrow(x[[nm]]))), , drop = FALSE]
    }
    checks <- findings_source_checks(x$findings)
    checks <- checks[rev(seq_len(nrow(checks))), ]
    x$findings <- edit_manifest(x$findings, "checks", checks)
    x$sources$timing <- x$sources$timing + 100
    x
  }
  shuffled <- reverse(old)
  expect_identical(coverage_diff(old, shuffled)$missing_urls, same$missing_urls)
  new <- coverage_capture(a = "twice", children = rev(coverage_children))
  d <- coverage_diff(old, new)
  reordered <- coverage_diff(shuffled, reverse(new))
  expect_identical(reordered$coverage, d$coverage)
  expect_identical(reordered$missing_urls, d$missing_urls)
  unique <- coverage_capture(a = "one", b = "two")
  expect_true(audit_unchanged(coverage_diff(unique, reverse(unique))))
})

expect_unobserved <- function(old, new, state) {
  d <- coverage_diff(old, new)
  expect_identical(d$coverage$new, state)
  expect_gt(nrow(d$missing_urls), 0L)
  expect_true(all(d$missing_urls$status == "unobserved"))
}

test_that("no sibling proves completeness through failure or a budget stop", {
  old <- coverage_capture()
  expect_warning(failed <- coverage_capture(a = "twice", b = NULL), "HTTP 404")
  expect_unobserved(old, failed, "failed")
  expect_unobserved(old, coverage_capture(collect = FALSE), "streamed")
  for (limits in list(
    index_limits(max_total_sitemaps = 1L),
    index_limits(max_children = 1L),
    index_limits(max_total_urls = 2L)
  )) {
    limited <- coverage_capture(a = "twice", index_limits = limits)
    expect_unobserved(old, limited, "truncated")
    reverse <- coverage_diff(limited, coverage_capture(a = "other"))
    expect_identical(reverse$coverage$old, "truncated")
    expect_identical(reverse$missing_urls$status, "unobserved")
  }
})

test_that("missing evidence on either side cannot establish absence", {
  old <- coverage_capture()
  new <- coverage_capture(b = "both")
  legacy <- function(x) {
    x$findings <- edit_manifest(x$findings, "checks", NULL)
    x
  }
  expect_unobserved(old, legacy(new), "unknown")
  expect_unobserved(legacy(old), legacy(new), "unknown")
  expect_unobserved(legacy(old), new, "complete")
  partial <- new
  checks <- findings_source_checks(new$findings)[-1L, ]
  partial$findings <- edit_manifest(new$findings, "checks", checks)
  expect_unobserved(old, partial, "unknown")
  partial <- old
  partial$urls <- old$urls[-1L, ]
  expect_unobserved(old, partial, "incomplete")
  partial <- new
  partial$tree <- new$tree[-1L, ]
  expect_unobserved(old, partial, "unknown")
  direct <- coverage_capture(b = "both", root = coverage_children)
  expect_unobserved(old, direct, "unknown")
})

test_that("lineage must be unique and comparable across complete captures", {
  old <- coverage_capture()
  new <- coverage_capture(children = coverage_children[1L])
  d <- coverage_diff(old, new)
  expect_identical(d$coverage$comparison, "ambiguous")
  expect_true(all(d$missing_urls$status == "unobserved"))
  partial <- coverage_capture(a = "twice")
  partial$tree$parent_sitemap[1L] <- "other"
  expect_unobserved(old, partial, "ambiguous")
  partial <- coverage_capture(a = "twice")
  partial$urls$source_sitemap[1L] <- NA_character_
  expect_unobserved(old, partial, "ambiguous")
  fetch <- sitemapr_test_internal("fetch_child_source")
  local_mocked_bindings(fetch_child_source = function(...) {
    result <- fetch(...)
    result$final_url <- paste0(coverage_site, "same.xml")
    result
  })
  expect_unobserved(old, coverage_capture(), "ambiguous")
})

test_that("partial and empty containers stay usable without a transport", {
  x <- sitemap_audit()
  expect_equal(nrow(coverage_diff(x, x)$missing_urls), 0L)
  expect_error(compare_sitemap_audits(x, x, NA), class = "sitemapr_bad_input")
  old <- sitemap_audit(urls = sitemap_rows(c("a", "a", "<NA>", NA)))
  expect_unobserved(old, x, "unknown")
  expect_identical(coverage_diff(old, x)$missing_urls$old_count, c(1L, 2L, 1L))
})

test_that("rule evidence without capture evidence cannot prove absence", {
  old <- coverage_capture()
  plain <- coverage_capture(coverage = FALSE)
  expect_null(attr(plain, "url_coverage"))
  expect_named(attributes(plain), c("names", "class"))
  expect_identical(old$findings, plain$findings)
  expect_identical(old$urls, plain$urls)
  expect_true(audit_unchanged(coverage_diff(old, plain)))
  expect_unobserved(
    old,
    coverage_capture(a = "one", coverage = FALSE),
    "unknown"
  )
  expect_error(
    audit_sitemap(coverage_index, coverage = NA),
    class = "sitemapr_bad_input"
  )
})

test_that("ambiguous XML extraction blocks confirmation despite equal counts", {
  old <- coverage_capture(a = c("one", "two"))
  new <- coverage_capture(a = "two</loc><loc>https://example.com/one")
  expect_unobserved(old, new, "incomplete")
  index <- paste0(coverage_children[1L], "</loc><loc>", coverage_children[2L])
  expect_unobserved(old, coverage_capture(children = index), "incomplete")
})

test_that("skipped wrappers cannot prove absence with matching counts", {
  capture <- function(fragment, index) {
    end <- if (index) "</sitemapindex>" else "</urlset>"
    coverage_capture(
      a = "two",
      children = coverage_children[1L],
      transform_xml = function(xml) {
        sub(end, paste0(fragment, end), xml, fixed = TRUE)
      }
    )
  }
  old <- coverage_capture(a = c("one", "two"), children = coverage_children[1L])
  for (index in c(FALSE, TRUE)) {
    tag <- if (index) "sitemap" else "url"
    url <- if (index) coverage_children[2L] else paste0(coverage_site, "one")
    loc <- paste0("<loc>", url, "</loc>")
    for (fragment in c(
      sprintf('<%s xmlns="">%s</%s>', tag, loc, tag),
      sprintf('<x:%s xmlns:x="urn:other">%s</x:%s>', tag, loc, tag)
    )) {
      new <- capture(fragment, index)
      expect_identical(new$urls$loc, paste0(coverage_site, "two"))
      expect_equal(new$tree$page_count, 1L)
      expect_unobserved(old, new, "incomplete")
    }
    for (fragment in c(
      sprintf("<%s/>", tag),
      sprintf('<%s><x:loc xmlns:x="urn:other">%s</x:loc></%s>', tag, url, tag)
    )) {
      state <- if (index) "failed" else "incomplete"
      expect_unobserved(old, capture(fragment, index), state)
    }
    ext <- sprintf('<x:info xmlns:x="urn:other"><x:%s/></x:info>', tag)
    d <- coverage_diff(old, capture(ext, index))
    expect_identical(d$missing_urls$status, "confirmed_absent")
  }
})

test_that("coverage follows the parser's supported core namespaces", {
  old <- coverage_capture(a = c("one", "two"))
  core <- "http://www.sitemaps.org/schemas/sitemap/0.9"
  for (ns in c("", "urn:parent", core)) {
    new <- coverage_capture(
      a = "two",
      transform_xml = function(xml) {
        parent <- if (ns == "") "" else "urn:parent"
        xml <- sub(core, parent, xml, fixed = TRUE)
        gsub("<(url|sitemap)>", paste0('<\\1 xmlns="', ns, '">'), xml)
      }
    )
    d <- coverage_diff(old, new)
    expect_identical(d$missing_urls$status, "confirmed_absent")
  }
})

test_that("root discovery that a limit cut short cannot prove absence", {
  capture <- function(a) {
    coverage_capture(
      a = a,
      root = coverage_site,
      from = "root",
      use_known_paths = FALSE,
      robots_txt = paste("Sitemap:", coverage_children, collapse = "\n"),
      index_limits = index_limits(max_total_sitemaps = 1)
    )
  }
  old <- capture("one")
  new <- capture("two")
  expect_identical(new$tree$status, c("accepted", "rejected"))
  expect_unobserved(old, new, "truncated")
})

test_that("missing chains and inconsistent redirect endpoints are ambiguous", {
  old <- coverage_capture()
  new <- coverage_capture(a = "one")
  for (chain in list(
    character(),
    NA_character_,
    "other",
    c("wrong", coverage_index),
    c(coverage_index, "wrong")
  )) {
    old$sources$redirect_chain[[1L]] <- chain
    new$sources$redirect_chain[[1L]] <- chain
    expect_unobserved(old, new, "ambiguous")
    expect_identical(coverage_diff(old, new)$coverage$old, "ambiguous")
  }
})

test_that("a depth rejection is truncation even without a retained finding", {
  old <- coverage_capture()
  new <- coverage_capture(a = "one")
  new$tree$status[1L] <- "rejected"
  new$tree$reason[1L] <- "depth-exceeded"
  new$findings <- sitemap_audit()$findings
  expect_unobserved(old, new, "truncated")
})

test_that("an index read offline covers no URL, as its children are not read", {
  index <- op_file(op_index("a.xml"))
  audit <- audit_sitemap(index, coverage = TRUE, offline = TRUE)
  expect_identical(audit_capture_coverage(audit), "incomplete")
})
