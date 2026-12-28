# One outcome per index child, and what is derived from it (#65).

outcome_root <- "https://ex.com/index.xml"
outcome_child <- "https://ex.com/child.xml"

outcome_condition <- function(class, message = "why") {
  tryCatch(rlang::abort(message, class = class), error = identity)
}

# A valid outcome of every kind, with the detail its message and finding need.
sample_outcomes <- function() {
  acc <- new.env()
  acc$outcomes <- new_entries()
  child <- index_child(outcome_child, outcome_root, 1L)
  index <- index_child(NA_character_, outcome_root, 1L)
  final <- "https://ex.com/final.xml"
  add <- function(...) record_outcome(acc, ...)

  add("accepted", child, final, page_count = 2L, gzip = FALSE)
  add("nested", child, final, page_count = 3L, gzip = TRUE)
  add("cycle", child)
  add("depth-exceeded", child, max_depth = 1L)
  add("child-cap", index, listed = 9L, max_children = 2L)
  add("too-many-entries", index, listed = 9L, limit = 8L)
  add("sitemap-budget", index, fetched = 4L, max_total_sitemaps = 4)
  add(
    "url-budget",
    child,
    final,
    page_count = 5L,
    gzip = FALSE,
    gathered = 6L,
    max_total_urls = 10
  )
  bad <- "<sitemapindex xmlns='http://www.sitemaps.org/schemas/sitemap/0.9'>%s"
  doc <- function(entry) {
    read_sitemap_xml(charToRaw(paste0(sprintf(bad, entry), "</sitemapindex>")))
  }
  ok <- "<sitemap><loc>https://ex.com/a.xml</loc></sitemap>"
  add(
    "missing-loc",
    index,
    docs = list(full = doc(paste0(ok, "<sitemap/>")), stripped = doc(ok))
  )
  add("hidden-loc", index)
  add(
    "refused",
    child,
    reason_code = "private",
    refusal = "private; host ex.com at 10.0.0.1"
  )
  add("timeout", child)
  add("too-large", child)
  add("redirect-limit", child, max_redirects = 20L, chain = c("a", "b", "a"))
  add("fetch-failed", child)
  add("http-error", child, final, http_status = 500L)
  add("not-well-formed", child, final, cause = "bad XML")
  add("unsupported-root", child, final, cause = "foo")
  add("other-format", child, final, cause = "empty")
  add("html-page", child, final, cause = NULL)
  add("malformed-gzip", child, final, cause = "bad gzip")
  text <- outcome_condition("sitemapr_text_parse_error")
  add("undecodable-text", child, final, cause = text)
  ceiling <- outcome_condition("sitemapr_decompression_limit")
  add("inflated-too-big", child, final, cause = ceiling)
  add("unsupported-feed", child, final, cause = NULL)
  add("unparseable", child, final, cause = NULL)
  entry_list(acc$outcomes)
}

test_that("every kind of outcome has one row in each table", {
  expect_identical(index_outcome_rules$kind, index_outcome_kinds$kind)
  expect_identical(anyDuplicated(index_outcome_kinds$kind), 0L)
  # The sample below covers every kind, so a new one must be added to it.
  expect_identical(
    outcome_field(sample_outcomes(), "kind"),
    index_outcome_kinds$kind
  )
})

test_that("the finding of each kind is the one the table gives", {
  for (outcome in sample_outcomes()) {
    kind <- outcome$kind
    rule <- index_outcome_rules[index_outcome_rules$kind == kind, ]
    f <- index_outcome_findings(list(outcome), outcome_root)
    if (is.na(rule$code)) {
      expect_identical(nrow(f), 0L, label = kind)
      next
    }
    expect_identical(f$code, rule$code, label = kind)
    expect_identical(f$severity, rule$severity, label = kind)
    if (rule$about != "index") {
      expect_identical(f$subject_type, rule$about, label = kind)
    }
  }
})

test_that("a failed fetch has the code a submitted sitemap gets", {
  classes <- c(
    "sitemapr_timeout",
    "sitemapr_body_ceiling",
    "sitemapr_decompression_limit",
    "sitemapr_redirect_limit",
    "other_error"
  )
  for (class in classes) {
    cnd <- outcome_condition(class)
    rule <- index_outcome_rules$kind == fetch_failure_kind(cnd)
    expect_identical(index_outcome_rules$code[rule], fetch_failure_code(cnd))
  }
})

test_that("problems and tree rows follow the outcomes' order and table", {
  outcomes <- sample_outcomes()
  kinds <- index_outcome_kinds
  problems <- index_outcome_problems(outcomes)
  expect_identical(
    as.character(problems$category),
    kinds$category[!is.na(kinds$category)]
  )
  expect_false(anyNA(problems$message))
  tree <- index_outcome_tree(outcomes)
  expect_identical(tree$status, kinds$status[!is.na(kinds$status)])
  expect_identical(tree$reason, kinds$reason[!is.na(kinds$status)])
  # A page count belongs to a child that was read.
  expect_identical(
    tree$page_count[!is.na(tree$page_count)],
    c(2L, 3L, 5L)
  )
})

test_that("no outcomes give empty tables", {
  expect_identical(index_outcome_problems(list()), empty_problems())
  expect_identical(index_outcome_tree(list()), empty_sitemap_tree())
  expect_identical(
    index_outcome_findings(list(), outcome_root),
    empty_findings()
  )
})

test_that("a limit that cut the expansion short is named, budgets first", {
  outcomes <- sample_outcomes()
  expect_identical(
    index_truncation_codes(outcomes),
    c(
      "INDEX_TOTAL_SITEMAPS_EXCEEDED",
      "INDEX_TOTAL_URLS_EXCEEDED",
      "INDEX_CHILD_COUNT_EXCEEDED"
    )
  )
  expect_identical(index_truncation_codes(list()), character(0))
})

test_that("an unknown kind is refused when it is recorded", {
  acc <- new.env()
  child <- index_child(outcome_child, outcome_root, 1L)
  expect_error(record_outcome(acc, "vanished", child))
})

test_that("entries come back in the order they were added", {
  entries <- new_entries()
  expect_identical(entry_list(entries), list())
  # Past 9, where a sort by name would differ, and past 1e5, which
  # as.character() writes as "1e+05" for a double.
  entries$n <- 99998L
  for (i in 99999:100001) {
    add_entry(entries, list(i))
  }
  expect_identical(entries$n, 100001L)
  expect_identical(entries[["100000"]], list(100000L))
  entries <- new_entries()
  for (i in 1:12) {
    add_entry(entries, i)
  }
  expect_identical(entry_list(entries), as.list(1:12))
})

test_that("an index over the protocol's limit is told so if all is read", {
  # 50,000 entries in the protocol, and three here.
  withr::local_options(sitemapr.max_url_count = 3L)
  code <- "INDEX_CHILD_COUNT_EXCEEDED"
  urls <- sprintf("https://a.test/%s.xml", c("a", "b", "c", "a"))
  serve <- function(locs) {
    listed <- unique(locs)
    routes <- lapply(listed, function(url) net_sitemap(file.path(url, "1")))
    names(routes) <- listed
    routes[["https://a.test/i.xml"]] <- net_answer(
      index_xml(locs),
      "application/xml"
    )
    scripted_net(routes, env = parent.frame())
  }
  serve(urls)
  audit <- audit_sitemap("https://a.test/i.xml")
  finding <- found(audit_findings(audit), code)
  expect_identical(finding$severity, "error")
  expect_match(finding$message, "has 4 entries; the protocol limit is 3")
  # All of it was read.
  expect_identical(nrow(audit_urls(audit)), 3L)
  told <- audit_problems(audit)$message
  expect_false(any(grepl("entries", told, fixed = TRUE)))
  serve(urls[1:3])
  audit <- audit_sitemap("https://a.test/i.xml")
  expect_identical(nrow(found(audit_findings(audit), code)), 0L)
  # A lower limit of the caller hides nothing: the two are told apart.
  serve(urls)
  limits <- index_limits(max_children = 2L)
  audit <- audit_sitemap("https://a.test/i.xml", index_limits = limits)
  told <- found(audit_findings(audit), code)$message
  expect_length(told, 2L)
  expect_match(told, "has 4 entries; the protocol limit is 3", all = FALSE)
  expect_match(told, "expanding the first 2 (cap)", fixed = TRUE, all = FALSE)
  # Offline, nothing below the index is read, but its entries are counted.
  file <- withr::local_tempfile(fileext = ".xml")
  writeLines(index_xml(urls), file)
  findings <- validate_sitemap(file, offline = TRUE)
  expect_match(found(findings, code)$message, "has 4 entries")
})
