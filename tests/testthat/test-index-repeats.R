# A sitemap that an index leads to twice (#154), and what counts towards the
# limit on sitemaps (#151).

skip_on_cran()

skip_if_not_installed("httr2")

rep_root <- "https://a.test/root.xml"
rep_url <- function(path) paste0("https://a.test/", path)
rep_index <- function(...) net_answer(index_xml(...), "application/xml")
rep_audit <- function(...) suppressWarnings(audit_sitemap(rep_root, ...))
# Both ways of fetching the children give the same (ADR-008), but for the times.
rep_audits <- function(...) {
  one <- rep_audit(...)
  many <- rep_audit(..., max_active = 4)
  many$sources$timing <- one$sources$timing
  expect_equal(many, one, ignore_attr = TRUE)
  one
}

test_that("a redirect to a sitemap that is listed too is no cycle", {
  old <- rep_url("old.xml")
  leaf <- rep_url("u.xml")
  for (listed in list(c(old, leaf), c(leaf, old))) {
    net <- scripted_net(stats::setNames(
      list(rep_index(listed), net_moved(leaf), net_sitemap(rep_url("1"))),
      c(rep_root, old, leaf)
    ))
    audit <- rep_audit()
    expect_identical(sum(net$asked() == leaf), 1L)
    expect_identical(audit_urls(audit)$loc, rep_url("1"))
    # Nothing is wrong with it.
    expect_false(any(grepl("^INDEX_", audit_findings(audit)$code)))
    expect_identical(nrow(audit_problems(audit)), 0L)
    tree <- audit_tree(audit)
    expect_identical(tree$sitemap_url, c(leaf, listed[[2L]]))
    expect_identical(tree$status, c("accepted", "accepted"))
    expect_identical(tree$reason, c(NA, "already-read"))
    rep_audits()
  }
})

test_that("two indexes below one that list the same sitemap are no cycle", {
  net <- scripted_net(stats::setNames(
    list(
      rep_index(rep_url(c("i.xml", "j.xml"))),
      rep_index(rep_url("u.xml")),
      rep_index(rep_url("u.xml")),
      net_sitemap(rep_url("1"))
    ),
    c(rep_root, rep_url(c("i.xml", "j.xml", "u.xml")))
  ))
  audit <- rep_audits()
  expect_false("INDEX_CYCLE_DETECTED" %in% audit_findings(audit)$code)
  tree <- audit_tree(audit)
  below <- tree[tree$parent_sitemap == rep_url("j.xml"), ]
  expect_identical(below$reason, "already-read")
})

test_that("an address above the index is a cycle, also behind a redirect", {
  back <- rep_url("back.xml")
  nested <- rep_url("i.xml")
  for (to in c(rep_root, nested)) {
    net <- scripted_net(stats::setNames(
      list(
        rep_index(nested),
        rep_index(c(back, rep_url("u.xml"))),
        net_moved(to),
        net_sitemap(rep_url("1"))
      ),
      c(rep_root, nested, back, rep_url("u.xml"))
    ))
    audit <- rep_audits()
    expect_identical(audit_urls(audit)$loc, rep_url("1"))
    findings <- audit_findings(audit)
    expect_identical(nrow(found(findings, "INDEX_CYCLE_DETECTED")), 1L)
    tree <- audit_tree(audit)
    at <- tree[tree$sitemap_url == back, ]
    expect_identical(c(at$status, at$reason), c("rejected", "cycle"))
  }
})

test_that("a sitemap that redirects to itself ends at the redirect limit", {
  loop <- rep_url("loop.xml")
  scripted_net(stats::setNames(
    list(rep_index(loop), net_moved(loop)),
    c(rep_root, loop)
  ))
  findings <- audit_findings(rep_audits())
  expect_true("FETCH_REDIRECT_LIMIT" %in% findings$code)
  expect_false(any(findings$code == "INDEX_CYCLE_DETECTED"))
})

test_that("a redirect that is cut off notes no header of its later hops", {
  # Both ways, the site of `far` is named once: for the sitemap that is read.
  far <- "https://far.test/u.xml"
  via <- "https://via.test/old.xml"
  scripted_net(stats::setNames(
    list(
      rep_index(c(far, via)),
      net_moved(rep_url("u.xml")),
      net_moved(rep_url("u.xml")),
      net_sitemap(rep_url("1"))
    ),
    c(rep_root, far, via, rep_url("u.xml"))
  ))
  policy <- request_policy(headers = list("X-Key" = "s3cret"))
  audit <- rep_audits(policy = policy)
  held <- found(audit_findings(audit), "FETCH_HEADER_HELD_BACK")
  expect_setequal(
    held$subject_ref,
    paste0(
      c("https://a.test", "https://far.test", "https://via.test"),
      "#report:held-back-headers"
    )
  )
})

test_that("a sitemap that gives no answer counts towards the limit (#151)", {
  children <- sprintf("https://dead.test/%d.xml", 1:30)
  routes <- stats::setNames(list(rep_index(children)), rep_root)
  limits <- index_limits(max_total_sitemaps = 10)
  net <- scripted_net(routes)
  audit <- rep_audit(index_limits = limits)
  expect_length(net$asked("dead.test"), 10L)
  limit <- found(audit_findings(audit), "INDEX_TOTAL_SITEMAPS_EXCEEDED")
  expect_match(limit$message, "10 sitemaps requested", fixed = TRUE)
  rep_audits(index_limits = limits)

  # Below several indexes, too.
  nested <- rep_url(sprintf("i%d.xml", 1:3))
  net <- scripted_net(c(
    stats::setNames(list(rep_index(nested)), rep_root),
    stats::setNames(rep(list(rep_index(children[1:5])), 3L), nested)
  ))
  rep_audit(index_limits = index_limits(max_total_sitemaps = 4))
  # The root index itself is not counted, and i1.xml is.
  expect_length(net$asked(), 5L)
})

test_that("children that need no request do not hit the limit", {
  a <- rep_url("a.xml")
  n <- rep_url("n.xml")
  scripted_net(stats::setNames(
    list(rep_index(a, n), net_sitemap(rep_url("1")), rep_index(rep_root, a)),
    c(rep_root, a, n)
  ))
  # Two requests, and then a cycle and a repeat.
  audit <- rep_audits(index_limits = index_limits(max_total_sitemaps = 2))
  codes <- audit_findings(audit)$code
  expect_false("INDEX_TOTAL_SITEMAPS_EXCEEDED" %in% codes)
  expect_true("INDEX_CYCLE_DETECTED" %in% codes)
  expect_true("already-read" %in% audit_tree(audit)$reason)
})

test_that("the redirect limit goes before what is known", {
  a <- rep_url("a.xml")
  b <- rep_url("b.xml")
  scripted_net(stats::setNames(
    list(rep_index(a, b), net_sitemap(rep_url("1")), net_moved(a)),
    c(rep_root, a, b)
  ))
  audit <- rep_audits(limits = fetch_limits(max_redirects = 0))
  expect_true("FETCH_REDIRECT_LIMIT" %in% audit_findings(audit)$code)
  expect_false("already-read" %in% audit_tree(audit)$reason)
})

test_that("too many redirects to a sitemap that is read are still an error", {
  a <- rep_url("a.xml")
  hops <- rep_url(sprintf("h%d.xml", 1:11))
  routes <- stats::setNames(
    c(
      list(net_sitemap(rep_url("1"))),
      lapply(c(hops[-1L], a), net_moved)
    ),
    c(a, hops)
  )
  scripted_net(c(
    stats::setNames(list(rep_index(a, hops[[1L]])), rep_root),
    routes
  ))
  audit <- rep_audits()
  chain <- found(audit_findings(audit), "FETCH_REDIRECT_LIMIT")
  expect_identical(chain$subject_ref, hops[[1L]])
  expect_match(chain$message, "after 11 redirects", fixed = TRUE)
  # And for one that robots.txt names.
  scripted_net(c(
    list(
      "https://a.test/robots.txt" = net_robots(
        paste("Sitemap:", c(a, hops[[1L]]))
      )
    ),
    routes
  ))
  audit <- suppressWarnings(audit_sitemap(
    "https://a.test",
    from = "root",
    use_known_paths = FALSE
  ))
  chain <- found(audit_findings(audit), "FETCH_REDIRECT_LIMIT")
  expect_identical(chain$subject_ref, hops[[1L]])
})
