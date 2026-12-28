# A call that starts at the root of a site reads each sitemap once (#150),
# whether robots.txt, a usual address or an index leads to it, and its limits
# hold for all of them together. The network is scripted (scripted_net()).

skip_on_cran()

skip_if_not_installed("httr2")

walk_site <- "https://a.test"
walk_url <- function(path) paste0("https://a.test/", path)
walk_routes <- function(...) {
  routes <- list(...)
  names(routes) <- walk_url(names(routes))
  c(routes, list("https://a.test" = net_answer("", status = 404L)))
}
walk_declares <- function(paths) net_robots(paste("Sitemap:", walk_url(paths)))
walk_index <- function(...) {
  net_answer(index_xml(walk_url(c(...))), "application/xml")
}
walk_pages <- function(...) net_sitemap(walk_url(c(...)))
walk_audit <- function(...) {
  suppressWarnings(audit_sitemap(walk_site, from = "root", ...))
}

walk_audit_bare <- function(...) {
  suppressWarnings(audit_sitemap("a.test", from = "root", ...))
}

# Three sitemaps of two pages each, below an index.
walk_children <- list(
  "c1.xml" = walk_pages("1", "2"),
  "c2.xml" = walk_pages("3", "4"),
  "c3.xml" = walk_pages("5", "6")
)

test_that("a usual address that redirects to a declared index adds nothing", {
  # WordPress: robots.txt names /wp-sitemap.xml, and /sitemap.xml leads there.
  net <- scripted_net(do.call(
    walk_routes,
    c(
      list(
        "robots.txt" = walk_declares("wp-sitemap.xml"),
        "sitemap.xml" = net_moved(walk_url("wp-sitemap.xml")),
        "wp-sitemap.xml" = walk_index(names(walk_children))
      ),
      walk_children
    )
  ))
  audit <- walk_audit()
  expect_identical(audit_urls(audit)$loc, walk_url(1:6))
  expect_identical(nrow(audit_sources(audit)), 4L)
  asked <- net$asked("[.]xml$")
  for (path in c("wp-sitemap.xml", names(walk_children))) {
    expect_identical(sum(asked == walk_url(path)), 1L, label = path)
  }
  tree <- audit_tree(audit)
  at <- tree[tree$sitemap_url == walk_url("sitemap.xml"), ]
  expect_identical(at$status, "accepted")
  expect_identical(at$reason, "already-read")
  expect_identical(at$page_count, NA_integer_)
  expect_identical(sum(tree$depth == 1L), 3L)
  expect_false(any(grepl("^INDEX_", audit_findings(audit)$code)))
  expect_identical(nrow(audit_problems(audit)), 0L)

  same <- suppressWarnings(discover_sitemaps(walk_site))
  expect_identical(same, tree, ignore_attr = "problems")
})

test_that("an index and its children in robots.txt are read once each", {
  children <- names(walk_children)
  for (declared in list(c("i.xml", children), c(children, "i.xml"))) {
    net <- scripted_net(do.call(
      walk_routes,
      c(
        list(
          "robots.txt" = walk_declares(declared),
          "i.xml" = walk_index(children)
        ),
        walk_children
      )
    ))
    audit <- walk_audit(use_known_paths = FALSE)
    expect_setequal(audit_urls(audit)$loc, walk_url(1:6))
    expect_identical(nrow(audit_urls(audit)), 6L)
    expect_setequal(net$asked("[.]xml$"), walk_url(declared))
    expect_length(net$asked("[.]xml$"), 4L)
    tree <- audit_tree(audit)
    # The declared ones have the counts, whatever robots.txt names first.
    top <- tree[tree$depth == 0L, ]
    expect_identical(top$sitemap_url, walk_url(declared))
    expect_identical(top$page_count, ifelse(declared == "i.xml", 3L, 2L))
    below <- tree[tree$depth == 1L, ]
    expect_identical(below$sitemap_url, walk_url(children))
    expect_identical(below$status, rep("accepted", 3L))
    expect_identical(below$reason, rep("already-read", 3L))
    # Nothing is wrong with such a robots.txt.
    expect_identical(nrow(audit_problems(audit)), 0L)
    expect_false(any(grepl("^INDEX_", audit_findings(audit)$code)))
    checks <- attr(audit_findings(audit), "source_checks")
    expect_false(anyDuplicated(checks[c("source", "code")]) > 0L)
    same <- discover_sitemaps(walk_site, use_known_paths = FALSE)
    expect_identical(same, tree, ignore_attr = "problems")
  }
})

test_that("a child that robots.txt names too and that fails is rejected", {
  net <- scripted_net(walk_routes(
    "robots.txt" = walk_declares(c("i.xml", "gone.xml")),
    "i.xml" = walk_index("gone.xml", "c1.xml"),
    "c1.xml" = walk_pages("1")
  ))
  audit <- walk_audit(use_known_paths = FALSE)
  expect_length(net$asked("gone.xml$"), 1L)
  tree <- audit_tree(audit)
  gone <- tree[tree$sitemap_url == walk_url("gone.xml"), ]
  expect_identical(gone$depth, 0:1)
  expect_identical(gone$status, rep("rejected", 2L))
  expect_identical(gone$reason, c("not-found", "http-error"))
  expect_identical(nrow(found(audit_findings(audit), "FETCH_FAILED")), 1L)
})

test_that("two indexes that list one sitemap read it once", {
  net <- scripted_net(walk_routes(
    "robots.txt" = walk_declares(c("i.xml", "j.xml")),
    "i.xml" = walk_index("c1.xml", "c2.xml"),
    "j.xml" = walk_index("old.xml", "c2.xml", "c3.xml"),
    "old.xml" = net_moved(walk_url("c1.xml")),
    "c1.xml" = walk_children[[1L]],
    "c2.xml" = walk_children[[2L]],
    "c3.xml" = walk_children[[3L]]
  ))
  for (max_active in c(1, 4)) {
    before <- length(net$asked())
    audit <- walk_audit(use_known_paths = FALSE, max_active = max_active)
    expect_identical(audit_urls(audit)$loc, walk_url(1:6))
    tree <- audit_tree(audit)
    expect_identical(
      tree$reason[tree$parent_sitemap %in% walk_url("j.xml")],
      c("already-read", "already-read", NA)
    )
    expect_identical(nrow(audit_problems(audit)), 0L)
    if (max_active == 1) {
      # robots.txt, two indexes, three sitemaps and the one that moved.
      expect_length(net$asked(), before + 7L)
      sequential <- audit
    }
  }
  # Side by side, a redirect may be followed before its target is known.
  expect_identical(audit$tree, sequential$tree)
  expect_identical(audit$sources$final_url, sequential$sources$final_url)
  expect_equal(audit$findings, sequential$findings, ignore_attr = TRUE)
})

test_that("robots.txt can declare more than 50 sitemaps", {
  paths <- sprintf("s%02d.xml", 1:60)
  routes <- stats::setNames(lapply(1:60, walk_pages), paths)
  net <- scripted_net(do.call(
    walk_routes,
    c(
      list("robots.txt" = walk_declares(paths)),
      routes,
      list("sitemap.txt" = net_answer(walk_url("t")))
    )
  ))
  audit <- walk_audit()
  expect_identical(audit_urls(audit)$loc, walk_url(c(1:60, "t")))
  expect_identical(sum(audit_tree(audit)$provenance == "robots"), 60L)
})

test_that("a limit that leaves declared sitemaps unread says how many", {
  paths <- sprintf("s%d.xml", 1:5)
  routes <- stats::setNames(lapply(1:5, walk_pages), paths)
  net <- scripted_net(do.call(
    walk_routes,
    c(list("robots.txt" = walk_declares(paths)), routes)
  ))
  audit <- walk_audit(index_limits = index_limits(max_total_sitemaps = 2))
  expect_identical(net$asked("s[0-9].xml$"), walk_url(paths[1:2]))
  expect_identical(audit_urls(audit)$loc, walk_url(1:2))
  tree <- audit_tree(audit)
  left <- tree[tree$sitemap_url %in% walk_url(paths[3:5]), ]
  expect_identical(left$status, rep("rejected", 3L))
  expect_identical(left$reason, rep("sitemap-budget", 3L))
  limit <- found(audit_findings(audit), "INDEX_TOTAL_SITEMAPS_EXCEEDED")
  expect_identical(nrow(limit), 1L)
  expect_identical(limit$subject_ref, "https://a.test#report:traversal-budget")
  expect_match(limit$message, "^3 of the 5 sitemaps")
  expect_match(limit$message, "max_total_sitemaps", fixed = TRUE)
  problems <- audit_problems(audit)
  expect_identical(problems$message, limit$message)
  expect_identical(problems$severity, "warning")
  expect_false("FETCH_FAILED" %in% audit_findings(audit)$code)
  # The four checks of the ones that were left are blocked.
  checks <- attr(audit_findings(audit), "source_checks")
  blocked <- checks[checks$state == "blocked", ]
  expect_setequal(blocked$source, walk_url(paths[3:5]))

  limited <- index_limits(max_total_sitemaps = 2)
  same <- discover_sitemaps(walk_site, index_limits = limited)
  expect_equal(same, tree, ignore_attr = "problems")
  expect_identical(attr(same, "problems")$message, limit$message)
})

test_that("the limit on rows holds for the whole site", {
  net <- scripted_net(do.call(
    walk_routes,
    c(
      list("robots.txt" = walk_declares(names(walk_children))),
      walk_children
    )
  ))
  audit <- walk_audit(
    index_limits = index_limits(max_total_urls = 3),
    use_known_paths = FALSE
  )
  expect_identical(audit_urls(audit)$loc, walk_url(1:2))
  expect_identical(net$asked("c[0-9].xml$"), walk_url(c("c1.xml", "c2.xml")))
  tree <- audit_tree(audit)
  expect_identical(tree$status, c("accepted", "rejected", "rejected"))
  expect_identical(tree$reason, c("robots", "url-budget", "url-budget"))
  expect_identical(tree$page_count, c(2L, 2L, NA))
  limit <- found(audit_findings(audit), "INDEX_TOTAL_URLS_EXCEEDED")
  expect_identical(nrow(limit), 1L)
  expect_match(limit$message, "^2 of the 3 sitemaps")
})

test_that("an index that uses up a limit leaves none for the next one", {
  net <- scripted_net(do.call(
    walk_routes,
    c(
      list(
        "robots.txt" = walk_declares(c("i.xml", "j.xml")),
        "i.xml" = walk_index("c1.xml", "c2.xml"),
        "j.xml" = walk_index("c3.xml")
      ),
      walk_children
    )
  ))
  audit <- walk_audit(index_limits = index_limits(max_total_sitemaps = 2))
  # What robots.txt names is read first, and an index counts too.
  expect_identical(
    net$asked("/[ijc][0-9]?[.]xml$"),
    walk_url(c("i.xml", "j.xml"))
  )
  limit <- found(audit_findings(audit), "INDEX_TOTAL_SITEMAPS_EXCEEDED")
  expect_setequal(
    limit$subject_ref,
    paste0(walk_url(c("i.xml", "j.xml")), "#report:traversal-budget")
  )
  # With one more, the first index gets it.
  limits <- index_limits(max_total_sitemaps = 3)
  audit <- walk_audit(index_limits = limits, use_known_paths = FALSE)
  expect_identical(audit_urls(audit)$loc, walk_url(1:2))
})

test_that("a comment after a sitemap's address is no part of it", {
  net <- scripted_net(walk_routes(
    "robots.txt" = net_robots(
      "Sitemap: https://a.test/s1.xml # main",
      "Sitemap: https://a.test/s2.xml#frag",
      "Sitemap: # none"
    ),
    "s1.xml" = walk_pages("1"),
    "s2.xml" = walk_pages("2")
  ))
  expect_no_warning(
    audit <- audit_sitemap(walk_site, from = "root", use_known_paths = FALSE)
  )
  expect_identical(net$asked("xml"), walk_url(c("s1.xml", "s2.xml")))
  expect_identical(audit_urls(audit)$loc, walk_url(1:2))
  expect_false("FETCH_FAILED" %in% audit_findings(audit)$code)
})

test_that("a bare host that answers over http alone is read over http", {
  dead <- function(...) rlang::abort("no TLS", class = "httr2_failure")
  routes <- list(
    "https://a.test" = dead,
    "http://a.test/sitemap.xml" = net_sitemap("http://a.test/1"),
    "http://a.test" = net_answer("", status = 404L)
  )
  policy <- request_policy(auth = request_auth_bearer("s3cret"))
  for (use_robots in c(TRUE, FALSE)) {
    net <- scripted_net(routes)
    audit <- walk_audit_bare(use_robots = use_robots, policy = policy)
    expect_identical(audit_urls(audit)$loc, "http://a.test/1")
    tree <- audit_tree(audit)
    expect_true(all(startsWith(tree$sitemap_url, "http://")))
    expect_true(all(tree$reason[-1L] == "not-found"))
    # One request found out, and the login went to no http address.
    expect_length(net$asked("^https"), 1L)
    expect_identical(unique(net$log()$login[-1L]), NA_character_)
  }
  # An address with https is not read over http.
  net <- scripted_net(routes)
  audit <- walk_audit()
  expect_length(net$asked("^http:"), 0L)
  expect_identical(nrow(audit_urls(audit)), 0L)
  # Until something answers, each address is asked for over both.
  net <- scripted_net(list())
  tree <- audit_tree(walk_audit_bare())
  expect_length(net$asked("^https:"), nrow(tree) + 1L)
  expect_length(net$asked("^http:"), nrow(tree) + 1L)
})

# A site that gives no answer over https, whose /sitemap.xml has one page.
walk_http_only <- function(...) {
  c(
    list(...),
    list(
      "https://a.test" = function(...) {
        rlang::abort("no TLS", class = "httr2_failure")
      },
      "http://a.test/sitemap.xml" = net_sitemap("http://a.test/1"),
      "http://a.test" = net_answer("", status = 404L)
    )
  )
}

test_that("a robots.txt that never answers does not settle the scheme", {
  scripted_net(walk_http_only("http://a.test/robots.txt" = net_timeout()))
  audit <- walk_audit_bare()
  expect_identical(audit_urls(audit)$loc, "http://a.test/1")
  scripted_net(walk_http_only("http://a.test/robots.txt" = net_timeout()))
  tree <- suppressWarnings(discover_sitemaps("a.test"))
  expect_identical(tree$sitemap_url[[1L]], "http://a.test/sitemap.xml")
  expect_identical(tree$status[[1L]], "accepted")
})

test_that("a site on http is read once where a given robots.txt names it", {
  net <- scripted_net(walk_http_only())
  audit <- walk_audit_bare(robots_txt = "Sitemap: http://a.test/sitemap.xml")
  expect_length(net$asked("^http://a.test/sitemap.xml$"), 1L)
  expect_identical(audit_urls(audit)$loc, "http://a.test/1")
  tree <- audit_tree(audit)
  expect_false(anyDuplicated(tree$sitemap_url) > 0L)
  expect_true(all(startsWith(tree$sitemap_url, "http://")))
})

test_that("a site on http is found where a given robots.txt names https", {
  net <- scripted_net(walk_http_only())
  audit <- walk_audit_bare(robots_txt = "Sitemap: https://a.test/sitemap.xml")
  expect_length(net$asked("^http://a.test/sitemap.xml$"), 1L)
  expect_identical(audit_urls(audit)$loc, "http://a.test/1")
  tree <- audit_tree(audit)
  expect_identical(tree$sitemap_url[[1L]], "https://a.test/sitemap.xml")
  expect_identical(tree$status[[1L]], "rejected")
  expect_true(all(startsWith(tree$sitemap_url[-1L], "http://")))
})

test_that("a second row of a sitemap says that it could not be read", {
  bad <- net_answer("<urlset", "application/xml")
  routes <- walk_routes(
    "robots.txt" = walk_declares(c("i.xml", "gone.xml", "j.xml")),
    "i.xml" = walk_index("old.xml", "bad.xml", "n.xml"),
    "j.xml" = walk_index("bad2.xml"),
    "n.xml" = walk_index("lost.xml", "moved.xml"),
    "moved.xml" = net_moved(walk_url("lost.xml")),
    "old.xml" = net_moved(walk_url("gone.xml")),
    "bad.xml" = bad,
    "bad2.xml" = net_moved(walk_url("bad.xml"))
  )
  for (max_active in c(1, 4)) {
    scripted_net(routes)
    tree <- audit_tree(walk_audit(max_active = max_active))
    row <- function(path) {
      at <- tree[tree$sitemap_url == walk_url(path) & tree$depth > 0L, ]
      paste(at$status, at$reason)
    }
    # Under the address that gave the answer, as for one that is asked for.
    expect_identical(row("gone.xml"), "rejected http-error")
    expect_identical(row("lost.xml"), rep("rejected http-error", 2L))
    expect_identical(row("bad.xml"), rep("rejected unparseable", 2L))
  }
  # One that a limit left out was not read either.
  scripted_net(walk_routes(
    "robots.txt" = walk_declares(c("i.xml", "c1.xml")),
    "i.xml" = walk_index("old.xml"),
    "old.xml" = net_moved(walk_url("c1.xml"))
  ))
  tree <- discover_sitemaps(
    walk_site,
    use_known_paths = FALSE,
    index_limits = index_limits(max_total_sitemaps = 2)
  )
  expect_false(walk_url("old.xml") %in% tree$sitemap_url)
  expect_match(
    sitemap_problems(tree)$message,
    "1 sitemap that https://a.test/i.xml leads to",
    fixed = TRUE
  )
  # One that did not answer is not asked again.
  tries <- new.env()
  scripted_net(walk_routes(
    "robots.txt" = walk_declares(c("i.xml", "j.xml", "k.xml")),
    "i.xml" = walk_index("c1.xml"),
    "j.xml" = walk_index("c1.xml"),
    "k.xml" = walk_index("c1.xml"),
    "c1.xml" = function(...) {
      tries$n <- c(tries$n, 1L)
      if (length(tries$n) == 1L) net_timeout() else walk_pages("1")
    }
  ))
  tree <- audit_tree(walk_audit(use_known_paths = FALSE))
  at <- tree[tree$sitemap_url == walk_url("c1.xml"), ]
  expect_identical(at$status, rep("rejected", 3L))
  expect_identical(at$reason, rep("unfetchable", 3L))
  expect_length(tries$n, 1L)
})

test_that("indexes in robots.txt that lead to each other are a cycle", {
  sites <- list(
    list("i.xml" = walk_index("j.xml"), "j.xml" = walk_index("i.xml")),
    # Over a redirect, and over a nested index.
    list(
      "i.xml" = walk_index("old.xml"),
      "old.xml" = net_moved(walk_url("j.xml")),
      "j.xml" = walk_index("i.xml")
    ),
    list(
      "i.xml" = walk_index("n.xml"),
      "n.xml" = walk_index("j.xml"),
      "j.xml" = walk_index("i.xml")
    )
  )
  # Named where the way leads back to an index that was read earlier: in the
  # last one from n.xml, below i.xml, and from j.xml.
  back <- list("j.xml", "j.xml", c("i.xml", "j.xml"))
  for (k in seq_along(sites)) {
    site <- sites[[k]]
    routes <- c(
      list("robots.txt" = walk_declares(c("i.xml", "j.xml"))),
      site
    )
    scripted_net(do.call(walk_routes, routes))
    audit <- walk_audit(use_known_paths = FALSE)
    cycle <- found(audit_findings(audit), "INDEX_CYCLE_DETECTED")
    expect_setequal(sub("#.*$", "", cycle$subject_ref), walk_url(back[[k]]))
    expect_match(cycle$message, "/i.xml already visited", all = FALSE)
    expect_true("SITEMAP_INDEX_NESTED" %in% audit_findings(audit)$code)
  }
  # Over three, but not where the first one leads nowhere.
  scripted_net(walk_routes(
    "robots.txt" = walk_declares(c("i.xml", "j.xml", "k.xml")),
    "i.xml" = walk_index("j.xml"),
    "j.xml" = walk_index("k.xml"),
    "k.xml" = walk_index("i.xml")
  ))
  audit <- walk_audit(use_known_paths = FALSE)
  cycle <- found(audit_findings(audit), "INDEX_CYCLE_DETECTED")
  expect_match(cycle$subject_ref, "https://a.test/k.xml", fixed = TRUE)
  scripted_net(walk_routes(
    "robots.txt" = walk_declares(c("i.xml", "j.xml")),
    "i.xml" = walk_index("c1.xml"),
    "j.xml" = walk_index("i.xml"),
    "c1.xml" = walk_children[[1L]]
  ))
  audit <- walk_audit(use_known_paths = FALSE)
  expect_false("INDEX_CYCLE_DETECTED" %in% audit_findings(audit)$code)
})

test_that("a tree says which limit left children out", {
  scripted_net(do.call(
    walk_routes,
    c(list("i.xml" = walk_index(names(walk_children))), walk_children)
  ))
  limits <- index_limits(max_total_sitemaps = 2)
  tree <- discover_sitemaps(
    walk_url("i.xml"),
    from = "sitemap",
    index_limits = limits
  )
  expect_identical(nrow(tree), 3L)
  expect_match(
    sitemap_problems(tree)$message,
    "2 sitemaps requested",
    fixed = TRUE
  )
  tree <- discover_sitemaps_from_bytes(
    index_xml(walk_url(names(walk_children))),
    walk_url("i.xml"),
    index_limits = index_limits(max_children = 1L)
  )
  expect_identical(nrow(tree), 2L)
  expect_match(
    sitemap_problems(tree)$message,
    "expanding the first 1",
    fixed = TRUE
  )
  scripted_net(do.call(
    walk_routes,
    c(
      list(
        "robots.txt" = walk_declares("i.xml"),
        "i.xml" = walk_index(names(walk_children))
      ),
      walk_children
    )
  ))
  tree <- discover_sitemaps(walk_site, index_limits = limits)
  expect_match(
    sitemap_problems(tree)$message,
    "2 sitemaps requested",
    fixed = TRUE
  )
})

# Audit the site `routes` with robots.txt naming `declared` in this order and in
# the other, fetching one and several at a time. Each address is asked for once,
# and discover_sitemaps() gives the same tree. Returns the audits, one per
# order.
walk_both <- function(declared, routes, ...) {
  lapply(list(declared, rev(declared)), function(paths) {
    site <- do.call(
      walk_routes,
      c(list("robots.txt" = walk_declares(paths)), routes)
    )
    read <- function(max_active) {
      net <- scripted_net(site)
      audit <- walk_audit(use_known_paths = FALSE, max_active = max_active, ...)
      if (max_active == 1) {
        expect_false(anyDuplicated(net$asked()) > 0L)
      }
      audit
    }
    one <- read(1)
    many <- read(4)
    expect_identical(audit_tree(many), audit_tree(one))
    expect_identical(audit_urls(many), audit_urls(one))
    expect_equal(
      audit_findings(many),
      audit_findings(one),
      ignore_attr = TRUE
    )
    scripted_net(site)
    tree <- suppressWarnings(
      discover_sitemaps(walk_site, use_known_paths = FALSE, ...)
    )
    expect_identical(
      as.data.frame(tree),
      as.data.frame(audit_tree(one)),
      ignore_attr = TRUE
    )
    one
  })
}

test_that("redirects give the same rows in either order of robots.txt", {
  audits <- walk_both(
    c("i.xml", "old.xml", "c1.xml"),
    list(
      "i.xml" = walk_index("older.xml", "c2.xml"),
      "older.xml" = net_moved(walk_url("old.xml")),
      "old.xml" = net_moved(walk_url("c1.xml")),
      "c1.xml" = walk_children[[1L]],
      "c2.xml" = walk_children[[2L]]
    )
  )
  for (audit in audits) {
    expect_setequal(audit_urls(audit)$loc, walk_url(1:4))
    expect_identical(nrow(audit_urls(audit)), 4L)
    expect_false(any(grepl("^INDEX_", audit_findings(audit)$code)))
    tree <- audit_tree(audit)
    expect_identical(sum(tree$reason == "already-read", na.rm = TRUE), 2L)
    expect_true(all(tree$status == "accepted"))
  }
})

test_that("a declared address that leads to a declared 404 has its finding", {
  audits <- walk_both(
    c("old.xml", "gone.xml"),
    list("old.xml" = net_moved(walk_url("gone.xml")))
  )
  for (audit in audits) {
    expect_identical(audit_tree(audit)$status, rep("rejected", 2L))
    expect_identical(audit_tree(audit)$reason, rep("not-found", 2L))
    failed <- found(audit_findings(audit), "FETCH_FAILED")
    expect_setequal(failed$subject_ref, walk_url(c("old.xml", "gone.xml")))
  }
})

test_that("the depth limit leaves out the same in either order", {
  # c1.xml is one level below j.xml and two below i.xml.
  audits <- walk_both(
    c("i.xml", "j.xml"),
    list(
      "i.xml" = walk_index("n.xml"),
      "n.xml" = walk_index("c1.xml", "c2.xml"),
      "j.xml" = walk_index("c1.xml"),
      "c1.xml" = walk_children[[1L]],
      "c2.xml" = walk_children[[2L]]
    ),
    index_limits = index_limits(max_depth = 1)
  )
  for (audit in audits) {
    expect_identical(audit_urls(audit)$loc, walk_url(1:2))
    deep <- found(audit_findings(audit), "INDEX_DEPTH_EXCEEDED")
    expect_match(deep$message, "c2.xml", fixed = TRUE, all = FALSE)
  }
})

test_that("an index is read further where a shorter way leads to it", {
  # n.xml is two levels below i.xml, and one below it over the second entry.
  pages <- list(
    "i.xml" = walk_index("m.xml", "n.xml"),
    "m.xml" = walk_index("n.xml"),
    "n.xml" = walk_index("c1.xml"),
    "c1.xml" = walk_children[[1L]]
  )
  scripted_net(do.call(walk_routes, pages))
  limits <- index_limits(max_depth = 2)
  audit <- suppressWarnings(
    audit_sitemap(walk_url("i.xml"), index_limits = limits)
  )
  expect_identical(audit_urls(audit)$loc, walk_url(1:2))
  expect_false("INDEX_DEPTH_EXCEEDED" %in% audit_findings(audit)$code)
})

test_that("a limit that is just met leaves nothing out", {
  site <- c(list("i.xml" = walk_index(names(walk_children))), walk_children)
  over <- c("INDEX_TOTAL_SITEMAPS_EXCEEDED", "INDEX_TOTAL_URLS_EXCEEDED")
  # From the root, the index counts as a request too.
  cases <- list(
    list(limits = index_limits(max_total_sitemaps = 4), code = character(0)),
    list(limits = index_limits(max_total_sitemaps = 3), code = over[[1L]]),
    list(limits = index_limits(max_total_urls = 6), code = character(0)),
    list(limits = index_limits(max_total_urls = 5), code = over[[2L]])
  )
  for (case in cases) {
    audit <- walk_both("i.xml", site, index_limits = case$limits)[[1L]]
    codes <- audit_findings(audit)$code
    expect_identical(codes[codes %in% over], case$code)
    expect_identical(nrow(audit_urls(audit)), 6L - 2L * length(case$code))
  }
  # From the index itself, it does not.
  for (n in 2:3) {
    scripted_net(do.call(walk_routes, site))
    audit <- suppressWarnings(audit_sitemap(
      walk_url("i.xml"),
      index_limits = index_limits(max_total_sitemaps = n)
    ))
    codes <- audit_findings(audit)$code
    expect_identical(over[[1L]] %in% codes, n == 2L)
    expect_identical(nrow(audit_urls(audit)), 2L * n)
  }
})

test_that("a document that is no sitemap is rejected wherever it is found", {
  bodies <- list(
    net_answer("<!DOCTYPE html><html><body>x</body></html>", "text/html"),
    net_answer("<foo/>", "application/xml"),
    net_answer("<urlset", "application/xml"),
    net_answer("", "application/xml")
  )
  reasons <- function(tree) {
    at <- tree[tree$sitemap_url == walk_url("sitemap.xml"), ]
    paste(at$status, at$reason)
  }
  for (body in bodies) {
    page <- list("sitemap.xml" = body)
    # At a usual address, named in robots.txt, and below an index.
    scripted_net(do.call(walk_routes, page))
    guessed <- suppressWarnings(discover_sitemaps(
      walk_site,
      use_robots = FALSE
    ))
    expect_identical(reasons(guessed), "rejected unparseable")
    named <- walk_both("sitemap.xml", page)[[1L]]
    expect_identical(reasons(audit_tree(named)), "rejected unparseable")
    expect_false("FETCH_FAILED" %in% audit_findings(named)$code)
    expect_gt(nrow(audit_findings(named)), 0L)
    index <- list("i.xml" = walk_index("sitemap.xml"))
    listed <- walk_both("i.xml", c(index, page))[[1L]]
    expect_identical(reasons(audit_tree(listed)), "rejected unparseable")
    # And by itself.
    scripted_net(do.call(walk_routes, page))
    seed <- suppressWarnings(
      discover_sitemaps(walk_url("sitemap.xml"), from = "sitemap")
    )
    expect_identical(seed$status, "rejected")
  }
})

test_that("a given http address that never answers settles no scheme", {
  scripted_net(walk_http_only("http://a.test/dead.xml" = net_timeout()))
  audit <- walk_audit_bare(robots_txt = "Sitemap: http://a.test/dead.xml")
  tree <- audit_tree(audit)
  expect_identical(tree$reason[[1L]], "unreachable")
  expect_identical(audit_urls(audit)$loc, "http://a.test/1")
})

test_that("what a declared index lists does not count the way there", {
  # b.xml is one level below a.xml, and at the top by itself.
  audits <- walk_both(
    c("a.xml", "b.xml"),
    list(
      "a.xml" = walk_index("b.xml"),
      "b.xml" = walk_index("c1.xml"),
      "c1.xml" = walk_children[[1L]]
    ),
    index_limits = index_limits(max_depth = 1)
  )
  for (audit in audits) {
    expect_identical(audit_urls(audit)$loc, walk_url(1:2))
    findings <- audit_findings(audit)
    expect_false("INDEX_DEPTH_EXCEEDED" %in% findings$code)
    expect_identical(nrow(found(findings, "SITEMAP_INDEX_NESTED")), 1L)
  }
})

test_that("a loop below a declared index does not hide what it lists", {
  # n.xml is two levels below a.xml and one below b.xml, which it lists too.
  audits <- walk_both(
    c("a.xml", "b.xml"),
    list(
      "a.xml" = walk_index("m.xml"),
      "m.xml" = walk_index("n.xml"),
      "n.xml" = walk_index("b.xml", "c1.xml"),
      "b.xml" = walk_index("n.xml"),
      "c1.xml" = walk_children[[1L]]
    ),
    index_limits = index_limits(max_depth = 2)
  )
  for (audit in audits) {
    expect_identical(audit_urls(audit)$loc, walk_url(1:2))
    codes <- audit_findings(audit)$code
    expect_true("INDEX_CYCLE_DETECTED" %in% codes)
    expect_false("INDEX_DEPTH_EXCEEDED" %in% codes)
  }
})

test_that("a sitemap too deep below one index and not below another is read", {
  audits <- walk_both(
    c("a.xml", "b.xml"),
    list(
      "a.xml" = walk_index("n.xml"),
      "n.xml" = walk_index("c1.xml"),
      "b.xml" = walk_index("c1.xml"),
      "c1.xml" = walk_children[[1L]]
    ),
    index_limits = index_limits(max_depth = 1)
  )
  for (audit in audits) {
    expect_identical(audit_urls(audit)$loc, walk_url(1:2))
    expect_false("INDEX_DEPTH_EXCEEDED" %in% audit_findings(audit)$code)
  }
})

test_that("fetching ahead asks for no sitemap twice, and for none too many", {
  tries <- new.env()
  site <- walk_routes(
    "robots.txt" = walk_declares(c("a.xml", "b.xml")),
    "a.xml" = walk_index("n.xml", "c1.xml"),
    "n.xml" = walk_index("b.xml", "c2.xml"),
    "b.xml" = walk_index("c1.xml"),
    # Only its first answer is any good.
    "c1.xml" = function(...) {
      tries$n <- c(tries$n, 1L)
      if (length(tries$n) == 1L) {
        walk_children[[1L]]
      } else {
        net_answer("", status = 404L)
      }
    },
    "c2.xml" = walk_children[[2L]]
  )
  for (max_active in c(1, 4)) {
    tries$n <- NULL
    net <- scripted_net(site)
    audit <- walk_audit(use_known_paths = FALSE, max_active = max_active)
    expect_false(anyDuplicated(net$asked()) > 0L)
    expect_identical(audit_urls(audit)$loc, walk_url(1:4))
    # The two declared ones, and the two that a.xml lists. What n.xml lists has
    # to wait, and gets no turn.
    net <- scripted_net(site)
    tries$n <- NULL
    audit <- walk_audit(
      use_known_paths = FALSE,
      max_active = max_active,
      index_limits = index_limits(max_total_sitemaps = 4)
    )
    expect_length(net$asked("[.]xml$"), 4L)
    limit <- found(audit_findings(audit), "INDEX_TOTAL_SITEMAPS_EXCEEDED")
    expect_match(limit$message, "4 sitemaps requested", fixed = TRUE)
    expect_match(limit$message, "1 sitemap that", fixed = TRUE)
  }
})

test_that("a sitemap that two indexes list is left out once", {
  scripted_net(walk_routes(
    "a.xml" = walk_index("n.xml", "c1.xml", "c2.xml"),
    "n.xml" = walk_index("c2.xml"),
    "c1.xml" = walk_children[[1L]]
  ))
  audit <- suppressWarnings(audit_sitemap(
    walk_url("a.xml"),
    index_limits = index_limits(max_total_sitemaps = 2)
  ))
  limit <- found(audit_findings(audit), "INDEX_TOTAL_SITEMAPS_EXCEEDED")
  expect_match(limit$message, "1 sitemap that", fixed = TRUE)
})

test_that("a sitemap that a redirect leads to fails once, but not for time", {
  dead <- function(...) rlang::abort("no TLS", class = "httr2_failure")
  routes <- list("old.xml" = net_moved(walk_url("b.xml")), "b.xml" = dead)
  for (audit in walk_both(c("old.xml", "b.xml"), routes)) {
    expect_identical(audit_tree(audit)$status, rep("rejected", 2L))
  }
  # The time limit is one for the whole chain, so b.xml gets its own.
  tries <- new.env()
  scripted_net(walk_routes(
    "robots.txt" = walk_declares(c("old.xml", "b.xml")),
    "old.xml" = net_moved(walk_url("b.xml")),
    "b.xml" = function(...) {
      tries$n <- c(tries$n, 1L)
      if (length(tries$n) == 1L) net_timeout() else walk_children[[1L]]
    }
  ))
  audit <- walk_audit(use_known_paths = FALSE)
  expect_identical(audit_urls(audit)$loc, walk_url(1:2))
})

test_that("a chain that lost the login says nothing of an address with it", {
  # b.test leads back to the site, and gets there without the login.
  far <- "https://b.test/go.xml"
  own <- walk_url("private.xml")
  policy <- request_policy(auth = request_auth_bearer("s3cret"))
  answers <- list(
    net_answer("", status = 401L),
    net_answer("<html><body>Log in</body></html>", "text/html")
  )
  for (without in answers) {
    private <- function(req, field) {
      if (is.na(field("authorization"))) without else walk_children[[1L]]
    }
    for (paths in list(c(far, own), c(own, far))) {
      sites <- list(
        net_robots(paste("Sitemap:", paths)),
        net_robots(paste("Sitemap:", walk_url("i.xml")))
      )
      for (robots in sites) {
        net <- scripted_net(c(
          walk_routes(
            "robots.txt" = robots,
            "i.xml" = net_answer(index_xml(paths), "application/xml"),
            "private.xml" = private
          ),
          stats::setNames(list(net_moved(own)), far)
        ))
        audit <- walk_audit(use_known_paths = FALSE, policy = policy)
        expect_identical(audit_urls(audit)$loc, walk_url(1:2))
        log <- net$log()
        expect_true(all(is.na(log$login[startsWith(log$url, far)])))
      }
    }
  }
})

test_that("a sitemap is read with the caller's headers and without them", {
  # The site has another sitemap for those who send no key.
  far <- "https://b.test/go.xml"
  own <- walk_url("s.xml")
  both <- function(req, field) {
    if (is.na(field("x-key"))) walk_children[[2L]] else walk_children[[1L]]
  }
  audit_with <- function(paths, listed, policy) {
    robots <- paste("Sitemap:", if (listed) walk_url("i.xml") else paths)
    net <- scripted_net(c(
      walk_routes(
        "robots.txt" = net_robots(robots),
        "i.xml" = net_answer(index_xml(paths), "application/xml"),
        "s.xml" = both
      ),
      stats::setNames(list(net_moved(own)), far)
    ))
    audit <- walk_audit(use_known_paths = FALSE, policy = policy)
    log <- net$log()
    list(loc = audit_urls(audit)$loc, keys = log$key[log$url == own])
  }
  for (paths in list(c(far, own), c(own, far))) {
    for (listed in c(TRUE, FALSE)) {
      for (parallel in c(1, 4)) {
        policy <- request_policy(
          headers = list(`X-Key` = "k"),
          max_active = parallel
        )
        got <- audit_with(paths, listed, policy)
        expect_setequal(got$loc, walk_url(1:4))
        expect_setequal(got$keys, c("k", NA))
        expect_length(got$keys, 2L)
      }
      # A header that every site gets makes no difference.
      policy <- request_policy(headers = list(`X-Key` = "k"), carry = "X-Key")
      got <- audit_with(paths, listed, policy)
      expect_setequal(got$loc, walk_url(1:2))
      expect_identical(got$keys, "k")
    }
  }
})

test_that("an https address that answers settles the scheme of a site", {
  net <- scripted_net(list(
    "https://a.test/s.xml" = net_sitemap("https://a.test/1"),
    "https://a.test" = net_timeout()
  ))
  audit <- walk_audit_bare(robots_txt = "Sitemap: https://a.test/s.xml")
  expect_identical(audit_urls(audit)$loc, "https://a.test/1")
  expect_length(net$asked("^http:"), 0L)
})

test_that("each index that lists another one is told so", {
  site <- walk_routes(
    "robots.txt" = walk_declares(c("i.xml", "j.xml")),
    "i.xml" = walk_index("n.xml", "old.xml"),
    "j.xml" = walk_index("n.xml"),
    "old.xml" = net_moved(walk_url("n.xml")),
    "n.xml" = walk_index("c1.xml"),
    "c1.xml" = walk_children[[1L]]
  )
  net <- scripted_net(site)
  audit <- walk_audit(use_known_paths = FALSE)
  nested <- found(audit_findings(audit), "SITEMAP_INDEX_NESTED")
  expect_setequal(
    nested$subject_ref,
    c(
      index_child_subject_ref(
        walk_url("i.xml"),
        NA,
        walk_url(c("n.xml", "old.xml"))
      ),
      index_child_subject_ref(walk_url("j.xml"), NA, walk_url("n.xml"))
    )
  )
  expect_length(net$asked("n.xml$"), 1L)
  tree <- audit_tree(audit)
  again <- tree$status[which(tree$reason == "already-read")]
  expect_identical(again, c("accepted", "accepted"))
  expect_identical(audit_urls(audit)$loc, walk_url(1:2))
})

test_that("an index that waits for the others has let go of its document", {
  site <- walk_routes(
    "robots.txt" = walk_declares(c("i.xml", "j.xml")),
    "i.xml" = net_answer(
      paste0(
        "<sitemapindex xmlns='http://www.sitemaps.org/schemas/sitemap/0.9'>",
        "<sitemap><loc>https://a.test/c1.xml</loc><odd/></sitemap>",
        "</sitemapindex>"
      ),
      "application/xml; charset=iso-8859-2"
    ),
    "j.xml" = walk_index("c2.xml"),
    "c1.xml" = walk_children[[1L]],
    "c2.xml" = walk_children[[2L]]
  )
  scripted_net(site)
  held <- new.env()
  expand <- expand_held
  local_mocked_bindings(expand_held = function(read, run) {
    held$srcs <- lapply(read, `[[`, "src")
    expand(read, run)
  })
  audit <- walk_audit(use_known_paths = FALSE)
  expect_length(held$srcs, 2L)
  for (src in held$srcs) {
    expect_null(attr(src$meta, "body"))
    expect_null(src$decoded$bytes)
    expect_null(src$decoded$doc)
  }
  # What needs the document is found all the same.
  scripted_net(site)
  one <- suppressWarnings(audit_sitemap(walk_url("i.xml")))
  codes <- function(x) {
    findings <- audit_findings(x)
    at <- startsWith(findings$subject_ref, walk_url("i.xml"))
    sort(findings$code[at])
  }
  expect_identical(codes(audit), codes(one))
  expect_true(any(startsWith(codes(one), "SCHEMA_")))
  expect_true(any(startsWith(codes(one), "ENCODING_")))
})

test_that("a text that is here already takes no place under the limit", {
  net <- scripted_net(walk_routes(
    "robots.txt" = walk_declares("i.xml"),
    "i.xml" = walk_index("sitemap.xml"),
    "sitemap.xml" = net_answer("Not found", "text/plain")
  ))
  audit <- walk_audit(index_limits = index_limits(max_total_sitemaps = 1))
  tree <- audit_tree(audit)
  expect_identical(tree$status[tree$depth == 1L], "accepted")
  expect_length(net$asked("/sitemap.xml$"), 1L)
  codes <- audit_findings(audit)$code
  expect_false("INDEX_TOTAL_SITEMAPS_EXCEEDED" %in% codes)
})

test_that("the coverage does not depend on which way comes first", {
  for (paths in list(c("old.xml", "c1.xml"), c("c1.xml", "old.xml"))) {
    scripted_net(walk_routes(
      "i.xml" = walk_index(paths),
      "old.xml" = net_moved(walk_url("c1.xml")),
      "c1.xml" = walk_children[[1L]]
    ))
    audit <- suppressWarnings(
      audit_sitemap(walk_url("i.xml"), coverage = TRUE)
    )
    expect_identical(audit_capture_coverage(audit), "ambiguous")
  }
})

test_that("a text at a usual address is read again without a request", {
  net <- scripted_net(walk_routes(
    "robots.txt" = walk_declares("i.xml"),
    "i.xml" = walk_index("sitemap.xml", "old.xml"),
    "old.xml" = net_moved(walk_url("sitemap.xml")),
    "sitemap.xml" = net_answer("Not found", "text/plain")
  ))
  audit <- walk_audit()
  expect_length(net$asked("/sitemap.xml$"), 1L)
  tree <- audit_tree(audit)
  at <- tree[tree$sitemap_url == walk_url("sitemap.xml"), ]
  expect_identical(at$depth, 0:1)
  expect_identical(at$status, c("rejected", "accepted"))
  # As without the usual addresses.
  scripted_net(walk_routes(
    "robots.txt" = walk_declares("i.xml"),
    "i.xml" = walk_index("sitemap.xml", "old.xml"),
    "old.xml" = net_moved(walk_url("sitemap.xml")),
    "sitemap.xml" = net_answer("Not found", "text/plain")
  ))
  alone <- walk_audit(use_known_paths = FALSE)
  expect_identical(audit_urls(audit), audit_urls(alone))
  expect_identical(
    tree[tree$depth == 1L, ],
    audit_tree(alone)[audit_tree(alone)$depth == 1L, ],
    ignore_attr = TRUE
  )
})

test_that("each limit that left something out is named", {
  scripted_net(walk_routes(
    "robots.txt" = walk_declares(c("s1.xml", "s2.xml")),
    "s1.xml" = walk_pages("1"),
    "sitemap.xml" = walk_pages("2")
  ))
  limits <- index_limits(max_total_sitemaps = 1, max_total_urls = 1)
  audit <- walk_audit(index_limits = limits)
  findings <- audit_findings(audit)
  codes <- c("INDEX_TOTAL_SITEMAPS_EXCEEDED", "INDEX_TOTAL_URLS_EXCEEDED")
  said <- vapply(codes, function(x) found(findings, x)$message, "")
  expect_match(said[[1L]], "^1 of the 2 sitemaps that robots.txt names")
  expect_match(said[[2L]], "^The sitemap https://a.test/sitemap.xml was left")
  expect_identical(audit_problems(audit)$message, unname(said))
})

test_that("a site that sends robots.txt elsewhere is still read over https", {
  dead <- function(...) rlang::abort("no TLS", class = "httr2_failure")
  net <- scripted_net(list(
    "https://a.test/robots.txt" = net_moved("https://dead.test/robots.txt"),
    "https://dead.test" = dead,
    "https://a.test/sitemap.xml" = walk_children[[1L]],
    "https://a.test" = net_answer("", status = 404L),
    "http://a.test" = net_answer("", status = 404L)
  ))
  audit <- walk_audit_bare()
  expect_identical(audit_urls(audit)$loc, walk_url(1:2))
  expect_length(net$asked("^http:"), 0L)
})

test_that("the problems of a tree name the depth limit and that on URLs", {
  scripted_net(do.call(
    walk_routes,
    c(
      list("i.xml" = walk_index("n.xml", "c1.xml"), "n.xml" = walk_index("x")),
      walk_children
    )
  ))
  tree <- function(...) {
    sitemap_problems(discover_sitemaps(
      walk_url("i.xml"),
      from = "sitemap",
      index_limits = index_limits(...)
    ))$message
  }
  expect_match(tree(max_depth = 1), "depth limit (1) exceeded", fixed = TRUE)
  expect_match(tree(max_total_urls = 1), "max_total_urls = 1", all = FALSE)
})

test_that("indexes that list too many together are not followed", {
  site <- walk_routes(
    "robots.txt" = walk_declares(c("i.xml", "j.xml", "k.xml")),
    "i.xml" = walk_index("c1.xml", "c2.xml", "n.xml"),
    "j.xml" = walk_index("c1.xml", "c2.xml"),
    "k.xml" = walk_index("c3.xml"),
    "n.xml" = walk_index("c1.xml", "c2.xml"),
    "c1.xml" = walk_children[[1L]],
    "c2.xml" = walk_children[[2L]],
    "c3.xml" = walk_children[[3L]]
  )
  expect_identical(most_listed(index_limits()), 500000)
  expect_identical(most_listed(index_limits(max_total_sitemaps = 1)), 500000)
  expect_identical(most_listed(index_limits(max_total_sitemaps = Inf)), Inf)
  # One index may be as long as the caller allows.
  expect_identical(most_listed(index_limits(max_children = 6e5)), 600000)
  local_mocked_bindings(most_listed = function(limits) 4)
  scripted_net(site)
  audit <- walk_audit(use_known_paths = FALSE)
  # One that still fits is followed, and what was listed before is read.
  expect_identical(audit_urls(audit)$loc, walk_url(1:6))
  limit <- found(audit_findings(audit), "INDEX_TOTAL_SITEMAPS_EXCEEDED")
  expect_match(limit$message, "The 2 sitemaps that .*/[jn].xml lists were not")
  # n.xml is below i.xml.
  expect_setequal(
    limit$subject_ref,
    paste0(walk_url(c("i.xml", "j.xml")), "#report:traversal-budget")
  )
  scripted_net(site)
  tree <- discover_sitemaps(walk_site, use_known_paths = FALSE)
  expect_identical(tree, audit_tree(audit), ignore_attr = TRUE)
  expect_match(
    sitemap_problems(tree)$message,
    "j.xml lists were not",
    all = FALSE
  )
})

test_that("indexes that lead to each other are found in any graph", {
  slow <- function(from, to) {
    n <- max(from, to)
    way <- diag(n) > 0
    way[cbind(from, to)] <- TRUE
    for (k in seq_len(n)) {
      way <- way | outer(way[, k], way[k, ])
    }
    way[cbind(to, from)]
  }
  withr::with_seed(1, {
    for (n in rep(c(2, 5, 9), 20)) {
      from <- sample(n, 2 * n, replace = TRUE)
      to <- sample(n, 2 * n, replace = TRUE)
      expect_identical(in_loop(from, to), slow(from, to))
    }
  })
  expect_identical(in_loop(numeric(0), numeric(0)), logical(0))
  # Many small loops, and one long way without any.
  many <- seq_len(50000)
  took <- system.time({
    expect_true(all(in_loop(many, many)))
    expect_false(any(in_loop(many, many + 1)))
  })
  expect_lt(took[["elapsed"]], 30)
})

test_that("an index that two sites of a file lead to is read for each", {
  # The index on c.test lists the private sitemaps of a.test and b.test. Each
  # answers only the site that the file names with its login.
  private <- function(page) {
    function(req, field) {
      if (is.na(field("authorization"))) {
        return(net_answer("", status = 401L))
      }
      net_sitemap(page)
    }
  }
  shared <- "https://c.test/i.xml"
  own <- paste0("https://", c("a", "b"), ".test/s.xml")
  ways <- paste0("https://", c("a", "b"), ".test/go.xml")
  policy <- function(parallel) {
    request_policy(
      auth = request_auth_bearer("s3cret"),
      max_active = parallel
    )
  }
  for (paths in list(ways, rev(ways))) {
    for (parallel in c(1, 4)) {
      net <- scripted_net(stats::setNames(
        list(
          net_moved(shared),
          net_moved(shared),
          private("https://a.test/1"),
          private("https://b.test/1"),
          net_answer(index_xml(own), "application/xml")
        ),
        c(ways, own, shared)
      ))
      file <- withr::local_tempfile(fileext = ".xml")
      writeLines(index_xml(paths), file)
      audit <- suppressWarnings(
        audit_sitemap(file, policy = policy(parallel))
      )
      expect_setequal(
        audit_urls(audit)$loc,
        paste0("https://", c("a", "b"), ".test/1")
      )
      log <- net$log()
      # The shared index never gets a login, and is read once for each site.
      expect_identical(log$login[log$url == shared], c(NA_character_, NA))
      for (url in own) {
        expect_setequal(is.na(log$login[log$url == url]), c(TRUE, FALSE))
      }
    }
  }
})

test_that("a chain fetched ahead keeps the site that it started from", {
  # The file lists c.test's sitemap by itself and by way of a.test. The first
  # gets the login, the second does not, in either order.
  own <- "https://c.test/s.xml"
  via <- "https://a.test/go.xml"
  both <- function(req, field) {
    if (is.na(field("authorization"))) {
      walk_children[[2L]]
    } else {
      walk_children[[1L]]
    }
  }
  for (paths in list(c(own, via), c(via, own))) {
    for (parallel in c(1, 4)) {
      net <- scripted_net(stats::setNames(
        list(net_moved(own), both),
        c(via, own)
      ))
      file <- withr::local_tempfile(fileext = ".xml")
      writeLines(index_xml(paths), file)
      policy <- request_policy(
        auth = request_auth_bearer("s3cret"),
        max_active = parallel
      )
      audit <- suppressWarnings(audit_sitemap(file, policy = policy))
      expect_setequal(audit_urls(audit)$loc, walk_url(1:4))
      log <- net$log()
      expect_length(log$url, 3L)
      expect_identical(sum(is.na(log$login[log$url == own])), 1L)
    }
  }
})

test_that("each size of a sitemap over the limit is reported", {
  # The site has a longer sitemap for those who send the key, and both are too
  # large.
  withr::local_options(sitemapr.max_uncompressed_bytes = 10)
  own <- walk_url("s.xml")
  far <- "https://b.test/go.xml"
  both <- function(req, field) {
    if (is.na(field("x-key"))) walk_pages("1") else walk_pages("1", "2")
  }
  policy <- request_policy(headers = list(`X-Key` = "k"))
  said <- lapply(list(c(own, far), c(far, own)), function(paths) {
    scripted_net(c(
      walk_routes(
        "i.xml" = net_answer(index_xml(paths), "application/xml"),
        "s.xml" = both
      ),
      stats::setNames(list(net_moved(own)), far)
    ))
    audit <- suppressWarnings(
      audit_sitemap(walk_url("i.xml"), policy = policy)
    )
    size <- found(audit_findings(audit), "PROTOCOL_SIZE_EXCEEDED")
    sort(size$message[size$subject_ref != walk_url("i.xml")])
  })
  expect_length(unique(said[[1L]]), 2L)
  expect_identical(said[[1L]], said[[2L]])
})

test_that("a text that is here already does not lift the limit on URLs", {
  # One place is left for a URL. The limit on sitemaps is reached first, at
  # n.xml. Then the first text has two lines, and the other one.
  scripted_net(walk_routes(
    "robots.txt" = walk_declares(c("i.xml", "s1.xml")),
    "i.xml" = walk_index("n.xml", "sitemap.xml", "sitemap.txt"),
    "s1.xml" = walk_pages("1"),
    "n.xml" = walk_pages("2"),
    "sitemap.xml" = net_answer("Not found\nNot here", "text/plain"),
    "sitemap.txt" = net_answer("Not found", "text/plain")
  ))
  limits <- index_limits(max_total_sitemaps = 2, max_total_urls = 2)
  tree <- audit_tree(walk_audit(index_limits = limits))
  below <- tree[tree$depth == 1L, ]
  expect_identical(below$sitemap_url, walk_url("sitemap.xml"))
  expect_identical(below$reason, "url-budget")
})

test_that("an answer that cannot be used settles the scheme of a site", {
  answers <- list(
    fake_failure("response-too-large", check = "header", limit = "x"),
    fake_failure("protocol-error", check = "content-coding", status = 200L)
  )
  for (unusable in answers) {
    net <- scripted_net(list(
      "https://a.test/s.xml" = function(...) unusable,
      "https://a.test" = function(...) net_timeout(),
      "http://a.test" = net_answer("", status = 404L)
    ))
    walk_audit_bare(robots_txt = "Sitemap: https://a.test/s.xml")
    expect_length(net$asked("^http:"), 0L)
  }
})

test_that("a host with a dot at its end is told apart as it is asked for", {
  # Straight away it is another site and gets no key. A redirect from the site
  # to it keeps the key.
  dotted <- "https://a.test./leaf.xml"
  private <- function(req, field) {
    if (is.na(field("x-key"))) walk_children[[2L]] else walk_children[[1L]]
  }
  via <- walk_url("go.xml")
  for (paths in list(c(dotted, via), c(via, dotted))) {
    for (parallel in c(1, 4)) {
      net <- scripted_net(c(
        walk_routes(
          "i.xml" = net_answer(index_xml(paths), "application/xml"),
          "go.xml" = net_moved(dotted)
        ),
        stats::setNames(list(private), dotted)
      ))
      policy <- request_policy(
        headers = list(`X-Key` = "k"),
        max_active = parallel
      )
      audit <- suppressWarnings(
        audit_sitemap(walk_url("i.xml"), policy = policy)
      )
      expect_setequal(audit_urls(audit)$loc, walk_url(1:4))
      log <- net$log()
      expect_setequal(log$key[log$url == dotted], c("k", NA))
      expect_length(log$key[log$url == dotted], 2L)
    }
  }
})

test_that("a chain that comes back to its start is read there once", {
  # a.test sends those with the key to b.test, which sends them back without.
  # The index lists an address that leads to the index as it is without the key.
  start <- walk_url("i.xml")
  far <- "https://b.test/go.xml"
  below <- "https://c.test/j.xml"
  public <- net_answer(index_xml(below), "application/xml")
  policy <- request_policy(headers = list(`X-Key` = "k"))
  net <- scripted_net(c(
    walk_routes(
      "i.xml" = function(req, field) {
        if (is.na(field("x-key"))) public else net_moved(far)
      }
    ),
    stats::setNames(list(net_moved(start), net_moved(start)), c(far, below))
  ))
  audit <- suppressWarnings(audit_sitemap(start, policy = policy))
  log <- net$log()
  expect_identical(log$url, c(start, far, start, below))
  expect_identical(log$key, c("k", NA, NA, NA))
  tree <- audit_tree(audit)
  expect_identical(nrow(tree), 1L)
  expect_identical(tree$depth, 1L)
  expect_identical(
    nrow(found(audit_findings(audit), "INDEX_CYCLE_DETECTED")),
    1L
  )

  # The same where the last answer fails: whoever else gets there without the
  # key does not ask again.
  other <- "https://c.test/go.xml"
  net <- scripted_net(c(
    walk_routes(
      "root.xml" = net_answer(index_xml(c(start, other)), "application/xml"),
      "i.xml" = function(req, field) {
        if (!is.na(field("x-key"))) {
          return(net_moved(far))
        }
        rlang::catch_cnd(rlang::abort("no", class = "httr2_failure"))
      }
    ),
    stats::setNames(list(net_moved(start), net_moved(start)), c(far, other))
  ))
  suppressWarnings(audit_sitemap(walk_url("root.xml"), policy = policy))
  log <- net$log()
  expect_identical(sum(log$url == start & is.na(log$key)), 1L)
})

test_that("a second try over http is no redirect", {
  # Neither address of /sitemap.xml answers. The listed one is one redirect away
  # from the https address, which is as far as the limit allows.
  dead <- function(...) rlang::abort("no answer", class = "httr2_failure")
  for (parallel in c(1, 4)) {
    scripted_net(list(
      "https://b.test/i.xml" = net_answer(
        index_xml("https://b.test/alias.xml"),
        "application/xml"
      ),
      "https://b.test/alias.xml" = net_moved(walk_url("sitemap.xml")),
      "https://a.test" = dead,
      "http://a.test" = dead
    ))
    audit <- walk_audit_bare(
      robots_txt = "Sitemap: https://b.test/i.xml",
      limits = fetch_limits(max_redirects = 1),
      max_active = parallel
    )
    codes <- audit_findings(audit)$code
    expect_true("FETCH_FAILED" %in% codes)
    expect_false("FETCH_REDIRECT_LIMIT" %in% codes)
  }
})

test_that("a second try over http that times out says nothing of https", {
  secure <- walk_url("sitemap.xml")
  plain <- "http://a.test/sitemap.xml"
  dead <- function(...) rlang::abort("no answer", class = "httr2_failure")
  for (parallel in c(1, 4)) {
    net <- scripted_net(stats::setNames(
      list(
        net_answer(index_xml(c(secure, plain)), "application/xml"),
        net_timeout(),
        dead,
        dead
      ),
      c("https://b.test/i.xml", plain, "https://a.test", "http://a.test")
    ))
    audit <- walk_audit_bare(
      robots_txt = "Sitemap: https://b.test/i.xml",
      max_active = parallel
    )
    expect_length(net$asked(paste0("^", plain, "$")), 1L)
    tree <- audit_tree(audit)
    below <- tree[tree$depth == 1L, ]
    expect_identical(below$sitemap_url, c(secure, plain))
    codes <- audit_findings(audit)$code
    expect_setequal(
      codes[startsWith(codes, "FETCH_")],
      c("FETCH_FAILED", "FETCH_TIMEOUT")
    )
  }
})
