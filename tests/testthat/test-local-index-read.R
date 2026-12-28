# The children of an index in a local file: fetched like those of an index
# opened by URL, or left alone offline (#69, ADR-015).

skip_on_cran()

li_index <- function(...) {
  locs <- gsub("&", "&amp;", c(...), fixed = TRUE)
  sprintf(
    "<sitemapindex %s>%s</sitemapindex>",
    op_ns,
    paste0("<sitemap><loc>", locs, "</loc></sitemap>", collapse = "")
  )
}

# The findings on `base` as those on `as`.
li_findings <- function(findings, base, as) {
  findings <- as.data.frame(findings)
  findings$subject_ref <- sub(base, as, findings$subject_ref, fixed = TRUE)
  findings[do.call(order, unname(findings[c("code", "subject_ref")])), ]
}

test_that("a local index is read like the same index from the web", {
  body <- op_index("a.xml", "gone.xml", "nested.xml", "feed.xml", "slow.xml")
  file <- op_file(body)
  rss <- paste0(
    "<rss version='2.0'><channel>",
    "<item><link>%s</link></item></channel></rss>"
  )
  server <- op_serve(list(
    "index.xml" = body,
    "a.xml" = op_urlset("1", "2"),
    "nested.xml" = op_index("b.xml", "a.xml"),
    "b.xml" = op_urlset("3"),
    "feed.xml" = sprintf(rss, op_url("4")),
    "slow.xml" = op_timeout
  ))
  url <- op_url("index.xml")

  local <- op_quiet(read_sitemap(file))
  asked <- server$urls
  remote <- op_quiet(read_sitemap(url))
  expect_identical(asked, setdiff(server$urls, url))
  expect_equal(local, remote, ignore_attr = TRUE)
  expect_identical(sitemap_problems(local), sitemap_problems(remote))
  # Where each one was read from.
  expect_identical(
    sitemap_sources(local)$final_url[-1L],
    sitemap_sources(remote)$final_url[-1L]
  )
  expect_identical(sitemap_sources(local)$final_url[[1L]], file)
  expect_identical(
    unique(local$source_sitemap),
    op_url(c("a.xml", "feed.xml", "b.xml"))
  )

  findings <- op_quiet(validate_sitemap(file))
  expect_equal(
    li_findings(findings, file, url),
    li_findings(op_quiet(validate_sitemap(url)), url, url),
    ignore_attr = TRUE
  )
  expect_in(c("FETCH_FAILED", "FETCH_TIMEOUT"), findings$code)

  for (collect in c(TRUE, FALSE)) {
    audit <- op_quiet(audit_sitemap(file, collect = collect))
    expect_identical(audit_findings(audit), findings)
    expect_identical(audit_problems(audit), sitemap_problems(local))
    tree <- audit_tree(audit)
    expect_identical(tree$parent_sitemap[tree$depth == 1L], rep(file, 5L))
    same <- op_quiet(audit_tree(audit_sitemap(url)))
    expect_identical(
      tree[names(tree) != "parent_sitemap"],
      same[names(same) != "parent_sitemap"]
    )
  }
})

test_that("a loc never makes the package open a file", {
  child <- op_file(op_urlset("secret"))
  dir <- dirname(child)
  name <- basename(child)
  index <- op_file(li_index(child, paste0("file://", child), name))
  opened <- new.env(parent = emptyenv())
  read <- sitemapr_test_internal("read_local_bytes")
  local_mocked_bindings(read_local_bytes = function(path, size) {
    opened$paths <- c(opened$paths, path)
    read(path, size)
  })
  withr::local_dir(dir)
  # The transport refuses the first two, and looks for the third on the web.
  op_serve(list())
  rows <- op_quiet(read_sitemap(index))
  expect_identical(opened$paths, index)
  expect_identical(nrow(rows), 0L)
  expect_identical(nrow(sitemap_problems(rows)), 3L)
  findings <- op_quiet(validate_sitemap(index))
  expect_identical(sum(findings$code == "PROTOCOL_URL_NOT_ABSOLUTE"), 3L)
})

test_that("a URL means the web, whatever lies next to the index", {
  dir <- withr::local_tempdir()
  writeLines(op_index("a.xml"), file.path(dir, "index.xml"))
  writeLines(op_urlset("from-disk"), file.path(dir, "a.xml"))
  op_serve(list("a.xml" = op_urlset("from-web")))
  rows <- read_sitemap(file.path(dir, "index.xml"))
  expect_identical(rows$loc, op_url("from-web"))
  # The file is read when it is a source of its own.
  rows <- read_sitemaps(file.path(dir, c("index.xml", "a.xml")))
  expect_identical(rows$loc, op_url(c("from-web", "from-disk")))
  expect_identical(
    rows$source_sitemap,
    c(op_url("a.xml"), file.path(dir, "a.xml"))
  )
})

# Two origins. `li_sent()` runs `call` on them and gives the names of the
# caller's headers that each URL got. A Location in place of a body redirects.
li_home <- op_site
li_away <- "https://away.example.net/"
li_all <- c("authorization", "cookie", "x-api-key", "x-env")
li_policy <- function(...) {
  request_policy(
    auth = request_auth_bearer("s3cret-token"),
    headers = list(Cookie = "a=s3cret", "X-Api-Key" = "s3cret", "X-Env" = "2"),
    carry = "x-env",
    ...
  )
}
li_sent <- function(pages, call) {
  sent <- new.env(parent = emptyenv())
  httr2::local_mocked_responses(function(req) {
    got <- sort(intersect(ascii_lower(names(req$headers)), li_all))
    # Each request of a URL that is asked for twice has to look the same.
    if (!is.null(sent[[req$url]])) {
      expect_identical(got, sent[[req$url]])
    }
    assign(req$url, got, envir = sent)
    page <- pages[[req$url]]
    if (startsWith(page, "https:")) {
      return(httr2::response(301L, req$url, headers = list(Location = page)))
    }
    httr2::response(200L, url = req$url, body = charToRaw(page))
  })
  result <- op_quiet(call())
  # No value of a header gets into a result.
  expect_no_match(deparse(result), "s3cret")
  mget(names(pages), envir = sent, ifnotfound = list("not asked for"))
}
li_at <- function(site, ...) paste0(site, c(...))
li_list <- function(kind, ...) {
  locs <- paste0("<loc>", c(...), "</loc>", collapse = "</E><E>")
  root <- if (kind == "sitemap") "sitemapindex" else "urlset"
  body <- sprintf("<%s %s><E>%s</E></%s>", root, op_ns, locs, root)
  gsub("E>", paste0(kind, ">"), body, fixed = TRUE)
}
li_html <- "<html></html>"

test_that("what a local index lists gets everything, not what it leads to", {
  files <- list(
    # Listed in the file, on two origins.
    "home/leaf.xml" = li_list(
      "url",
      li_at(li_home, "p1"),
      li_at(li_away, "p2")
    ),
    "away/leaf.xml" = li_list(
      "url",
      li_at(li_away, "p3"),
      li_at(li_home, "p4")
    ),
    "home/moved.xml" = li_at(li_away, "landed.xml"),
    "home/index.xml" = li_list(
      "sitemap",
      li_at(li_home, "in.xml"),
      li_at(li_away, "out.xml")
    ),
    "home/turned.xml" = li_at(li_away, "index.xml"),
    # Reached from those.
    "away/landed.xml" = li_list("url", li_at(li_away, "p5")),
    "away/index.xml" = li_list("sitemap", li_at(li_away, "deep.xml")),
    "away/deep.xml" = li_list("url", li_at(li_away, "p9")),
    "home/in.xml" = li_list("url", li_at(li_home, "p6")),
    "away/out.xml" = li_list("url", li_at(li_home, "p7"), li_at(li_away, "p8")),
    "home/p1" = li_html,
    "away/p2" = li_html,
    "away/p3" = li_html,
    "home/p4" = li_html,
    "away/p5" = li_html,
    "home/p6" = li_html,
    "home/p7" = li_html,
    "away/p8" = li_html,
    "away/p9" = li_html
  )
  full <- function(x) {
    sub("^away/", li_away, sub("^home/", li_home, x))
  }
  want <- rep(list(li_all), length(files))
  names(want) <- names(files)
  # Any other site gets what `carry` names, however a sitemap led there.
  others <- c("away/landed.xml", "away/index.xml", "away/out.xml")
  others <- c(others, "away/deep.xml", "home/p4")
  others <- c(others, sprintf("away/p%d", c(2, 5, 8, 9)))
  want[others] <- list("x-env")
  pages <- files
  names(pages) <- full(names(files))
  names(want) <- full(names(want))
  listed <- full(names(files)[1:5])
  sitemaps <- grep("[.]xml$", names(pages), value = TRUE)
  for (order in list(listed, rev(listed))) {
    index <- op_file(li_list("sitemap", order))
    for (max_active in 1:2) {
      policy <- li_policy(max_active = max_active)
      expect_identical(
        li_sent(pages, function() {
          validate_sitemap(index, policy = policy, inspect_pages = TRUE)
        }),
        want
      )
      for (call in list(
        read_sitemap,
        audit_sitemap,
        function(...) audit_sitemap(..., collect = FALSE)
      )) {
        got <- li_sent(pages, function() call(index, policy = policy))
        expect_identical(got[sitemaps], want[sitemaps])
      }
    }
  }
})

test_that("a page of a local urlset gets everything, on any origin", {
  pages <- list(li_html, li_html)
  names(pages) <- c(li_at(li_home, "p1"), li_at(li_away, "p2"))
  file <- op_file(li_list("url", names(pages)))
  got <- li_sent(pages, function() {
    validate_sitemap(file, policy = li_policy(), inspect_pages = TRUE)
  })
  expect_identical(unname(got), list(li_all, li_all))
})

test_that("a redirect that comes back does not get the credentials back", {
  pages <- list(
    li_at(li_away, "b.xml"),
    li_at(li_home, "c.xml"),
    li_list("url", li_at(li_home, "p"))
  )
  names(pages) <- c(li_at(li_home, "a.xml"), pages[[1L]], pages[[2L]])
  index <- op_file(li_list("sitemap", names(pages)[[1L]]))
  got <- li_sent(pages, function() read_sitemap(index, policy = li_policy()))
  expect_identical(unname(got), list(li_all, "x-env", "x-env"))
})

test_that("fetching ahead does not change who gets the credentials", {
  # The file lists `b.xml`, and so does the online index before it, there after
  # a sitemap that cannot be fetched. What the file lists comes first. Only that
  # request has the login, and the site answers each in its own way.
  index <- li_at(li_home, "index.xml")
  both <- li_at(li_away, "b.xml")
  file <- op_file(li_list("sitemap", index, both))
  read <- function(max_active, ...) {
    httr2::local_mocked_responses(function(req) {
      login <- "authorization" %in% ascii_lower(names(req$headers))
      if (endsWith(req$url, "down.xml")) {
        rlang::abort("no connection", class = "httr2_failure")
      }
      body <- if (req$url == index) {
        li_list("sitemap", li_at(li_away, "down.xml"), both)
      } else {
        li_list("url", li_at(li_away, if (login) "login" else "public"))
      }
      httr2::response(200L, url = req$url, body = charToRaw(body))
    })
    policy <- li_policy(max_active = max_active)
    limits <- index_limits(...)
    op_quiet(read_sitemap(file, policy = policy, index_limits = limits))$loc
  }
  expect_identical(read(1L), li_at(li_away, c("login", "public")))
  expect_identical(read(2L), read(1L))
  expect_identical(
    read(2L, max_total_sitemaps = 2),
    read(1L, max_total_sitemaps = 2)
  )
})

test_that("what depends on the address of the index is not called checked", {
  file <- op_file(op_index("a.xml"))
  op_serve(list("a.xml" = op_urlset("1"), "i.xml" = op_index("a.xml")))
  verdict <- function(x) {
    findings <- op_quiet(validate_sitemap_ruleset(x, "google"))
    checks <- check_verdicts(findings, "google")
    checks[checks$code == "INDEX_CHILD_OUT_OF_SCOPE", ]
  }
  local <- verdict(file)
  expect_identical(local$verdict, "not-run")
  expect_identical(local$missed[[1L]], "No sitemap origin")
  expect_identical(verdict(op_url("i.xml"))$verdict, "passed")
})

test_that("an audit of a local file never claims to cover every URL", {
  file <- op_file(op_index("a.xml", "b.xml"))
  op_serve(list("a.xml" = op_urlset("1"), "b.xml" = op_urlset("2")))
  audit <- audit_sitemap(file, coverage = TRUE)
  # As for a urlset in a file: no address says that two audits read one source.
  expect_identical(audit_capture_coverage(audit), "ambiguous")
  offline <- audit_sitemap(file, coverage = TRUE, offline = TRUE)
  expect_identical(audit_capture_coverage(offline), "incomplete")
})

test_that("an empty local index has nothing to read, online or offline", {
  path <- op_file(sprintf("<sitemapindex %s/>", op_ns))
  for (offline in c(TRUE, FALSE)) {
    rows <- read_sitemap(path, offline = offline)
    expect_equal(nrow(rows), 0L)
    expect_equal(nrow(sitemap_problems(rows)), 0L)
    findings <- validate_sitemap(path, offline = offline)
    expect_false("INDEX_CHILDREN_NOT_READ" %in% findings$code)
  }
})

test_that("a file is not taken for the address its path looks like", {
  withr::local_dir(withr::local_tempdir())
  dir.create("example.com")
  # A mirror on disk that lists its own address, as `wget` leaves it.
  path <- "example.com/i.xml"
  address <- paste0("http://", path)
  writeLines(gsub(op_url("i.xml"), address, op_index("i.xml")), path)
  seen <- new.env(parent = emptyenv())
  httr2::local_mocked_responses(function(req) {
    seen$urls <- c(seen$urls, req$url)
    httr2::response(200L, url = req$url, body = charToRaw(op_urlset("1")))
  })
  expect_identical(read_sitemap(path)$loc, op_url("1"))
  expect_identical(seen$urls, address)
})
