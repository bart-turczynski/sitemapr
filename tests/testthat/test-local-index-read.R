# The children of an index in a local file: fetched like those of an index
# opened by URL, or left alone offline (#69, ADR-015).

li_index <- function(...) {
  locs <- schema_xml_escape(c(...))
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
  expect_identical(problems(local), problems(remote))
  # Where each one was read from.
  expect_identical(
    sources(local)$final_url[-1L],
    sources(remote)$final_url[-1L]
  )
  expect_identical(sources(local)$final_url[[1L]], file)
  expect_identical(
    unique(local$source_sitemap),
    op_url(c("a.xml", "b.xml", "feed.xml"))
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
    expect_identical(audit_problems(audit), problems(local))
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
  expect_identical(nrow(problems(rows)), 3L)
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

test_that("nothing that is fetched for a local index carries credentials", {
  policy <- request_policy(
    auth = request_auth_bearer("secret"),
    headers = list(Cookie = "a=b", "X-Api-Key" = "1", "X-Env" = "2"),
    carry = "x-env"
  )
  pages <- c("a.xml", "nested.xml", "b.xml", "p", "q")
  sent <- new.env(parent = emptyenv())
  bodies <- list(
    "a.xml" = op_urlset("p"),
    "nested.xml" = op_index("b.xml"),
    "b.xml" = op_urlset("q"),
    "p" = "<html></html>",
    "q" = "<html></html>"
  )
  httr2::local_mocked_responses(function(req) {
    path <- sub(op_site, "", req$url, fixed = TRUE)
    assign(path, ascii_lower(names(req$headers)), envir = sent)
    httr2::response(200L, url = req$url, body = charToRaw(bodies[[path]]))
  })
  index <- op_file(op_index("a.xml", "nested.xml"))
  op_quiet(validate_sitemap(index, policy = policy, inspect_pages = TRUE))
  expect_setequal(names(sent), pages)
  for (headers in as.list(sent)) {
    # The file picks the hosts, so only what the caller calls harmless goes out.
    expect_in("x-env", headers)
    expect_disjoint(c("authorization", "cookie", "x-api-key"), headers)
  }
  # A page that a local urlset lists keeps them (ADR-003 §2).
  sent <- new.env(parent = emptyenv())
  urlset <- op_file(op_urlset("p"))
  op_quiet(validate_sitemap(urlset, policy = policy, inspect_pages = TRUE))
  expect_in(c("authorization", "cookie", "x-api-key"), sent$p)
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
    expect_equal(nrow(problems(rows)), 0L)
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
