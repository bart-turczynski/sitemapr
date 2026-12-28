# The failures of a file or a server that each entry point handles, all in one
# table (#68). One submitted source raises them in read_sitemap() and
# validate_sitemap(), several sources and an audit record them, and an index
# records them for its child. Any other error is a bug, and ends the call.

skip_on_cran()

skip_if_not_installed("httr2")

# What every way in makes of `source`, one word each:
#   read, validate  the class one submitted source raises, or "ok"
#   problem         the category of the problem that a list of sources and an
#                   audit record
#   finding         the code of the finding that they record
#   child           why the tree rejects it as a child of an index
failure_row <- function(source, index = NULL) {
  good <- op_file(op_urlset("good"))
  many <- op_quiet(read_sitemaps(c(good, source)))
  valid <- op_quiet(validate_sitemaps(c(good, source)))
  audit <- op_quiet(audit_sitemap(source))
  expect_true(op_url("good") %in% many$loc)
  about <- sitemap_problems(many)
  about <- about[about$subject_ref != good, ]
  codes <- function(f) {
    failed <- f$severity %in% c("fatal", "error") & f$layer != "schema"
    op_joined(f$code[failed & !startsWith(f$code, "ENCODING")])
  }
  expect_identical(
    as.character(audit_problems(audit)$category),
    as.character(about$category)
  )
  mine <- valid[valid$subject_ref != sitemap_subject_ref(good), ]
  expect_identical(codes(audit_findings(audit)), codes(mine))
  child <- "-"
  if (!is.null(index)) {
    tree <- op_quiet(discover_sitemaps(index, from = "sitemap"))
    at <- tree$sitemap_url == source
    child <- op_joined(tree$reason[at])
    # The child after it is read all the same.
    expect_identical(tree$status[!at & tree$depth == 1L], "accepted")
  }
  paste(
    op_raised(read_sitemap(source)),
    op_raised(validate_sitemap(source)),
    op_joined(about$category),
    codes(mine),
    child
  )
}

# `cases` is one row per source: its name and the words of failure_row().
expect_failures <- function(cases, source_of, index_of = function(name) NULL) {
  cases <- strsplit(trimws(cases), " +")
  for (case in cases) {
    name <- case[[1L]]
    expect_identical(
      failure_row(source_of(name), index_of(name)),
      paste(case[-1L], collapse = " "),
      label = name
    )
  }
  vapply(cases, `[[`, "", 1L)
}

# Serve `pages`, each also as the first child of its own index.
serve_children <- function(pages, env = parent.frame()) {
  for (name in names(pages)) {
    pages[[paste0("index-", name)]] <- op_index(name, "good.xml")
  }
  pages[["good.xml"]] <- op_urlset("a")
  op_serve(pages, env)
}
index_url <- function(name) op_url("index-", name)

# Documents that no entry point can read, or not whole.
unreadable <- list(
  "cut.xml" = "<urlset><url>",
  "cut.gz" = head(op_gzip(op_urlset("a")), -12L),
  "binary" = as.raw(c(0:31, 200:255)),
  "empty" = "",
  "page.html" = "<!doctype html><html><body>404</body></html>",
  "root.xml" = "<foo><bar/></foo>",
  "feed.xml" = '<feed xmlns="urn:x"><entry/></feed>',
  "utf16.txt" = c(as.raw(c(0xff, 0xfe)), charToRaw(op_url("a"))),
  "large.gz" = op_gzip(strrep("<!-- x -->", 5000L)),
  # R has no name longer than 10,000 bytes, and xml2 makes one of an attribute.
  "name.xml" = sprintf(
    '<urlset %s xmlns:image="%s"><url><loc>%s</loc>%s</url></urlset>',
    op_ns,
    "http://www.google.com/schemas/sitemap-image/1.1",
    op_url("a"),
    sprintf('<image:image %s="1"/>', strrep("a", 10001L))
  )
)

fetch_cases <- c(
  "404 sitemapr_http_error FETCH_FAILED http-error",
  "timeout sitemapr_timeout FETCH_TIMEOUT unfetchable",
  "unreachable sitemapr_transport_error FETCH_FAILED unfetchable",
  "loop sitemapr_redirect_limit FETCH_REDIRECT_LIMIT unfetchable",
  "private sitemapr_scheme_downgrade FETCH_SSRF_BLOCKED blocked",
  "large sitemapr_body_ceiling FETCH_BODY_CEILING_EXCEEDED unfetchable"
)

test_that("a failed fetch is raised for one source and recorded for more", {
  pages <- list(
    "404" = list(status = 404L),
    "timeout" = op_timeout,
    "unreachable" = op_unreachable,
    "loop" = list(status = 302L, headers = list(Location = "/loop")),
    "private" = list(
      status = 302L,
      headers = list(Location = "http://10.0.0.1/")
    ),
    "large" = strrep("x", 3000L)
  )
  withr::local_options(sitemapr.max_bytes = 2000)
  serve_children(pages)
  # read_sitemap() and validate_sitemap() raise the same class.
  both <- sub("^(\\S+) (\\S+)", "\\1 \\2 \\2 fetch", fetch_cases)
  covered <- expect_failures(both, op_url, index_url)
  expect_setequal(covered, names(pages))
})

test_that("an unreadable document is a finding, unless no check can use it", {
  withr::local_options(sitemapr.max_decompressed = 20000)
  gzip <- "UNSUPPORTED_MALFORMED_GZIP"
  html <- "UNSUPPORTED_HTML_MASQUERADE"
  text <- "sitemapr_text_parse_error"
  format <- "sitemapr_unsupported_format ok classification"
  ceiling <- "sitemapr_decompression_limit"
  too_large <- "FETCH_BODY_CEILING_EXCEEDED"
  content <- "sitemapr_xml_content_error"
  cases <- c(
    "cut.xml sitemapr_xml_parse_error ok classification UNSUPPORTED_FORMAT",
    paste("cut.gz sitemapr_decompression_error ok decompression", gzip),
    paste("binary", format, "UNSUPPORTED_FORMAT"),
    paste("empty", format, "UNSUPPORTED_FORMAT"),
    paste("page.html", format, html),
    "root.xml sitemapr_unsupported_root ok classification UNSUPPORTED_ROOT",
    "feed.xml sitemapr_unsupported_feed ok classification UNSUPPORTED_ROOT",
    paste("utf16.txt", text, text, "classification UNSUPPORTED_FORMAT"),
    paste("large.gz", ceiling, ceiling, "decompression", too_large),
    paste("name.xml", content, content, "fetch FETCH_FAILED")
  )
  serve_children(unreadable)
  feed <- startsWith(cases, "feed.xml")
  child <- paste(cases, ifelse(feed, "unsupported-feed", "unparseable"))
  covered <- expect_failures(child, op_url, index_url)
  expect_setequal(covered, names(unreadable))

  dir <- withr::local_tempdir()
  for (name in names(unreadable)) {
    body <- unreadable[[name]]
    writeBin(
      if (is.raw(body)) body else charToRaw(body),
      file.path(dir, name)
    )
  }
  expect_failures(paste(cases, "-"), function(name) file.path(dir, name))
})

test_that("an archive that cannot be read whole is refused", {
  ok <- op_urlset("a")
  noise <- withr::with_seed(1, as.raw(sample(0:255, 6000L, TRUE)))
  archives <- list(
    cut = head(op_gzip(op_tar(list(a.xml = ok))), -12L),
    header = op_gzip(head(op_tar(list(a.xml = strrep(ok, 9L))), 1024L)),
    none = op_gzip(op_tar(list("d/" = ""))),
    files = op_gzip(op_tar(rep(list(a.xml = ok), 5L))),
    inflated = op_gzip(op_tar(list(a.xml = strrep(" ", 20000L)))),
    stored = op_gzip(op_tar(list(a.xml = noise))),
    name = op_gzip(op_tar(list(a.xml = unreadable[["name.xml"]])))
  )
  withr::local_options(
    sitemapr.archive.max_files = 4,
    sitemapr.archive.max_decompressed = 15000,
    sitemapr.archive.max_bytes = 5000
  )
  dir <- withr::local_tempdir()
  for (name in names(archives)) {
    writeBin(archives[[name]], file.path(dir, name))
  }
  gzip <- "ok decompression UNSUPPORTED_MALFORMED_GZIP -"
  tar <- "decompression UNSUPPORTED_MALFORMED_ARCHIVE -"
  empty <- "sitemapr_empty_archive"
  limit <- "sitemapr_archive_limit"
  content <- "sitemapr_xml_content_error"
  covered <- expect_failures(
    c(
      paste("cut sitemapr_decompression_error", gzip),
      paste("header sitemapr_malformed_archive ok", tar),
      paste("none", empty, empty, tar),
      paste("files", limit, "ok decompression DECOMPRESS_TOO_MANY_FILES -"),
      paste("inflated", limit, limit, "decompression FETCH_FAILED -"),
      paste("stored", limit, limit, "decompression FETCH_FAILED -"),
      paste("name", content, content, "fetch FETCH_FAILED -")
    ),
    function(name) file.path(dir, name)
  )
  expect_setequal(covered, names(archives))
})

test_that("a local file that cannot be opened is a fetch failure", {
  gone <- file.path(withr::local_tempdir(), "gone.xml")
  class <- "sitemapr_local_read_error"
  failed <- "fetch FETCH_FAILED -"
  row <- failure_row(gone)
  expect_identical(row, paste(class, class, failed))

  # It passes the check, and is gone when it is opened.
  local_mocked_bindings(assert_local_readable = function(path) invisible(path))
  row <- failure_row(gone)
  expect_identical(row, paste(class, class, failed))
})

test_that("a 404 that the session turns into an error is still a 404", {
  serve_children(list("404" = list(status = 404L)))
  withr::local_options(warn = 2)
  tree <- audit_tree(audit_sitemap(index_url("404")))
  expect_identical(tree$reason, c("http-error", NA))
  audit <- audit_sitemap(op_url("404"))
  expect_identical(audit_findings(audit)$code, "FETCH_FAILED")
  expect_error(
    read_sitemap(op_url("404")),
    "HTTP 404",
    class = "sitemapr_http_error"
  )
})

test_that("options(warn = 2) changes nothing in a result (#171)", {
  serve_children(list("404" = list(status = 404L), "503" = list(status = 503L)))
  results <- function(name) {
    rows <- read_sitemap(index_url(name))
    sources <- attr(rows, "sources")
    list(
      rows = as.data.frame(rows)$loc,
      sources = sources[names(sources) != "timing"],
      problems = attr(rows, "problems"),
      tree = discover_sitemaps(index_url(name), from = "sitemap"),
      found = audit_findings(audit_sitemap(index_url(name)))
    )
  }
  for (name in c("404", "503")) {
    loud <- suppressWarnings(results(name))
    expect_match(loud$problems$message, paste("HTTP", name), info = name)
    strict <- withr::with_options(list(warn = 2), results(name))
    expect_identical(strict, loud, info = name)
  }
})

test_that("an attribute name that R cannot hold is refused", {
  # Elements take the list of a document with entities apart from the rest.
  read <- function(image) {
    read_sitemap(op_file(sprintf(
      '%s<urlset %s xmlns:image="%s"><url><loc>%s</loc>%s</url></urlset>',
      '<!DOCTYPE urlset [<!ENTITY e "v">]>',
      op_ns,
      "http://www.google.com/schemas/sitemap-image/1.1",
      op_url("a"),
      image
    )))
  }
  image <- '<image:image %s="1">&e;</image:image>'
  expect_error(
    read(sprintf(image, strrep("a", 10001L))),
    class = "sitemapr_xml_content_error"
  )
  # One byte less is read.
  expect_identical(nrow(read(sprintf(image, strrep("a", 10000L)))), 1L)
})

# Every way to start a fetch, on a URL and, where it reads one, on a file. Each
# takes the settings: `limits`, `index_limits`, `policy`.
settings_calls <- function(url, local) {
  one <- list(
    read = read_sitemap,
    validate = validate_sitemap,
    ruleset = function(x, ...) validate_sitemap_ruleset(x, "google", ...),
    audit = audit_sitemap,
    stream = function(...) audit_sitemap(..., collect = FALSE)
  )
  many <- list(
    reads = read_sitemaps,
    validates = validate_sitemaps,
    audits = audit_sitemap
  )
  on <- function(calls, x) lapply(calls, function(f) function(...) f(x, ...))
  c(
    on(one, url),
    on(one, local),
    on(many, c(url, local)),
    list(
      root = function(...) audit_sitemap(op_site, from = "root", ...),
      tree = function(limits = fetch_limits(), ...) {
        discover_sitemaps(op_site, limits = limits, ...)
      },
      "tree of one" = function(limits = fetch_limits(), ...) {
        discover_sitemaps(url, from = "sitemap", limits = limits, ...)
      },
      "tree of bytes" = function(limits = fetch_limits(), ...) {
        bytes <- op_index("a.xml")
        discover_sitemaps_from_bytes(bytes, url, limits = limits, ...)
      }
    )
  )
}

test_that("bad settings end every call before its first source (#104)", {
  seen <- op_serve(list("a.xml" = op_urlset("a"), "index.xml" = op_index("a")))
  calls <- settings_calls(op_url("a.xml"), op_file(op_urlset("a")))
  expect_refused <- function(class, message, ...) {
    for (i in seq_along(calls)) {
      cnd <- rlang::catch_cnd(calls[[i]](...), "error")
      expect_s3_class(cnd, class)
      label <- paste(names(calls)[[i]], i)
      expect_match(conditionMessage(cnd), message, fixed = TRUE, label = label)
    }
  }
  limits <- "sitemapr_invalid_limits"
  fields <- "must be a list with `timeout`, `max_redirects`, `max_bytes`."
  for (call in calls) {
    bad <- quote(call(limits = fetch_limits(timeout = -1)))
    expect_error(eval(bad), "`timeout` must be", class = limits)
  }
  for (bad in list(5, "a", list(), list(timeout = 5), NULL)) {
    expect_refused(limits, fields, limits = bad)
  }
  edited <- fetch_limits()
  edited$max_bytes <- "large"
  expect_refused(limits, "`max_bytes` must be", limits = edited)

  policy <- "sitemapr_invalid_request_policy"
  for (bad in list("strict", list(), NULL)) {
    expect_refused(policy, "must be a sitemapr_request_policy", policy = bad)
  }
  edited <- request_policy()
  edited$safety_level <- "none"
  expect_refused(policy, "`safety_level` must be", policy = edited)
  edited <- request_policy()
  edited$retry <- 5
  expect_refused(policy, "`retry` must be", policy = edited)
  edited <- request_policy(retry = request_retry())
  edited$retry$backoff_min <- NA_real_
  expect_refused(policy, "`backoff_min` must be", policy = edited)

  depth <- "must be a list with `max_depth`"
  for (bad in list(5, list(), list(max_depth = 2))) {
    expect_refused(limits, depth, index_limits = bad)
  }
  # A probe has no index.
  for (source in list(op_url("a.xml"), op_file(op_urlset("a")))) {
    expect_error(probe_url(source, limits = 5), class = limits)
    expect_error(probe_url(source, policy = "strict"), class = policy)
  }
  expect_identical(seen$urls, character(0))
})

test_that("bad settings of a page inspection end the call first (#104)", {
  seen <- op_serve(list("a.xml" = op_urlset("a"), "a" = "<html/>"))
  inspect <- function(...) {
    validate_sitemap(op_url("a.xml"), inspect_pages = TRUE, ...)
  }
  class <- "sitemapr_invalid_limits"
  for (bad in list(-1, 0, "a", NA, NULL, Inf, 1:2)) {
    expect_error(inspect(page_sample = bad), "`page_sample`", class = class)
  }
  for (bad in list(5, list(), list(max_pages = 2))) {
    expect_error(inspect(page_limits = bad), "`page_limits`", class = class)
  }
  expect_identical(seen$urls, character(0))
  # A sample may be large.
  full <- inspect(page_mode = "full")
  large <- inspect(page_sample = 1e10)
  expect_identical(attr(full, "page_coverage")$attempted, 1L)
  expect_identical(attr(large, "page_coverage")$attempted, 1L)
})

test_that("a retry or throttle that cannot run is refused (#104)", {
  refused <- list(
    quote(request_retry(max_tries = 1e15)),
    quote(request_retry(max_tries = NA_real_)),
    quote(request_retry(backoff_min = NA_real_)),
    quote(request_retry(backoff_max = "soon")),
    quote(request_retry(backoff_max = NULL)),
    quote(request_retry(backoff_min = -1)),
    quote(request_retry(backoff_max = Inf)),
    quote(request_throttle(min_interval = Inf)),
    quote(request_throttle(requests = 1, window = Inf))
  )
  for (call in refused) {
    expect_error(eval(call), class = "sitemapr_invalid_request_policy")
  }
  expect_identical(request_throttle(requests = Inf, window = 1)$min_interval, 0)

  # What the constructors give passes unchanged.
  policy <- request_policy(
    headers = c("X-Env" = "a"),
    auth = request_auth_bearer("t"),
    retry = request_retry(4, 500, 0.5, 2, TRUE),
    throttle = request_throttle(requests = 3, window = 2),
    max_active = 2,
    carry = "X-Env",
    safety_level = "crawler",
    fetch_allow_ranges = "10.0.0.0/8"
  )
  expect_identical(check_policy_arg(policy), policy)
  expect_identical(check_policy_arg(request_policy()), request_policy())
})

test_that("odd but valid limits work in every call (#104)", {
  op_serve(list("a.xml" = op_urlset("a"), "sitemap.xml" = op_urlset("a")))
  url <- op_url("a.xml")
  # A fraction of a byte, as in a share of some budget, counts as none.
  limits <- fetch_limits(timeout = 0.5, max_redirects = 0, max_bytes = 5000.7)
  expect_identical(limits$max_bytes, 5000)
  limits$note <- "mine"
  expect_identical(read_sitemap(url, limits = limits)$loc, op_url("a"))
  expect_no_error(validate_sitemap(url, limits = limits))
})

test_that("a user agent may be longer than an R name (#104)", {
  op_serve(list("a.xml" = op_urlset("a")))
  read <- read_sitemap(op_url("a.xml"), user_agent = strrep("a", 20000L))
  expect_identical(read$loc, op_url("a"))
})

test_that("a header that is not UTF-8 or no number fails no source", {
  odd <- rawToChar(as.raw(c(0xe9, 0xff)))
  answer <- function(headers, status = 200L) {
    list(status = status, headers = headers, body = op_urlset("a"))
  }
  serve_children(list(
    "charset" = answer(list(
      "Content-Type" = paste0("application/xml; charset=", odd)
    )),
    "negative" = answer(list("Retry-After" = "-1"), 503L),
    "latin" = answer(list("Retry-After" = odd), 503L)
  ))
  url <- op_url("charset")
  audit <- audit_sitemap(c(url, op_url("good.xml")))
  expect_identical(audit_urls(audit)$loc, op_url(c("a", "a")))
  expect_identical(audit_sources(audit)$charset[[1L]], "\u00e9\u00ff")
  expect_false("FETCH_FAILED" %in% audit_findings(audit)$code)
  expect_identical(
    audit_findings(audit)$code,
    validate_sitemaps(c(url, op_url("good.xml")))$code
  )

  # A wait that the server words badly is the policy's own.
  slept <- new.env()
  local_mocked_bindings(
    retry_sleep = function(seconds) slept$s <- c(slept$s, seconds)
  )
  retry <- request_retry(max_tries = 2L, backoff_min = 0.5)
  for (name in c("negative", "latin")) {
    slept$s <- NULL
    read <- op_quiet(read_sitemap(
      index_url(name),
      policy = request_policy(retry = retry)
    ))
    expect_identical(read$loc, op_url("a"))
    expect_identical(slept$s, 0.5)
  }
})
