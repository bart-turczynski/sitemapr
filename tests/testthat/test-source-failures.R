# The failures of a file or a server that each entry point handles, all in one
# table (#68). One submitted source raises them in read_sitemap() and
# validate_sitemap(), several sources and an audit record them, and an index
# records them for its child. Any other error is a bug, and ends the call.

skip_if_not_installed("httr2")

# What every way in makes of `source`, one word each:
#   read, validate  the class one submitted source raises, or "ok"
#   problem         the category of the problem that a list of sources and an
#                   audit record
#   finding         the code of the finding that they record
#   child           why the tree rejects it as a child of an index
failure_row <- function(source, index = NULL) {
  good <- op_file(op_urlset("good"))
  many <- op_quiet(read_sitemap(c(good, source)))
  valid <- op_quiet(validate_sitemap(c(good, source)))
  audit <- op_quiet(audit_sitemap(source))
  expect_true(op_url("good") %in% many$loc)
  about <- problems(many)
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
    tree <- op_quiet(sitemap_tree(index, from = "sitemap"))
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
  "404 sitemapr_entrypoint_error FETCH_FAILED http-error",
  "timeout sitemapr_timeout FETCH_TIMEOUT unfetchable",
  "unreachable sitemapr_transport_error FETCH_FAILED unfetchable",
  "loop sitemapr_redirect_limit FETCH_FAILED unfetchable",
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
  ceiling <- "sitemapr_body_ceiling"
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
    paste("large.gz", ceiling, ceiling, "fetch FETCH_BODY_CEILING_EXCEEDED"),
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
    member = op_gzip(op_tar(list(a.xml.gz = head(op_gzip(ok), -12L)))),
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
      paste("member sitemapr_decompression_error", gzip),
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
  expect_identical(tree$reason, c("unfetchable", NA))
  audit <- audit_sitemap(op_url("404"))
  expect_identical(audit_findings(audit)$code, "FETCH_FAILED")
  expect_error(
    read_sitemap(op_url("404")),
    "HTTP 404",
    class = "sitemapr_caller_error"
  )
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

test_that("a call's own bad settings are recorded for every source", {
  op_serve(list("a.xml" = op_urlset("a")))
  url <- op_url("a.xml")
  local <- op_file(op_urlset("a"))
  bad <- function() fetch_limits(timeout = -1)
  class <- "sitemapr_invalid_limits"
  expect_error(read_sitemap(url, limits = bad()), class = class)
  expect_error(validate_sitemap(url, limits = bad()), class = class)
  audit <- op_quiet(audit_sitemap(url, limits = bad()))
  expect_identical(audit_findings(audit)$code, "FETCH_FAILED")
  # Limits are read only for a fetch.
  expect_identical(nrow(read_sitemap(local, limits = bad())), 1L)
  expect_identical(nrow(audit_urls(audit_sitemap(local, limits = bad()))), 1L)
  expect_no_error(validate_sitemap(local, limits = bad()))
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
    validate_sitemap(c(url, op_url("good.xml")))$code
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
