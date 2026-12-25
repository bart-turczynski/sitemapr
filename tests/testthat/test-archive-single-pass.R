# A local archive is opened, inflated and walked once per call, whatever the
# call makes of it (#68).

# Count what `expr` does to the archive at `path`: how often the file is opened,
# which gzip streams are inflated, how often the tar is walked and which entries
# are read. The value of `expr` comes along.
archive_work <- function(path, expr) {
  work <- new.env()
  work$opened <- character(0)
  work$inflated <- character(0)
  work$walks <- 0L
  work$entries <- character(0)
  inflate <- gzip_decompress
  walk <- tar_read_entries
  read <- archive_read_entry
  local_mocked_bindings(
    gzip_decompress = function(bytes, ...) {
      work$inflated <- c(work$inflated, rlang::hash(bytes))
      inflate(bytes, ...)
    },
    tar_read_entries = function(...) {
      work$walks <- work$walks + 1L
      walk(...)
    },
    archive_read_entry = function(e, ...) {
      work$entries <- c(work$entries, e$name)
      read(e, ...)
    }
  )
  # readBin() on a path opens it with file(), as would gzfile() or a copy.
  openers <- c("file", "gzfile", "bzfile", "xzfile")
  note <- function(description) work$opened <- c(work$opened, description)
  for (opener in openers) {
    suppressMessages(trace(
      opener,
      tracer = bquote(.(note)(description)),
      print = FALSE,
      where = baseenv()
    ))
  }
  withr::defer(suppressMessages(untrace(openers, where = baseenv())))
  work$value <- op_quiet(tryCatch(expr, error = identity))
  work$opens <- sum(work$opened == path)
  work$outer <- sum(
    work$inflated == rlang::hash(readBin(path, "raw", file.size(path)))
  )
  work
}

expect_one_pass <- function(work, entries, info) {
  expect_identical(work$opens, 1L, info = info)
  expect_identical(work$outer, 1L, info = info)
  # The outer stream and each compressed member, once each.
  expect_identical(anyDuplicated(work$inflated), 0L, info = info)
  expect_identical(work$walks, as.integer(length(entries) > 0L), info = info)
  expect_identical(work$entries, entries, info = info)
}

test_that("each entry point reads an archive in one pass", {
  members <- list(
    "plain.xml" = op_urlset("plain"),
    "packed.xml.gz" = op_gzip(op_urlset("packed", lastmod = "nope")),
    "README.md" = "# not a sitemap",
    "broken.xml" = "<urlset><url>",
    "after.xml" = op_urlset("after"),
    "caf\u00e9.txt.gz" = op_gzip(op_url("text")),
    "wide.txt" = c(as.raw(c(0xff, 0xfe)), charToRaw("x"))
  )
  path <- op_file(op_gzip(op_tar(members)), ".tar.gz")
  calls <- list(
    read = read_sitemap,
    validate = validate_sitemap,
    audit = audit_sitemap,
    stream = function(x) audit_sitemap(x, on_urls = function(rows, source) NULL)
  )
  got <- lapply(calls, function(call) archive_work(path, call(path)))
  for (name in names(got)) {
    expect_one_pass(got[[name]], names(members), name)
  }

  read <- got$read$value
  expect_identical(read$loc, op_url(c("plain", "packed", "after", "text")))
  expect_identical(
    as.character(problems(read)$severity),
    c("info", "warning", "warning")
  )
  audit <- got$audit$value
  expect_identical(
    as.data.frame(audit_urls(audit)),
    as.data.frame(read)[names(audit_urls(audit))]
  )
  expect_identical(audit_problems(audit), problems(read))
  for (one in list(audit, got$stream$value)) {
    found <- audit_findings(one)
    expect_identical(found, got$validate$value)
    expect_identical(
      check_verdicts(found),
      check_verdicts(got$validate$value)
    )
  }
  expect_true(all(
    c("PROTOCOL_LASTMOD_INVALID", "UNSUPPORTED_FORMAT") %in%
      audit_findings(audit)$code
  ))
})

test_that("a damaged archive is not read again to find that out", {
  tar <- op_tar(list(
    "a.xml" = op_urlset("a"),
    "b.xml.gz" = head(op_gzip(op_urlset("b")), -12L),
    "c.xml" = op_urlset("c")
  ))
  cases <- list(
    # The stream around the tar, and one inside it.
    outer = list(head(op_gzip(tar), -12L), character(0)),
    inner = list(op_gzip(tar), c("a.xml", "b.xml.gz"))
  )
  for (name in names(cases)) {
    path <- op_file(cases[[name]][[1L]], ".tar.gz")
    entries <- cases[[name]][[2L]]
    read <- archive_work(path, read_sitemap(path))
    expect_one_pass(read, entries, name)
    expect_s3_class(read$value, "sitemapr_decompression_error")
    valid <- archive_work(path, validate_sitemap(path))
    expect_one_pass(valid, entries, name)
    audit <- archive_work(path, audit_sitemap(path))
    expect_one_pass(audit, entries, name)
    # The rows are lost, and what the checks made of it is not.
    expect_identical(audit_findings(audit$value), valid$value)
    expect_identical(valid$value$code, "UNSUPPORTED_MALFORMED_GZIP")
    problem <- audit_problems(audit$value)$message
    expect_match(problem, conditionMessage(read$value), fixed = TRUE)
  }
})
