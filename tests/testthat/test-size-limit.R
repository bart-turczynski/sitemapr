# The 50 MB limit on the uncompressed size, for every kind of file (#67).

skip_on_cran()

size_ns <- 'xmlns="http://www.sitemaps.org/schemas/sitemap/0.9"'
size_urlset <- sprintf(
  "<urlset %s><url><loc>https://ex.com/a</loc></url></urlset>",
  size_ns
)
size_index <- function(...) {
  sprintf(
    "<sitemapindex %s>%s</sitemapindex>",
    size_ns,
    paste0("<sitemap><loc>", c(...), "</loc></sitemap>", collapse = "")
  )
}

# One document of each kind a sitemap can be, with its file extension.
size_docs <- list(
  urlset = c(size_urlset, ".xml"),
  no_entries = c(sprintf("<urlset %s></urlset>", size_ns), ".xml"),
  index = c(size_index("https://ex.com/a.xml"), ".xml"),
  no_children = c(sprintf("<sitemapindex %s/>", size_ns), ".xml"),
  text = c("https://ex.com/a\nhttps://ex.com/b\n", ".txt"),
  rss = c(
    paste0(
      '<rss version="2.0"><channel><item><link>https://ex.com/a</link>',
      "</item></channel></rss>"
    ),
    ".xml"
  ),
  atom = c(
    paste0(
      '<feed xmlns="http://www.w3.org/2005/Atom"><entry>',
      '<link href="https://ex.com/a"/></entry></feed>'
    ),
    ".xml"
  )
)

size_gz <- function(x) {
  path <- withr::local_tempfile()
  con <- gzfile(path, "wb")
  writeBin(charToRaw(x), con)
  close(con)
  readBin(path, "raw", file.size(path))
}

size_file <- function(body, ext, env = parent.frame()) {
  path <- withr::local_tempfile(fileext = ext, .local_envir = env)
  writeBin(if (is.raw(body)) body else charToRaw(body), path)
  path
}

size_tar <- function(..., env = parent.frame()) {
  members <- list(...)
  path <- withr::local_tempfile(fileext = ".tar.gz", .local_envir = env)
  withr::with_tempdir({
    for (name in names(members)) {
      body <- members[[name]]
      writeBin(if (is.raw(body)) body else charToRaw(body), name)
    }
    utils::tar(path, names(members), "gzip", tar = "internal")
  })
  path
}

with_size_limit <- function(limit, code) {
  withr::with_options(list(sitemapr.max_uncompressed_bytes = limit), code)
}

# The refs of the size findings, the same from validation and from an audit,
# whether or not that keeps its rows.
size_refs <- function(x, limit) {
  offline <- file.exists(x)
  found <- with_size_limit(limit, {
    list(
      suppressWarnings(validate_sitemap(x, offline = offline)),
      suppressWarnings(audit_sitemap(x, offline = offline))$findings,
      suppressWarnings(
        audit_sitemap(x, collect = FALSE, offline = offline)
      )$findings
    )
  })
  refs <- lapply(found, function(f) {
    over <- f[f$code == "PROTOCOL_SIZE_EXCEEDED", ]
    expect_true(all(over$severity == "error"))
    expect_true(all(over$subject_type == "document"))
    # Whether it fired or not, the check ran.
    verdicts <- check_verdicts(f)
    expect_true(
      verdicts$verdict[verdicts$code == "PROTOCOL_SIZE_EXCEEDED"] %in%
        c("fired", "passed", "partial")
    )
    over$subject_ref
  })
  expect_identical(refs[[2L]], refs[[1L]])
  expect_identical(refs[[3L]], refs[[1L]])
  refs[[1L]]
}

test_that("a file of any kind is held to its uncompressed size", {
  for (kind in names(size_docs)) {
    doc <- size_docs[[kind]][[1L]]
    ext <- size_docs[[kind]][[2L]]
    plain <- size_file(doc, ext)
    packed <- size_file(size_gz(doc), paste0(ext, ".gz"))
    for (path in c(plain, packed)) {
      expect_length(size_refs(path, nchar(doc)), 0L)
      expect_identical(size_refs(path, nchar(doc) - 1), path, label = kind)
    }
  }
})

test_that("each sitemap of an index is held to its own size", {
  root <- "https://ex.com/i.xml"
  body <- function(kind) size_docs[[kind]][[1L]]
  pad <- strrep(" ", 400)
  urls <- paste0("https://ex.com/", c("u.xml", "u.gz", "t.txt", "n.xml"))
  # Children without entries, and one listed twice, by way of a nested index.
  more <- paste0("https://ex.com/", c("e.xml", "r.xml"))
  map <- list(
    size_index(urls),
    paste0(size_urlset, pad),
    size_gz(paste0(size_urlset, pad)),
    paste0(body("text"), pad),
    paste0(size_index(more, urls[[1L]]), pad),
    paste0(body("no_entries"), pad),
    paste0(body("rss"), pad)
  )
  names(map) <- c(root, urls, more)
  size <- function(x) if (is.raw(x)) nchar(size_urlset) + 400 else nchar(x)
  sizes <- vapply(map, size, numeric(1L))
  httr2::local_mocked_responses(function(req) {
    body <- map[[req$url]]
    httr2::response(
      200L,
      url = req$url,
      body = if (is.raw(body)) body else charToRaw(body)
    )
  })
  expect_length(size_refs(root, max(sizes)), 0L)
  expect_setequal(size_refs(root, 0), names(map))
  for (url in names(map)) {
    expect_setequal(
      size_refs(root, sizes[[url]] - 1),
      names(sizes)[sizes >= sizes[[url]]]
    )
  }
  # Submitted alone, a child gets the same finding.
  child <- function(x) {
    f <- suppressWarnings(validate_sitemap(x))
    f <- f[f$code == "PROTOCOL_SIZE_EXCEEDED" & f$subject_ref == urls[[2L]], ]
    c(f$severity, f$message, f$subject_type)
  }
  with_size_limit(300, expect_identical(child(root), child(urls[[2L]])))
})

test_that("each sitemap in an archive is held to its own size", {
  big <- paste0(size_urlset, strrep(" ", 1000))
  small <- size_urlset
  tar <- size_tar(
    "small.xml" = small,
    "big.xml" = big,
    "packed.xml.gz" = size_gz(big),
    "list.txt" = "https://ex.com/t\n",
    "note.md" = strrep("x", 5000)
  )
  member <- function(name) paste0(tar, "#archive-member:", name)
  over <- member(c("big.xml", "packed.xml.gz"))
  expect_setequal(size_refs(tar, nchar(big) - 1), over)
  expect_length(size_refs(tar, nchar(big)), 0L)

  # Together they are over the limit, and neither is alone.
  two <- size_tar(
    "a.xml" = small,
    "b.xml" = sub("/a<", "/b<", small, fixed = TRUE)
  )
  expect_length(size_refs(two, nchar(small)), 0L)
})

test_that("a sitemap an archive holds but does not read has a size too", {
  long <- strrep(" ", 1000)
  tar <- size_tar(
    "a.xml" = size_urlset,
    "index.xml" = paste0(size_docs$index[[1L]], long),
    "feed.rss" = paste0(size_docs$rss[[1L]], long),
    "cut.xml" = paste0("<urlset><url>", long),
    "cut-index.xml" = paste0("<sitemapindex><sitemap>", long),
    "cut.txt" = paste0("<urlset><url>", long),
    "other.xml" = paste0("<feed><a/></feed>", long)
  )
  # One that does not parse, or is no sitemap, gets none, as a file would not.
  refs <- paste0(tar, "#archive-member:", c("feed.rss", "index.xml"))
  expect_setequal(size_refs(tar, 1000), refs)
})

test_that("a file that is no sitemap has no sitemap size", {
  long <- strrep(" ", 100)
  for (doc in c("<foo/>", "<urlset", "<!doctype html><html></html>")) {
    path <- size_file(paste0(doc, long), ".xml")
    f <- with_size_limit(10, suppressWarnings(validate_sitemap(path)))
    expect_false("PROTOCOL_SIZE_EXCEEDED" %in% f$code, label = doc)
    verdicts <- check_verdicts(f)
    expect_identical(
      verdicts$verdict[verdicts$code == "PROTOCOL_SIZE_EXCEEDED"],
      "not-run"
    )
  }
})

test_that("the size limit does not move the extraction limits", {
  tar <- size_tar("a.xml" = size_urlset)
  with_size_limit(1, expect_identical(nrow(read_sitemap(tar)), 1L))
  withr::local_options(sitemapr.archive.max_decompressed = 600)
  expect_error(validate_sitemap(tar), class = "sitemapr_archive_limit")
})
