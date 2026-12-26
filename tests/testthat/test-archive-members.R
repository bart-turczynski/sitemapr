# Each member of an archive is a file of its own (#67, #152): one that is
# damaged is lost alone, and the checks of a sitemap see one member at a time.

am_archive <- function(..., env = parent.frame()) {
  op_file(op_gzip(op_tar(list(...))), ".tar.gz", env = env)
}

am_cut <- function(body) utils::head(op_gzip(body), -12L)

am_ref <- function(path, member, rest = "") {
  sprintf("%s#archive-member:%s%s", path, member, rest)
}

# The findings with one of `codes`, as `code ref`.
am_found <- function(path, codes = NULL, ...) {
  out <- as.data.frame(op_quiet(validate_sitemap(path, ...)))
  if (!is.null(codes)) {
    out <- out[out$code %in% codes, ]
  }
  out
}

# ---- damaged members ---------------------------------------------------------

test_that("a damaged gzip member costs that member only", {
  path <- am_archive(
    "a.xml" = op_urlset("a"),
    "c.xml.gz" = am_cut(op_urlset("c")),
    "d.txt.gz" = am_cut(op_url("d")),
    "b.xml" = op_urlset("b")
  )
  out <- op_quiet(read_sitemap(path))
  expect_identical(out$loc, op_url(c("a", "b")))
  said <- problems(out)
  expect_identical(said$severity, c("warning", "warning"))
  expect_identical(said$subject_ref, am_ref(path, c("c.xml.gz", "d.txt.gz")))
  expect_match(
    said$message,
    paste(
      "^Member [cd]\\.(xml|txt)\\.gz could not be decompressed: The gzip",
      "stream is corrupt or truncated.*[^.]; skipped\\.$"
    )
  )

  found <- am_found(path, "UNSUPPORTED_MALFORMED_GZIP")
  expect_identical(found$subject_ref, said$subject_ref)
  expect_identical(found$message, said$message)
  expect_identical(found$severity, c("error", "error"))
  expect_identical(found$layer, c("decompression", "decompression"))
  expect_identical(found$subject_type, c("source", "source"))

  audit <- op_quiet(audit_sitemap(path))
  expect_identical(audit_urls(audit)$loc, op_url(c("a", "b")))
  expect_true("UNSUPPORTED_MALFORMED_GZIP" %in% audit_findings(audit)$code)
})

test_that("checks that a damaged member missed are not passed", {
  path <- am_archive(
    "a.xml" = op_urlset("a"),
    "c.xml.gz" = am_cut(op_urlset("c"))
  )
  verdicts <- check_verdicts(op_quiet(validate_sitemap(path)))
  state <- function(code) verdicts$verdict[verdicts$code == code]
  expect_identical(state("UNSUPPORTED_MALFORMED_GZIP"), "fired")
  expect_identical(state("PROTOCOL_DUPLICATE_LOC"), "partial")
  expect_identical(state("PROTOCOL_LASTMOD_INVALID"), "partial")
})

test_that("a damaged member that is no sitemap by its name is passed over", {
  path <- am_archive(
    "a.xml" = op_urlset("a"),
    "data.csv.gz" = am_cut("1,2,3")
  )
  out <- read_sitemap(path)
  expect_identical(out$loc, op_url("a"))
  expect_identical(problems(out)$severity, "info")
  expect_match(problems(out)$message, "non-sitemap .csv file", fixed = TRUE)
  expect_identical(
    nrow(am_found(path, "UNSUPPORTED_MALFORMED_GZIP")),
    0L
  )
})

test_that("a member past the size limit still ends the read", {
  withr::local_options(sitemapr.archive.max_decompressed = 20000)
  bomb <- op_gzip(strrep(" ", 50000L))
  good <- op_urlset("a")
  archives <- list(
    whole = am_archive("a.xml" = good, "b.xml.gz" = bomb),
    # Damaged as well: what was inflated before the end is too much already.
    cut = am_archive("a.xml" = good, "b.xml.gz" = utils::head(bomb, -9L)),
    after = am_archive("c.xml.gz" = am_cut(good), "b.xml.gz" = bomb),
    name = am_archive("a.xml" = good, "b.bin.gz" = bomb)
  )
  for (kind in names(archives)) {
    path <- archives[[kind]]
    expect_error(
      op_quiet(read_sitemap(path)),
      class = "sitemapr_body_ceiling",
      info = kind
    )
    audit <- op_quiet(audit_sitemap(path))
    expect_identical(nrow(audit_urls(audit)), 0L, info = kind)
    codes <- audit_findings(audit)$code
    expect_true("FETCH_BODY_CEILING_EXCEEDED" %in% codes, info = kind)
  }
})

test_that("a member named .gz that is not compressed is read", {
  path <- am_archive(
    "a.xml.gz" = op_urlset("a"),
    "b.txt.gz" = op_url("b"),
    "c.gz" = op_urlset("c")
  )
  out <- read_sitemap(path)
  expect_identical(out$loc, op_url(c("a", "b")))
  expect_identical(
    problems(out)$message,
    "Skipped c.gz: non-sitemap .gz file."
  )
})
