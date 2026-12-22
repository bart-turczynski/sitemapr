test_that("a directory-only tar is a whole-archive decompression failure", {
  path <- withr::local_tempfile(fileext = ".tar.gz")
  # A single ustar directory header followed by two end-of-archive blocks.
  tar <- raw(1536L)
  tar[1:2] <- charToRaw("d/")
  tar[125:135] <- charToRaw("00000000000")
  tar[157] <- charToRaw("5")
  tar[258:262] <- charToRaw("ustar")
  con <- gzfile(path, "wb")
  writeBin(tar, con)
  close(con)

  expect_error(validate_sitemap(path), class = "sitemapr_empty_archive")
  audit <- audit_sitemap(path)
  expect_identical(audit_problems(audit)$category, "decompression")
  findings <- audit_findings(audit)
  expect_identical(findings$code, "UNSUPPORTED_MALFORMED_ARCHIVE")
  expect_identical(findings$layer, "decompression")
  expect_identical(findings$severity, "error")
  expect_identical(findings$subject_type, "archive-member")
  expect_identical(findings$subject_ref, sitemap_subject_ref(path))
  expect_match(findings$message, "no regular-file members", fixed = TRUE)
  expect_identical(validate_sitemaps(c(path, path))$code, findings$code)
})

test_that("a local tar with only end markers is an empty archive", {
  expect_false(local_archive_payload(raw(512L)))
  expect_false(local_archive_payload(raw(1025L)))
  binary <- raw(1536L)
  binary[1536L] <- as.raw(1L)
  expect_false(local_archive_payload(binary))
  for (size in c(1024L, 10240L)) {
    path <- withr::local_tempfile(fileext = ".tar.gz")
    con <- gzfile(path, "wb")
    writeBin(raw(size), con)
    close(con)

    expect_error(read_sitemap(path), class = "sitemapr_empty_archive")
    expect_error(validate_sitemap(path), class = "sitemapr_empty_archive")
    audit <- audit_sitemap(path)
    expect_identical(audit_problems(audit)$category, "decompression")
    findings <- audit_findings(audit)
    expect_identical(findings$code, "UNSUPPORTED_MALFORMED_ARCHIVE")
    expect_identical(findings$layer, "decompression")
    expect_identical(validate_sitemaps(c(path, path))$code, findings$code)
  }
})

test_that("text sitemaps with a non-UTF-8 BOM fail classification", {
  path <- withr::local_tempfile(fileext = ".txt")
  for (bom in list(c(0xff, 0xfe), c(0, 0, 0xfe, 0xff))) {
    writeBin(c(as.raw(bom), charToRaw("https://ex.com/a\n")), path)
    audit <- audit_sitemap(path)
    expect_identical(audit_problems(audit)$category, "classification")
    findings <- audit_findings(audit)
    expect_false("FETCH_FAILED" %in% findings$code)
    row <- findings[findings$code == "UNSUPPORTED_FORMAT", ]
    expect_identical(row$layer, "classification")
    expect_identical(row$severity, "error")
    expect_identical(row$subject_type, "source")
    expect_identical(row$subject_ref, sitemap_subject_ref(path))
    states <- report_check_states(
      audit_urls(audit),
      audit_sources(audit),
      findings
    )
    expect_identical(states$state[states$code == "UNSUPPORTED_FORMAT"], "fired")
    encoding <- c("ENCODING_BOM_DETECTED", "ENCODING_NOT_UTF8")
    # UTF-32 reaches byte-level validation via the binary fallback.
    expected <- if (length(bom) == 2L) "not-run" else "fired"
    expect_identical(states$state[states$code %in% encoding], rep(expected, 2L))
  }
})
