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
  said <- sitemap_problems(out)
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
  expect_identical(sitemap_problems(out)$severity, "info")
  expect_match(
    sitemap_problems(out)$message,
    "non-sitemap .csv file",
    fixed = TRUE
  )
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
      class = "sitemapr_decompression_limit",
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
    sitemap_problems(out)$message,
    "Skipped c.gz: non-sitemap .gz file."
  )
})

# ---- one member at a time ----------------------------------------------------

am_news <- function(n) {
  item <- paste0(
    "<news:news><news:publication><news:name>N</news:name>",
    "<news:language>en</news:language></news:publication>",
    "<news:publication_date>2024-01-02</news:publication_date>",
    "<news:title>T</news:title></news:news>"
  )
  url <- sprintf("<url><loc>%s</loc>%s</url>", op_url(n), item)
  sprintf(
    "<urlset %s xmlns:news=\"%s\">%s</urlset>",
    op_ns,
    sitemap_xml_ns[["news"]],
    paste(url, collapse = "")
  )
}

am_links <- function(path, ...) {
  to <- c(...)
  links <- sprintf(
    "<xhtml:link rel=\"alternate\" hreflang=\"%s\" href=\"%s\"/>",
    names(to),
    op_url(to)
  )
  sprintf(
    "<url><loc>%s</loc>%s</url>",
    op_url(path),
    paste(links, collapse = "")
  )
}

am_linked <- function(...) {
  sprintf(
    "<urlset %s xmlns:xhtml=\"%s\">%s</urlset>",
    op_ns,
    sitemap_xml_ns[["xhtml"]],
    paste0(...)
  )
}

test_that("the URLs of each member are counted on their own", {
  withr::local_options(
    sitemapr.max_url_count = 5,
    sitemapr.max_news_per_file = 3
  )
  counts <- c("PROTOCOL_URL_COUNT_EXCEEDED", "PROTOCOL_NEWS_COUNT_EXCEEDED")
  fits <- am_archive(
    "a.xml" = op_urlset(1:4, lastmod = 2020:2023),
    "b.xml" = op_urlset(5:8, lastmod = 2020:2023),
    "c.txt" = paste(op_url(9:12), collapse = "\n"),
    "d.xml" = am_news(13:15),
    "e.xml" = am_news(16:18)
  )
  expect_identical(nrow(am_found(fits, counts)), 0L)

  over <- am_archive(
    "a.xml" = op_urlset(1:4),
    "b c.xml" = op_urlset(5:10),
    "d.txt" = paste(op_url(11:16), collapse = "\n"),
    "e.xml" = am_news(17:20)
  )
  found <- am_found(over, counts)
  expect_setequal(
    paste(found$code, found$subject_ref),
    paste(
      counts[c(1, 1, 2)],
      am_ref(over, c("b%20c.xml", "d.txt", "e.xml"))
    )
  )
  expect_match(found$message[found$code == counts[[1L]]], "has 6 URL entries")
})

test_that("entries are compared and numbered within their member", {
  codes <- c(
    "PROTOCOL_DUPLICATE_LOC",
    "PROTOCOL_LASTMOD_ALL_IDENTICAL",
    "PROTOCOL_LASTMOD_INVALID",
    "PROTOCOL_LOC_MISSING"
  )
  # One dated entry in each, the same date and the same address.
  apart <- am_archive("a.xml" = op_urlset("1"), "b.xml" = op_urlset("1"))
  expect_identical(nrow(am_found(apart, codes)), 0L)

  path <- am_archive(
    "a.xml" = op_urlset(1:3, lastmod = 2020:2022),
    "b.xml" = op_urlset(c("4", "5", "4")),
    "c.xml" = sub(
      "</urlset>",
      "<url/><url xmlns=''/></urlset>",
      op_urlset(6:7, lastmod = c("2024", "nope")),
      fixed = TRUE
    )
  )
  found <- am_found(path, codes)
  expect_setequal(
    paste(found$code, found$subject_ref),
    paste(
      codes[c(1, 2, 3, 4, 4)],
      am_ref(
        path,
        c("b.xml", "b.xml", "c.xml", "c.xml", "c.xml"),
        c("#entry:3", "", "#entry:2", "#entry:3", "#field:url")
      )
    )
  )
  # As sitemap_problems() names an entry.
  missing <- found[found$code == "PROTOCOL_LOC_MISSING", ]
  expect_setequal(
    op_quiet(sitemap_problems(read_sitemap(path)))$subject_ref,
    missing$subject_ref
  )
  expect_setequal(missing$subject_type, c("entry", "field"))
})

test_that("a member has the findings of the same file alone", {
  lines <- c(op_url(c("7", "7", "a b")), "", "relative")
  bodies <- list(
    "a.xml" = am_linked(
      am_links("1", en = "1", de = "2"),
      am_links("2", en = "1", xx1 = "2"),
      "<url><loc>/relative</loc><priority>7</priority></url>"
    ),
    "b.xml" = op_urlset(c("1", "1", "3"), lastmod = "2024-02-31"),
    "c.xml" = op_urlset("4 5"),
    "d.txt" = paste(lines, collapse = "\n"),
    "empty.xml" = op_urlset()
  )
  path <- do.call(am_archive, bodies)
  shown <- c("code", "severity", "subject_type", "message", "layer")
  rows <- function(found, base) {
    found <- found[found$layer != "schema", ]
    data.frame(
      found[shown],
      rest = sub(base, "", found$subject_ref, fixed = TRUE)
    )
  }
  sorted <- function(x) {
    x <- x[do.call(order, x), ]
    rownames(x) <- NULL
    x
  }
  all <- am_found(path)
  for (name in names(bodies)) {
    base <- am_ref(path, name)
    alone <- op_file(bodies[[name]])
    own <- all[startsWith(all$subject_ref, base), ]
    expect_identical(
      sorted(rows(own, base)),
      sorted(rows(am_found(alone), alone)),
      info = name
    )
  }
  expect_true(all(startsWith(all$subject_ref, am_ref(path, ""))))
})

test_that("a link to a page of another member leads out of the sitemap", {
  # As one to a page of another child of an index does.
  one <- am_linked(am_links("1", en = "1", de = "2"), am_links("3"))
  two <- am_linked(am_links("2", de = "2"))
  hreflang <- function(found) found$code[startsWith(found$code, "HREFLANG_")]
  path <- am_archive("a.xml" = one, "b.xml" = two)
  op_serve(list(
    "index.xml" = op_index("a.xml", "b.xml"),
    "a.xml" = one,
    "b.xml" = two
  ))
  split <- hreflang(am_found(path))
  expect_false("HREFLANG_NON_RECIPROCAL" %in% split)
  expect_setequal(split, hreflang(am_found(op_url("index.xml"))))
  # In one file the link back is known to be missing.
  both <- am_archive(
    "a.xml" = am_linked(
      am_links("1", en = "1", de = "2"),
      am_links("2", de = "2")
    )
  )
  expect_true("HREFLANG_NON_RECIPROCAL" %in% hreflang(am_found(both)))
})

test_that("each member answers for its own checks", {
  path <- am_archive(
    "a.xml" = op_urlset(1:2, lastmod = 2020:2021),
    "b.xml" = op_urlset(3:4, lastmod = c("2020", "nope")),
    "none.xml" = op_urlset()
  )
  found <- op_quiet(validate_sitemap(path))
  checks <- attr(found, "source_checks")
  invalid <- checks[checks$code == "PROTOCOL_LASTMOD_INVALID", ]
  expect_identical(
    invalid$state[match(
      am_ref(path, c("a.xml", "b.xml", "none.xml")),
      invalid$source
    )],
    c("passed", "fired", "not-applicable")
  )
  expect_false(path %in% checks$source)

  # What every member passed is passed: the archive itself leaves nothing open.
  good <- am_archive(
    "a.xml" = op_urlset(1:2, lastmod = 2020:2021),
    "b.xml" = op_urlset(3:4, lastmod = 2020:2021)
  )
  verdicts <- check_verdicts(validate_sitemap(good))
  passed <- verdicts$code[verdicts$verdict == "passed"]
  expect_in(
    c(
      "PROTOCOL_URL_COUNT_EXCEEDED",
      "PROTOCOL_DUPLICATE_LOC",
      "PROTOCOL_LOC_MISSING",
      "PROTOCOL_LASTMOD_ALL_IDENTICAL",
      "PROTOCOL_LASTMOD_INVALID",
      "PROTOCOL_SIZE_EXCEEDED",
      "UNSUPPORTED_MALFORMED_GZIP"
    ),
    passed
  )
})

test_that("a member is compressed or not, and no archive", {
  path <- am_archive(
    "a.xml" = op_urlset("1"),
    "b.txt" = op_url("2"),
    "c.xml.gz" = op_gzip(op_urlset("3")),
    "d.xml" = "<urlset><url>"
  )
  for (out in list(
    op_quiet(validate_sitemap(path)),
    op_quiet(audit_findings(audit_sitemap(path)))
  )) {
    seen <- findings_evidence(out)
    state <- function(stage, ref) {
      seen$state[seen$stage == stage & seen$source == ref]
    }
    refs <- am_ref(path, c("a.xml", "b.txt", "c.xml.gz", "d.xml"))
    gzip <- vapply(refs, state, "", stage = "gzip", USE.NAMES = FALSE)
    expect_identical(gzip, c("excluded", "excluded", "checked", "excluded"))
    archive <- vapply(refs, state, "", stage = "archive", USE.NAMES = FALSE)
    expect_identical(archive, rep("excluded", 4L))
    expect_identical(state("text-blank", refs[[2L]]), "checked")
    expect_identical(state("archive", path), "checked")
  }
})

test_that("members with one name share one set of checks", {
  member <- function(date) op_urlset(1:2, lastmod = c("2020", date))
  members <- list("a.xml" = member("2021"), "b.xml" = member("nope"))
  names(members) <- c("a.xml", "a.xml")
  path <- do.call(am_archive, members)
  found <- op_quiet(validate_sitemap(path))
  expect_identical(
    found$subject_ref[found$code == "PROTOCOL_LASTMOD_INVALID"],
    am_ref(path, "a.xml", "#entry:2")
  )
  checks <- attr(found, "source_checks")
  expect_identical(anyDuplicated(checks[c("source", "code")]), 0L)
  state <- checks$state[checks$code == "PROTOCOL_LASTMOD_INVALID"]
  expect_identical(state, "fired")
})

test_that("an entity hides nothing of another member", {
  dtd <- "<!DOCTYPE urlset [<!ENTITY e '<lastmod>2024</lastmod>'>]>"
  hidden <- sub("</loc>", "</loc>&e;", op_urlset(1:2), fixed = TRUE)
  path <- am_archive(
    "a.xml" = paste0(dtd, hidden),
    "b.xml" = op_urlset(3:4, lastmod = 2020:2021)
  )
  checks <- attr(op_quiet(validate_sitemap(path)), "source_checks")
  checks <- checks[checks$code == "PROTOCOL_LASTMOD_INVALID", ]
  state <- checks$state[match(am_ref(path, c("a.xml", "b.xml")), checks$source)]
  expect_identical(state, c("blocked", "passed"))
})
