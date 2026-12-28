# Entries with no usable <loc>: PROTOCOL_LOC_MISSING and its problems (#49).

skip_on_cran()

ml_ns <- "http://www.sitemaps.org/schemas/sitemap/0.9"
ml_doc <- function(root, ..., ns = ml_ns) {
  sprintf('<%s xmlns="%s" xmlns:x="urn:x">%s</%s>', root, ns, paste0(...), root)
}
ml_urlset <- function(...) ml_doc("urlset", ...)
ml_index <- function(...) ml_doc("sitemapindex", ...)
ml_url <- function(loc) sprintf("<url><loc>%s</loc></url>", loc)
ml_child <- function(loc) sprintf("<sitemap><loc>%s</loc></sitemap>", loc)

ml_file <- function(body, gz = FALSE, env = parent.frame()) {
  path <- withr::local_tempfile(
    fileext = if (gz) ".xml.gz" else ".xml",
    .local_envir = env
  )
  con <- if (gz) gzfile(path, "wb") else file(path, "wb")
  on.exit(close(con))
  writeLines(body, con)
  path
}

ml_archive <- function(members, env = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = env)
  path <- withr::local_tempfile(fileext = ".tar.gz", .local_envir = env)
  withr::with_dir(dir, {
    for (name in names(members)) {
      writeLines(members[[name]], name)
    }
    utils::tar(path, names(members), compression = "gzip", tar = "internal")
  })
  path
}

ml_serve <- function(bodies, env = parent.frame()) {
  httr2::local_mocked_responses(
    function(req) {
      body <- bodies[[req$url]]
      if (is.null(body)) {
        return(httr2::response(status_code = 404L, url = req$url))
      }
      httr2::response(
        status_code = 200L,
        url = req$url,
        headers = list("Content-Type" = "application/xml"),
        body = charToRaw(body)
      )
    },
    env = env
  )
}

ml_code <- "PROTOCOL_LOC_MISSING"
ml_findings <- function(f) f[f$code == ml_code, ]

ml_verdict <- function(findings) {
  verdicts <- check_verdicts(findings)
  verdicts[verdicts$code == ml_code, c("verdict", "missed")]
}

# Every view of one source. The audit agrees with the two calls it stands for.
ml_all <- function(x, ...) {
  rows <- suppressWarnings(read_sitemap(x, ...))
  findings <- suppressWarnings(validate_sitemap(x, ...))
  audit <- suppressWarnings(audit_sitemap(x, ...))
  stream <- suppressWarnings(audit_sitemap(x, collect = FALSE, ...))
  expect_identical(audit_urls(audit)$loc, rows$loc)
  for (a in list(audit, stream)) {
    expect_identical(
      as.data.frame(ml_findings(audit_findings(a))),
      as.data.frame(ml_findings(findings))
    )
    expect_identical(
      ml_verdict(audit_findings(a)),
      ml_verdict(findings)
    )
  }
  mine <- function(p) p[p$category == "protocol", ]
  expect_identical(mine(audit_problems(audit)), mine(sitemap_problems(rows)))
  list(
    loc = rows$loc,
    problems = mine(sitemap_problems(rows)),
    all_problems = sitemap_problems(rows),
    findings = ml_findings(findings)
  )
}

ml_state <- function(..., offline = FALSE) {
  audit <- suppressWarnings(audit_sitemap(c(...), offline = offline))
  states <- check_verdicts(audit_findings(audit))
  states$verdict[states$code == ml_code]
}

ml_kept <- "Entry 2 has an empty or missing <loc>; kept without a URL."
ml_outside <- paste(
  "The <url> in position 2 is outside the sitemap's namespace,",
  "so it has no usable <loc>; skipped."
)
ml_url_cases <- list(
  list(entry = "<url></url>", message = ml_kept, loc = NA_character_),
  list(entry = ml_url(" "), message = ml_kept, loc = ""),
  list(
    entry = "<url><x:loc>https://e.com/f</x:loc></url>",
    message = ml_kept,
    loc = NA_character_
  ),
  list(
    entry = '<url xmlns=""><loc>https://e.com/f</loc></url>',
    message = ml_outside,
    loc = character(0)
  ),
  list(
    entry = "<x:url><x:loc>https://e.com/f</x:loc></x:url>",
    message = ml_outside,
    loc = character(0)
  )
)
ml_case_body <- function(case) {
  ml_urlset(ml_url("https://e.com/a"), case$entry, ml_url("https://e.com/b"))
}
ml_case_loc <- function(case) {
  c("https://e.com/a", case$loc, "https://e.com/b")
}
ml_case_ref <- function(case) {
  if (length(case$loc)) "#entry:2" else "#field:url"
}

test_that("a url entry with no usable loc is reported once everywhere", {
  for (case in ml_url_cases) {
    for (gz in c(FALSE, TRUE)) {
      path <- ml_file(ml_case_body(case), gz)
      got <- ml_all(path)
      ref <- paste0(path, ml_case_ref(case))
      expect_identical(got$loc, ml_case_loc(case))
      expect_identical(got$problems$message, case$message)
      expect_identical(got$problems$severity, "warning")
      expect_identical(got$problems$subject_ref, ref)
      expect_identical(got$findings$message, case$message)
      expect_identical(got$findings$severity, "error")
      expect_identical(got$findings$subject_ref, ref)

      probe <- probe_url(path)
      expect_identical(probe$child_count, length(got$loc))
      expect_identical(probe$problems, got$problems)
    }
  }
})

test_that("a url entry with no usable loc is reported on an index child", {
  root <- "https://e.com/index.xml"
  leaf <- "https://e.com/leaf.xml"
  for (case in ml_url_cases) {
    ml_serve(list(
      "https://e.com/index.xml" = ml_index(ml_child(leaf)),
      "https://e.com/leaf.xml" = ml_case_body(case)
    ))
    got <- ml_all(root)
    ref <- paste0(leaf, ml_case_ref(case))
    expect_identical(got$loc, ml_case_loc(case))
    expect_identical(got$problems$message, case$message)
    expect_identical(got$problems$subject_ref, ref)
    expect_identical(got$findings$subject_ref, ref)
    # Submitted together with its index, it is still one finding.
    both <- suppressWarnings(validate_sitemaps(c(root, leaf)))
    expect_identical(ml_findings(both)$message, case$message)
  }
})

test_that("a url entry with no usable loc is reported on its archive member", {
  for (case in ml_url_cases) {
    path <- ml_archive(list(
      "a b.xml" = ml_urlset(ml_url("https://e.com/z")),
      "c d.xml" = ml_case_body(case)
    ))
    member <- paste0(path, "#archive-member:c%20d.xml")
    got <- ml_all(path)
    expect_identical(got$loc, c("https://e.com/z", ml_case_loc(case)))
    expect_identical(got$problems$message, case$message)
    expect_identical(
      got$problems$subject_ref,
      paste0(member, ml_case_ref(case))
    )
    expect_identical(got$findings$message, case$message)
    expect_identical(got$findings$subject_ref, got$problems$subject_ref)
  }
})

test_that("a local index reports its entries with no usable loc", {
  path <- ml_file(ml_index(
    ml_child("https://e.com/s.xml"),
    "<sitemap/>",
    '<sitemap xmlns=""><loc>https://e.com/t.xml</loc></sitemap>'
  ))
  got <- ml_all(path, offline = TRUE)
  messages <- c(
    "Index entry 2 has an empty or missing <loc>; skipped.",
    paste(
      "The <sitemap> in position 3 is outside the sitemap's namespace,",
      "so it has no usable <loc>; skipped."
    )
  )
  refs <- paste0(path, c("#index-child:2:NA", "#field:sitemap"))
  expect_identical(got$problems$message, messages)
  expect_identical(got$problems$subject_ref, refs)
  expect_setequal(got$findings$message, messages)
  expect_setequal(got$findings$subject_ref, refs)
  expect_identical(probe_url(path)$problems, got$problems)
  expect_identical(probe_url(path)$child_count, 2L)
})

test_that("an expanded index reports its entries at every level once", {
  leaf <- "https://e.com/leaf.xml"
  nested <- "https://e.com/nested.xml"
  root <- "https://e.com/index.xml"
  bad <- paste0(
    "<sitemap/>",
    "<x:sitemap><x:loc>https://e.com/no.xml</x:loc></x:sitemap>"
  )
  ml_serve(list(
    "https://e.com/index.xml" = ml_index(ml_child(nested), bad),
    "https://e.com/nested.xml" = ml_index(ml_child(leaf), bad),
    "https://e.com/leaf.xml" = ml_urlset(ml_url("https://e.com/a"))
  ))
  got <- ml_all(root)
  expect_identical(got$loc, "https://e.com/a")
  expect_setequal(
    got$findings$subject_ref,
    c(
      paste0(root, c("#index-child:2:NA", "#field:sitemap")),
      paste0(nested, c("#index-child:2:NA", "#field:sitemap"))
    )
  )
  # The entry without a loc keeps the one problem that names its index.
  old <- grepl(
    "lists a child with an empty or missing",
    got$all_problems$message,
    fixed = TRUE
  )
  expect_identical(sum(old), 2L)
  expect_setequal(
    got$problems$subject_ref,
    paste0(c(root, nested), "#field:sitemap")
  )
})

test_that("entry numbers match those of the entry's other findings", {
  path <- ml_file(ml_urlset(
    '<url xmlns=""/>',
    ml_url("https://e.com/a"),
    "<url><lastmod>nope</lastmod></url>"
  ))
  f <- validate_sitemap(path)
  expect_setequal(
    ml_findings(f)$subject_ref,
    paste0(path, c("#field:url", "#entry:2"))
  )
  expect_identical(
    f$subject_ref[f$code == "PROTOCOL_LASTMOD_INVALID"],
    paste0(path, "#entry:2")
  )
  expect_match(sitemap_problems(read_sitemap(path))$message[1L], "position 1 ")
})

test_that("clean sitemaps stay silent", {
  sm <- function(ns, prefix = "") {
    sprintf(
      "<%surlset%s><%surl><%sloc>https://e.com/a</%sloc></%surl></%surlset>",
      prefix,
      ns,
      prefix,
      prefix,
      prefix,
      prefix,
      prefix
    )
  }
  bodies <- list(
    ml_urlset(ml_url("https://e.com/a")),
    # A foreign element that is no entry, and a foreign loc beside a core one.
    ml_urlset(
      "<x:meta>1</x:meta>",
      "<url><x:loc>f</x:loc><loc>https://e.com/a</loc></url>"
    ),
    ml_urlset(""),
    # Any root namespace, or none, and a 0.9 entry under a root without one.
    sm(""),
    sm(' xmlns="urn:typo"'),
    sm(sprintf(' xmlns:sm="%s"', ml_ns), "sm:"),
    sprintf(
      '<urlset><url xmlns="%s"><loc>https://e.com/a</loc></url></urlset>',
      ml_ns
    ),
    ml_index(ml_child("https://e.com/s.xml"))
  )
  for (body in bodies) {
    path <- ml_file(body)
    got <- ml_all(path, offline = TRUE)
    expect_identical(nrow(got$problems), 0L)
    expect_identical(nrow(got$findings), 0L)
    expect_identical(nrow(probe_url(path)$problems), 0L)
  }
})

test_that("a text sitemap never gets the code, and a feed does", {
  text <- withr::local_tempfile(fileext = ".txt")
  writeLines(c("https://e.com/a", "", "https://e.com/b"), text)
  expect_identical(nrow(ml_all(text)$findings), 0L)
  expect_identical(ml_state(text), "not-applicable")

  feed <- '<rss version="2.0"><channel><item>%s</item></channel></rss>'
  linked <- ml_file(sprintf(feed, "<link>https://e.com/a</link>"))
  expect_identical(nrow(ml_all(linked)$findings), 0L)
  expect_identical(ml_state(linked), "passed")
  other <- ml_file(sprintf(feed, "<title>t</title>"))
  expect_identical(ml_all(other)$findings$subject_type, "entry")
  expect_identical(ml_state(other), "fired")
})

test_that("very many entries with no loc give a bounded report", {
  path <- ml_file(ml_urlset(strrep("<url/>", 5000L)))
  got <- ml_all(path)
  expect_length(got$loc, 5000L)
  expect_identical(nrow(got$findings), 100L)
  expect_identical(nrow(got$problems), 101L)
  expect_identical(
    got$problems$message[101L],
    "4900 more <url> entries have no usable <loc>."
  )
  expect_identical(got$problems$subject_ref[101L], path)
  f <- validate_sitemap(path)
  expect_identical(findings_precap_totals(f)[[ml_code]], 5000L)

  withr::local_options(sitemapr.max_findings_per_code = Inf)
  expect_identical(nrow(sitemap_problems(read_sitemap(path))), 5000L)
})

test_that("the two loc problems are counted and capped apart", {
  withr::local_options(sitemapr.max_findings_per_code = 2L)
  twice <- "<url><loc>https://e.com/%d</loc><loc>https://e.com/x%d</loc></url>"
  path <- ml_file(ml_urlset(
    strrep("<url/>", 5L),
    paste(sprintf(twice, 1:4, 1:4), collapse = "")
  ))
  message <- sitemap_problems(read_sitemap(path))$message
  expect_length(message, 6L)
  expect_setequal(
    message[5:6],
    c(
      "3 more <url> entries have no usable <loc>.",
      "2 more <url> entries have more than one <loc>."
    )
  )
})

test_that("the check passes only when every sitemap was read for it", {
  clean <- ml_file(ml_urlset(ml_url("https://e.com/a")))
  bad <- ml_file(ml_urlset("<url/>"))
  html <- ml_file("<html><body>no</body></html>")
  text <- withr::local_tempfile(fileext = ".txt")
  writeLines("https://e.com/a", text)
  expect_identical(ml_state(clean), "passed")
  expect_identical(ml_state(clean, text), "passed")
  expect_identical(ml_state(bad), "fired")
  expect_identical(ml_state(clean, html), "partial")

  body <- ml_urlset(ml_url("https://e.com/a"))
  expect_identical(ml_state(ml_archive(list("a.xml" = body))), "passed")
  # An index, or a sitemap that does not parse, inside an archive is not read.
  for (unread in list(ml_index(ml_child("https://e.com/s.xml")), "<urlset><")) {
    path <- ml_archive(list("a.xml" = body, "b.xml" = unread))
    expect_identical(ml_state(path), "partial")
    expect_identical(ml_state(clean, path), "partial")
  }

  root <- "https://e.com/index.xml"
  one <- ml_child("https://e.com/ok.xml")
  serve <- function(...) {
    ml_serve(
      list(
        "https://e.com/index.xml" = ml_index(...),
        "https://e.com/ok.xml" = body
      ),
      env = parent.frame()
    )
  }
  serve(one)
  expect_identical(ml_state(root), "passed")
  serve(one, ml_child("https://e.com/gone.xml"))
  expect_identical(ml_state(root), "partial")
})

test_that("a check left open is named in the report", {
  clean <- ml_file(ml_urlset(ml_url("https://e.com/a")))
  html <- ml_file("<html><body>no</body></html>")
  audit <- suppressWarnings(audit_sitemap(c(clean, html)))
  section <- as.character(report_checks_section(audit_findings(audit)))
  expect_match(
    section,
    "PROTOCOL_LOC_MISSING.*>UNSUPPORTED_HTML_MASQUERADE</td>"
  )
})

test_that("a sitemap the run never read keeps the check open", {
  body <- ml_urlset(ml_url("https://e.com/a"))
  clean <- ml_file(body)
  # An index read offline: its children are not fetched.
  index <- ml_file(ml_index(ml_child("https://e.com/s.xml")))
  expect_identical(ml_state(index, clean, offline = TRUE), "partial")
  expect_identical(
    ml_verdict(validate_sitemap(index, offline = TRUE))$missed[[1L]],
    "INDEX_CHILDREN_NOT_READ"
  )
  # An archive member skipped for its name, or for being a feed. A note is no
  # gap.
  named <- ml_archive(list("a.xml" = body, "sitemap" = ml_urlset("<url/>")))
  expect_identical(ml_state(named), "partial")
  feed <- '<rss version="2.0"><channel/></rss>'
  fed <- ml_archive(list("a.xml" = body, "f.xml" = feed))
  expect_identical(ml_state(fed), "partial")
  other <- ml_archive(list("a.xml" = body, "note.md" = "x"))
  expect_identical(ml_state(other), "passed")

  # A sitemap that robots.txt declares and that cannot be fetched.
  ml_serve(list("https://e.com/ok.xml" = body))
  root_state <- function(...) {
    audit <- suppressWarnings(audit_sitemap(
      "https://e.com/",
      from = "root",
      use_known_paths = FALSE,
      robots_txt = paste0("Sitemap: https://e.com/", c(...), collapse = "\n")
    ))
    states <- check_verdicts(audit_findings(audit))
    states$verdict[states$code == ml_code]
  }
  expect_identical(root_state("ok.xml"), "passed")
  expect_identical(root_state("ok.xml", "gone.xml"), "partial")
})

test_that("a child listed again is no unread sitemap", {
  ok <- ml_child("https://e.com/ok.xml")
  ml_serve(list(
    "https://e.com/index.xml" = ml_index(
      ok,
      ml_child("https://e.com/nested.xml")
    ),
    "https://e.com/nested.xml" = ml_index(ok),
    "https://e.com/ok.xml" = ml_urlset(ml_url("https://e.com/a"))
  ))
  expect_identical(ml_state("https://e.com/index.xml"), "passed")
})

test_that("an entry with no loc past an expansion limit has a problem", {
  root <- "https://e.com/index.xml"
  ml_serve(list(
    "https://e.com/index.xml" = ml_index(
      ml_child("https://e.com/ok.xml"),
      ml_child("https://e.com/more.xml"),
      "<sitemap/>"
    ),
    "https://e.com/ok.xml" = ml_urlset(ml_url("https://e.com/a"))
  ))
  for (limits in list(
    index_limits(max_children = 1L),
    index_limits(max_total_sitemaps = 1L)
  )) {
    got <- list(
      sitemap_problems(suppressWarnings(read_sitemap(
        root,
        index_limits = limits
      ))),
      audit_problems(suppressWarnings(audit_sitemap(
        root,
        index_limits = limits
      )))
    )
    for (p in got) {
      # Once, from the entry itself or as part of the document.
      said <- grepl("empty or missing <loc>", p$message, fixed = TRUE)
      expect_identical(sum(said), 1L)
    }
  }
})

test_that("the report says when there was no XML sitemap to check", {
  text <- withr::local_tempfile(fileext = ".txt")
  writeLines("https://e.com/a", text)
  audit <- audit_sitemap(text)
  section <- as.character(report_checks_section(audit_findings(audit)))
  expect_match(
    section,
    "PROTOCOL_LOC_MISSING.*>Text sitemap</td>"
  )
  expect_identical(ml_state(text), "not-applicable")
})
