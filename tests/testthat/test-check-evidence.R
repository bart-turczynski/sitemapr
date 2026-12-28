# What each stage records about each kind of input (R/check-evidence.R, #63).

skip_on_cran()

sitemap_ns <- "http://www.sitemaps.org/schemas/sitemap/0.9"

urlset_xml <- function(locs = character(), fields = "", attrs = "") {
  sprintf(
    '<?xml version="1.0"?>\n<urlset xmlns="%s"%s>%s</urlset>',
    sitemap_ns,
    attrs,
    paste(
      sprintf("<url><loc>%s</loc>%s</url>", locs, fields),
      collapse = ""
    )
  )
}

index_xml <- function(locs) {
  sprintf(
    '<?xml version="1.0"?>\n<sitemapindex xmlns="%s">%s</sitemapindex>',
    sitemap_ns,
    paste(
      ifelse(
        is.na(locs),
        "<sitemap/>",
        sprintf("<sitemap><loc>%s</loc></sitemap>", locs)
      ),
      collapse = ""
    )
  )
}

site <- function(path) paste0("https://ex.com/", path)

evidence_corpus <- function(...) test_path("fixtures", "corpus", ...)

# The states recorded for each stage, "checked+missed" where there are several.
# `source` limits them to one source.
stage_states <- function(findings, source = NULL) {
  rows <- findings_evidence(findings)
  if (!is.null(source)) {
    rows <- rows[rows$source %in% source, ]
  }
  tapply(rows$state, rows$stage, function(x) {
    paste(sort(unique(x)), collapse = "+")
  })
}

stages_in <- function(states, state) {
  found <- names(states)[states == state]
  check_stage_names[check_stage_names %in% found]
}

stage_reason <- function(findings, stage, state = "missed") {
  rows <- findings_evidence(findings)
  sort(unique(rows$reason[rows$stage == stage & rows$state == state]))
}

not_asked <- c(
  "robots-sitemap",
  "robots-read",
  "robots-rules",
  "page-fetch",
  "page-canonical",
  "page-canonical-target",
  "page-meta-robots",
  "page-xrobots",
  "page-hreflang",
  "discovery",
  "page-limits"
)

# Every stage after `stage`, for a source that stopped there.
stages_after <- function(stage) {
  at <- match(stage, check_source_stages)
  check_source_stages[(at + 1L):length(check_source_stages)]
}

# Each source says something about each stage. One that does not is a gap.
expect_answers <- function(findings) {
  missed <- unlist(check_verdicts(findings)$missed)
  expect_false(no_evidence %in% missed)
}

# The stages a call did not ask for are left out.
expect_stages <- function(findings, checked, missed = character()) {
  states <- stage_states(findings)
  # Silence is no answer: each stage says something.
  expect_setequal(names(states), check_stage_names)
  expect_answers(findings)
  states <- states[setdiff(names(states), not_asked)]
  has <- function(state) {
    names(states)[grepl(state, states, fixed = TRUE)]
  }
  expect_setequal(has("checked"), c(checked, "report"))
  expect_setequal(has("missed"), setdiff(missed, not_asked))
}

opened <- c("encoding", "format", "root", "engine-format")
url_stages <- check_stage_groups$url

test_that("one table gives every active code a stage", {
  expect_identical(anyDuplicated(check_stages$code), 0L)
  expect_setequal(check_stages$code, findings_active_codes()$code)
  # A source that stops at a stage misses the later ones, so the order counts.
  expect_identical(
    check_source_stages[1:9],
    c(
      "fetch",
      "robots-sitemap",
      "gzip",
      "archive",
      "encoding",
      "format",
      "root",
      "feed-dialect",
      "engine-format"
    )
  )
  strict <- findings_registry()
  strict <- strict$code[which(
    strict$status == "active" & strict$is_strict_only
  )]
  expect_setequal(
    check_stage_codes(c(check_strict_stages, "lastmod-time")),
    strict
  )
})

test_that("a local XML sitemap records what it was checked for", {
  f <- validate_sitemap(evidence_corpus("xml", "valid-core.xml"))
  expect_stages(
    f,
    checked = c(
      opened,
      "namespace",
      "schema",
      "missing-loc",
      url_stages,
      "url-count",
      "size",
      "tag-limits",
      "priority",
      "changefreq",
      "lastmod-format",
      "lastmod-time",
      "lastmod-identical"
    ),
    missed = "url-scope"
  )
  expect_identical(stage_reason(f, "fetch", "excluded"), "Local file")
})

test_that("a sitemap without entries has nothing to check them for", {
  f <- validate_sitemap(evidence_corpus("xml", "empty-urlset.xml"))
  expect_stages(
    f,
    checked = c(opened, "namespace", "schema", "size")
  )
  # The entries of a text sitemap do not speak for an empty XML one beside it.
  tar <- withr::local_tempfile(fileext = ".tar.gz")
  withr::with_tempdir({
    writeLines(urlset_xml(), "a.xml")
    writeLines("https://ex.com/x", "b.txt")
    utils::tar(tar, c("a.xml", "b.txt"), "gzip", tar = "internal")
  })
  expect_identical(
    stage_states(validate_sitemap(tar))[["missing-loc"]],
    "excluded"
  )
})

test_that("an unknown namespace leaves the schema check undone", {
  f <- validate_sitemap(evidence_corpus("xml", "bad-namespace.xml"))
  states <- stage_states(f)
  expect_identical(states[["namespace"]], "checked")
  expect_identical(states[["schema"]], "missed")
  expect_identical(stage_reason(f, "schema"), "SCHEMA_UNKNOWN_NAMESPACE")
})

test_that("a gzip file is checked as one, and as the sitemap in it", {
  states <- stage_states(validate_sitemap(
    evidence_corpus("compressed", "valid.xml.gz")
  ))
  expect_identical(states[["gzip"]], "checked")
  expect_identical(states[["archive"]], "excluded")
  expect_identical(states[["schema"]], "checked")
})

test_that("a text sitemap has line checks, and no XML ones", {
  f <- validate_sitemap(evidence_corpus("text", "valid.txt"))
  expect_stages(
    f,
    checked = c(
      opened,
      "url-absolute",
      "url-host",
      "url-rules",
      "url-duplicate",
      "url-count",
      "size",
      "text-blank",
      "text-length"
    ),
    missed = "url-scope"
  )

  path <- withr::local_tempfile(fileext = ".txt")
  writeBin(
    c(charToRaw("https://ex.com/a\nhttps://ex.com/"), as.raw(0xff)),
    path
  )
  f <- validate_sitemap(path)
  expect_identical(stage_states(f)[["url-absolute"]], "checked+missed")
  expect_identical(
    stage_reason(f, "url-absolute"),
    "Lines that are not valid UTF-8"
  )
})

test_that("a feed has entries, and no sitemap schema", {
  path <- withr::local_tempfile(fileext = ".xml")
  writeLines(
    paste0(
      '<rss version="2.0"><channel><item><link>https://ex.com/a</link>',
      "<pubDate>Mon, 01 Jan 2024 00:00:00 GMT</pubDate></item></channel></rss>"
    ),
    path
  )
  expect_stages(
    validate_sitemap(path),
    checked = c(
      opened,
      "missing-loc",
      url_stages,
      "url-count",
      "size",
      "tag-limits",
      "lastmod-format",
      "lastmod-time"
    ),
    missed = "url-scope"
  )
})

test_that("a source that is no sitemap misses every later stage", {
  ends <- function(path, checked, stage) {
    f <- validate_sitemap(path)
    expect_stages(f, checked, stages_after(stage))
    expect_identical(stage_reason(f, "schema"), unique(f$code))
  }
  ends(
    evidence_corpus("xml", "html-as-sitemap.html"),
    c("encoding", "format"),
    "format"
  )
  ends(
    evidence_corpus("xml", "malformed.xml"),
    c("encoding", "format"),
    "format"
  )
  ends(
    evidence_corpus("text", "empty.txt"),
    c("encoding", "format"),
    "format"
  )
  ends(
    evidence_corpus("xml", "unsupported-root.xml"),
    c("encoding", "format", "root"),
    "feed-dialect"
  )
  ends(evidence_corpus("compressed", "invalid.gz"), "gzip", "gzip")
})

test_that("each member of an archive has its schema checked", {
  f <- validate_sitemap(evidence_corpus("compressed", "valid.tar.gz"))
  expect_stages(
    f,
    checked = c(
      opened,
      "gzip",
      "archive",
      "namespace",
      "schema",
      "missing-loc",
      url_stages,
      "url-count",
      "size",
      "tag-limits"
    ),
    missed = "url-scope"
  )
})

test_that("a text sitemap named .xml in an archive leaves its checks open", {
  # The checks of an archive that count as passed.
  passed <- function(...) {
    members <- list(...)
    tar <- withr::local_tempfile(fileext = ".tar.gz")
    withr::with_tempdir({
      for (name in names(members)) {
        writeLines(members[[name]], name)
      }
      utils::tar(tar, names(members), "gzip", tar = "internal")
    })
    lapply(
      list(validate_sitemap(tar), audit_sitemap(tar)$findings),
      function(f) {
        expect_answers(f)
        verdicts <- check_verdicts(f)
        verdicts$code[verdicts$verdict == "passed"]
      }
    )
  }
  xml <- urlset_xml("https://ex.com/a")
  urls <- "https://ex.com/a"
  lines <- c("https://ex.com/b", "relative", "https://ex.com/b")
  open <- check_stages$code[
    check_stages$stage %in%
      c(check_stage_groups$url, check_stage_groups$text, "url-count")
  ]
  expect_true(all(
    c("PROTOCOL_URL_NOT_ABSOLUTE", "PROTOCOL_DUPLICATE_LOC") %in% open
  ))
  with <- passed("a.xml" = xml, "c.txt" = urls, "b.xml" = lines)
  for (codes in with) {
    expect_identical(intersect(codes, open), character())
  }
  # A README is no sitemap, whatever it says, and closes nothing.
  plain <- passed("a.xml" = xml, "c.txt" = urls)
  for (name in c("README.md", "README")) {
    readme <- do.call(
      passed,
      c(list("a.xml" = xml, "c.txt" = urls), stats::setNames(list(lines), name))
    )
    for (i in 1:2) {
      expect_identical(
        intersect(readme[[i]], open),
        intersect(plain[[i]], open)
      )
      expect_true("PROTOCOL_URL_NOT_ABSOLUTE" %in% readme[[i]])
    }
  }
})

test_that("an index read offline says that its sitemaps were not read", {
  f <- validate_sitemap(
    evidence_corpus("xml", "valid-index.xml"),
    offline = TRUE
  )
  states <- stage_states(f)
  expect_identical(states[["schema"]], "checked+missed")
  expect_identical(states[["url-absolute"]], "checked+missed")
  expect_identical(states[["index-children"]], "missed")
  expect_identical(stage_reason(f, "schema"), "INDEX_CHILDREN_NOT_READ")

  empty <- validate_sitemap(evidence_corpus("xml", "index-empty.xml"))
  expect_identical(stage_states(empty)[["schema"]], "checked")
  expect_identical(stage_states(empty)[["index-children"]], "excluded")
})

index_site <- function() {
  kids <- c("a.xml", "gone.xml", "nested.xml", "t.txt", "bad.xml", "none.xml")
  map <- list(
    index_xml(site(kids)),
    urlset_xml(site(1:3)),
    index_xml(c(NA, site("index.xml"))),
    "https://ex.com/x\n",
    "<foo><",
    urlset_xml()
  )
  names(map) <- site(c("index.xml", setdiff(kids, "gone.xml")))
  map
}

test_that("each sitemap an index lists has evidence of its own", {
  local_index_server(index_site())
  f <- suppressWarnings(validate_sitemap(site("index.xml")))
  of <- function(path) stage_states(f, site(path))

  expect_identical(
    stages_in(of("gone.xml"), "missed"),
    check_source_stages
  )
  expect_identical(of("a.xml")[["url-rules"]], "checked")
  expect_identical(of("a.xml")[["schema"]], "checked")
  expect_identical(of("a.xml")[["encoding"]], "checked")
  expect_identical(of("a.xml")[["missing-loc"]], "checked")
  expect_identical(of("t.txt")[["schema"]], "excluded")
  expect_identical(of("t.txt")[["text-length"]], "missed")
  expect_identical(of("bad.xml")[["format"]], "checked")
  expect_identical(of("bad.xml")[["missing-loc"]], "missed")
  expect_identical(of("none.xml")[["url-rules"]], "excluded")
  for (path in c("a.xml", "t.txt", "none.xml", "index.xml")) {
    expect_identical(of(path)[["size"]], "checked", label = path)
  }
  # The sitemap it does not name was not read, whatever its size.
  expect_identical(of("nested.xml")[["size"]], "checked+missed")
  expect_identical(of("bad.xml")[["size"]], "missed")
  expect_identical(of("none.xml")[["missing-loc"]], "excluded")
  expect_identical(of("nested.xml")[["url-rules"]], "missed")
  # Its own entries were looked at, and one of them names no sitemap.
  expect_identical(of("nested.xml")[["missing-loc"]], "checked+missed")
  expect_identical(of("index.xml")[["index-children"]], "checked")
  # The cycle back to it is no gap.
  expect_identical(of("index.xml")[["schema"]], "checked")
})

test_that("validation and audits record the same evidence", {
  local_index_server(index_site())
  url <- site("index.xml")
  expected <- findings_evidence(suppressWarnings(validate_sitemap(url)))
  collected <- suppressWarnings(audit_sitemap(url))
  streamed <- suppressWarnings(audit_sitemap(url, collect = FALSE))
  expect_identical(findings_evidence(audit_findings(collected)), expected)
  expect_identical(findings_evidence(audit_findings(streamed)), expected)
  expect_answers(audit_findings(streamed))

  files <- list.files(evidence_corpus(), recursive = TRUE, full.names = TRUE)
  for (path in files) {
    findings <- validate_sitemap(path, offline = TRUE)
    expect_identical(
      findings_evidence(audit_findings(audit_sitemap(path, offline = TRUE))),
      findings_evidence(findings),
      label = path
    )
    expect_answers(findings)
  }
})

test_that("children that fare alike share one profile", {
  kids <- site(sprintf("s%d.xml", 1:40))
  map <- stats::setNames(
    c(list(index_xml(kids)), rep(list(urlset_xml(site("p"))), 40L)),
    c(site("index.xml"), kids)
  )
  local_index_server(map)
  f <- validate_sitemap(site("index.xml"))
  evidence <- findings_manifest_ruleset(f)$evidence
  expect_true(all(kids %in% evidence$sources$source))
  expect_lt(length(evidence$profiles), 12L)
  expect_identical(
    sort(names(evidence$profiles)),
    sort(unique(evidence$sources$profile))
  )
})

test_that("a limit that cut an index short is the reason for the gap", {
  local_index_server(index_site())
  f <- suppressWarnings(validate_sitemap(
    site("index.xml"),
    index_limits = index_limits(max_total_sitemaps = 1, max_total_urls = Inf)
  ))
  expect_identical(
    stage_reason(f, "url-rules"),
    "INDEX_TOTAL_SITEMAPS_EXCEEDED"
  )
  states <- stage_states(f)
  expect_match(states[["index-sitemap-budget"]], "checked")
  expect_match(states[["index-url-budget"]], "not-requested")

  f <- suppressWarnings(validate_sitemap(
    site("index.xml"),
    index_limits = index_limits(max_total_urls = 2)
  ))
  states <- stage_states(f, site("a.xml"))
  expect_identical(states[["format"]], "checked")
  expect_identical(states[["url-rules"]], "missed")
})

test_that("a source that failed is a gap beside a clean one, in any order", {
  local_index_server(stats::setNames(
    list(urlset_xml(site("p"))),
    site("a.xml")
  ))
  run <- function(paths) suppressWarnings(validate_sitemaps(site(paths)))
  f <- run(c("a.xml", "gone.xml"))
  expect_identical(stage_states(f)[["url-rules"]], "checked+missed")
  expect_identical(stage_reason(f, "url-rules"), "FETCH_FAILED")
  expect_identical(stage_states(f), stage_states(run(c("gone.xml", "a.xml"))))

  # A local source that raised a condition has no fetch to miss.
  path <- withr::local_tempfile(fileext = ".tar.gz")
  writeBin(memCompress(raw(1024L), "gzip"), path)
  expect_identical(
    failed_source_evidence("UNSUPPORTED_MALFORMED_ARCHIVE", TRUE)$state,
    c("excluded", "excluded", "stopped")
  )
})

test_that("a check for strict mode alone does not apply in non-strict mode", {
  path <- evidence_corpus("text", "blank-lines.txt")
  strict <- stage_states(validate_sitemap(path))
  loose <- validate_sitemap(path, mode = "non-strict")
  expect_identical(strict[["text-blank"]], "checked")
  expect_identical(stage_states(loose)[["text-blank"]], "excluded")
  expect_identical(
    stage_reason(loose, "text-blank", "excluded"),
    "Strict mode only"
  )
})

test_that("a return link from outside the sitemap is a gap", {
  link <- function(path) {
    sprintf(
      '<xhtml:link rel="alternate" hreflang="en" href="%s"/>',
      path
    )
  }
  states <- function(...) {
    path <- withr::local_tempfile(fileext = ".xml")
    xhtml <- ' xmlns:xhtml="http://www.w3.org/1999/xhtml"'
    writeLines(
      urlset_xml(site(c("a", "b")), paste0(...), attrs = xhtml),
      path
    )
    stage_states(validate_sitemap(path))[["hreflang-return"]]
  }
  expect_identical(states(link(site("b"))), "checked")
  expect_identical(states(link("https://other.example/")), "missed")
  expect_identical(
    states(link(site("b")), link("https://other.example/")),
    "checked+missed"
  )
  expect_identical(states(""), "excluded")
})

test_that("a call says which checks it did not ask for, and how to", {
  path <- evidence_corpus("xml", "valid-core.xml")
  f <- validate_sitemap(path)
  expect_setequal(
    stages_in(stage_states(f), "not-requested"),
    not_asked
  )
  expect_identical(
    stage_reason(f, "robots-rules", "not-requested"),
    "audit_sitemap(checks = \"robots\")"
  )
  expect_identical(
    stage_reason(f, "page-fetch", "not-requested"),
    "validate_sitemap(inspect_pages = TRUE)"
  )
  withr::local_options(sitemapr.max_findings_per_code = Inf)
  states <- stage_states(validate_sitemap(path))
  expect_identical(states[["report"]], "not-requested")
})

test_that("a robots check that could not run is not a pass", {
  local_mocked_bindings(robotstxtr_available = function() FALSE)
  f <- suppressWarnings(validate_sitemap(
    evidence_corpus("xml", "valid-core.xml"),
    check_robots = TRUE
  ))
  expect_identical(stage_states(f)[["robots-rules"]], "not-requested")
  expect_identical(
    stage_reason(f, "robots-rules", "not-requested"),
    evidence_no_robotstxtr()
  )
})

test_that("robots.txt is evidence for the URLs it was read for", {
  skip_if_no_robots_check()
  states <- function(locs) {
    path <- withr::local_tempfile(fileext = ".xml")
    writeLines(urlset_xml(locs), path)
    with_robots(stage_states(validate_sitemap(path, check_robots = TRUE)))
  }
  allowed <- "https://allow.example/a"
  unread <- "https://boom.example/a"
  both <- states(c(allowed, unread))
  expect_identical(both[["robots-rules"]], "checked+missed")
  expect_identical(both[["robots-read"]], "checked")
  expect_identical(both[["robots-sitemap"]], "excluded")
  expect_identical(states(allowed)[["robots-rules"]], "checked")
  expect_identical(states(unread)[["robots-rules"]], "missed")
  expect_identical(states("/a")[["robots-rules"]], "excluded")
})

evidence_page <- function(...) {
  args <- utils::modifyList(
    list(
      requested_url = site("p"),
      request_user_agent = "test",
      outcome = "usable_body",
      final_url = site("p"),
      hops = list(list(status = 200L)),
      terminal_headers = list("content-type" = "text/html"),
      body = charToRaw("<html><head></head></html>")
    ),
    list(...)
  )
  do.call(page_fetch_artifact, args)
}

test_that("a page is evidence for what could be read of it", {
  states <- function(art, declared = TRUE) {
    evidence <- page_artifact_evidence(art, declared)
    stats::setNames(evidence$state, evidence$stage)[check_stage_groups$page]
  }
  same <- function(x, state) all(x == state)

  whole <- states(evidence_page())
  expect_identical(whole[["page-meta-robots"]], "checked")
  expect_identical(whole[["page-canonical"]], "checked")
  expect_identical(whole[["page-canonical-target"]], "excluded")
  expect_identical(whole[["page-hreflang"]], "excluded")

  cut <- states(evidence_page(outcome = "partial"))
  expect_identical(cut[["page-xrobots"]], "checked")
  expect_true(same(
    cut[c("page-meta-robots", "page-canonical", "page-hreflang")],
    "missed"
  ))
  expect_identical(
    states(evidence_page(outcome = "partial"), FALSE)[["page-hreflang"]],
    "excluded"
  )

  # So is a page of which the server sent only a range.
  part <- evidence_page()
  part$hops[[1L]]$status <- 206L
  expect_identical(states(part), cut)

  # A page nobody read had nothing to compare without links in the sitemap.
  gone <- evidence_page(outcome = "http_status")
  expect_identical(states(gone)[["page-hreflang"]], "missed")
  expect_identical(states(gone, FALSE)[["page-hreflang"]], "excluded")
  expect_identical(states(gone, FALSE)[["page-canonical"]], "missed")

  pdf <- list("content-type" = "application/pdf")
  pdf <- states(evidence_page(terminal_headers = pdf))
  expect_identical(pdf[["page-meta-robots"]], "excluded")
  expect_identical(pdf[["page-canonical"]], "excluded")

  gone <- list(list(status = 404L))
  gone <- states(evidence_page(outcome = "http_status", hops = gone))
  expect_identical(gone[["page-fetch"]], "checked")
  expect_true(same(gone[-1L], "missed"))
  expect_true(same(states(evidence_page(outcome = "transport_fail")), "missed"))
})

test_that("pages left out by the sample or a limit are gaps", {
  run <- function(...) {
    page_inspection_run(
      site(c("p1", "p2", "p3")),
      fetch = function(url, ...) {
        evidence_page(requested_url = url, final_url = url)
      },
      ...
    )
  }
  subjects <- list(
    loc = site(c("p1", "p2", "p3")),
    base = rep(site("s.xml"), 3L),
    alt = vector("list", 3L)
  )
  rows <- function(run) evidence_rows(page_evidence(run, subjects))
  sampled <- rows(run(sample_size = 1L))
  expect_true(all(sampled$source == site("s.xml")))
  fetched <- sampled[sampled$stage == "page-fetch", ]
  expect_setequal(fetched$state, c("checked", "missed"))
  expect_true("Not in the sample of pages" %in% fetched$reason)

  budget <- page_limits(max_pages = 1L)
  stopped <- rows(run(mode = "full", budget = budget))
  expect_true(
    "The page inspection limit was reached (max_pages)" %in% stopped$reason
  )
  expect_false("missed" %in% rows(run(mode = "full"))$state)

  none <- evidence_rows(page_evidence(page_inspection_run("/a"), list()))
  expect_true(all(none$state == "excluded"))
})

test_that("discovery is evidence only when robots.txt was read", {
  local_index_server(stats::setNames(
    list(urlset_xml(site("p"))),
    site("a.xml")
  ))
  audit <- function(...) {
    out <- suppressWarnings(audit_sitemap(
      site(""),
      from = "root",
      use_known_paths = FALSE,
      ...
    ))
    audit_findings(out)
  }
  declared <- function(paths) {
    paste0("Sitemap: ", site(paths), collapse = "\n")
  }
  f <- audit(robots_txt = declared("a.xml"))
  expect_identical(stage_states(f)[["discovery"]], "checked")
  expect_identical(stage_states(f)[["url-rules"]], "checked")

  f <- audit(robots_txt = declared(c("a.xml", "gone.xml")))
  expect_identical(stage_states(f)[["url-rules"]], "checked+missed")

  f <- audit(robots_txt = "User-agent: *")
  expect_identical(stage_states(f)[["discovery"]], "excluded")
  expect_identical(stage_reason(f, "url-rules"), "No sitemap was found")

  # A site without a robots.txt has nothing to declare.
  expect_identical(stage_states(audit())[["discovery"]], "excluded")
})

test_that("recording needs neither a sink nor anything to record", {
  expect_null(record_evidence(NULL, "a", stage_evidence("fetch", "checked")))
  sink <- layer_sink_new()
  record_evidence(sink, character(), stage_evidence("fetch", "checked"))
  record_evidence(sink, "a", NULL)
  expect_null(sink_evidence(sink, "strict"))
  expect_error(stage_evidence("no such stage", "checked"))
  expect_error(stage_evidence("fetch", "passed"))
  expect_null(findings_evidence(empty_findings_contract()))
})

test_that("a sitemap gets one schema finding wherever it is (#155)", {
  # `<priorty>` is lost, so something has to name it.
  page <- urlset_xml("https://ex.com/1")
  typo <- sub("</loc>", "</loc><priorty>0.5</priorty>", page, fixed = TRUE)
  local_index_server(stats::setNames(
    list(
      index_xml(site("in.xml")),
      index_xml(site(c("a.xml", "none.xml"))),
      typo,
      urlset_xml()
    ),
    site(c("index.xml", "in.xml", "a.xml", "none.xml"))
  ))
  messages <- function(f) f$message[f$code == "SCHEMA_INVALID"]
  own <- lapply(site(c("a.xml", "none.xml")), validate_sitemap)
  expect_match(messages(own[[1L]]), "priorty", fixed = TRUE)
  below <- validate_sitemap(site("index.xml"))
  expect_setequal(messages(below), unlist(lapply(own, messages)))
  audit <- audit_sitemap(site("index.xml"))
  expect_identical(messages(audit_findings(audit)), messages(below))

  tar <- op_file(op_gzip(op_tar(list(a.xml = typo))), ".tar.gz")
  packed <- validate_sitemap(tar)
  expect_identical(messages(packed), messages(own[[1L]]))
  expect_true("schema" %in% attr(packed, "layers_run"))
  expect_identical(
    packed$subject_ref[packed$code == "SCHEMA_INVALID"],
    paste0(tar, "#archive-member:a.xml#field:priorty")
  )
})
