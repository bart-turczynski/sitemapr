# The classes and fields of errors and warnings, as ?sitemapr_conditions has
# them (#146).

skip_on_cran()

skip_if_not_installed("httr2")

cd_raised <- function(expr) rlang::catch_cnd(expr, "error")
cd_warnings <- function(expr) {
  seen <- new.env()
  withCallingHandlers(expr, warning = function(cnd) {
    seen$heard <- c(seen$heard, list(cnd))
    invokeRestart("muffleWarning")
  })
  seen$heard
}
cd_site <- "https://a.test/"

test_that("one class catches every failed fetch, with its address and status", {
  moved <- "https://b.test/gone"
  scripted_net(list(
    "https://a.test/404" = net_answer("", status = 404L),
    "https://a.test/moved" = net_moved(moved),
    "https://b.test/gone" = net_answer("", status = 410L),
    "https://a.test/slow" = net_timeout(),
    "https://a.test/to-slow" = net_moved("https://a.test/slow"),
    "https://a.test/loop" = net_moved("https://a.test/loop"),
    "https://a.test/large" = net_answer(strrep("x", 3000L)),
    "https://a.test/down" = net_moved("http://a.test/plain")
  ))
  cases <- list(
    list("404", "sitemapr_http_error", "https://a.test/404", 404L),
    list("moved", "sitemapr_http_error", moved, 410L),
    list(
      "dead",
      "sitemapr_transport_error",
      "https://a.test/dead",
      NA_integer_
    ),
    list("slow", "sitemapr_timeout", "https://a.test/slow", NA_integer_),
    list("to-slow", "sitemapr_timeout", "https://a.test/slow", NA_integer_),
    list("loop", "sitemapr_redirect_limit", "https://a.test/loop", NA_integer_),
    list("large", "sitemapr_body_ceiling", "https://a.test/large", 200L),
    list("down", "sitemapr_ssrf_blocked", "http://a.test/plain", NA_integer_)
  )
  limits <- fetch_limits(max_bytes = 2000)
  for (case in cases) {
    given <- paste0(cd_site, case[[1L]])
    for (call in list(read_sitemap, validate_sitemap)) {
      cnd <- expect_no_warning(cd_raised(call(given, limits = limits)))
      expect_s3_class(cnd, case[[2L]])
      expect_s3_class(cnd, "sitemapr_fetch_error")
      expect_s3_class(cnd, "sitemapr_source_error")
      expect_s3_class(cnd, "sitemapr_error")
      expect_identical(cnd$url, case[[3L]])
      expect_identical(cnd$status, case[[4L]])
      expect_identical(cnd$source, given)
    }
  }
  refused <- cd_raised(read_sitemap("http://127.0.0.1/"))
  expect_s3_class(refused, "sitemapr_ssrf_blocked")
  expect_identical(refused$status, NA_integer_)
})

test_that("a source in an error has no login", {
  scripted_net(list("https://a.test" = net_answer("", status = 404L)))
  cnd <- cd_raised(read_sitemap("a.test/x?k=1"))
  expect_identical(cnd$source, "a.test/x?k=1")
  cnd <- cd_raised(read_sitemap("https://me:secret@a.test/x"))
  expect_identical(cnd$source, "https://a.test/x")
  expect_no_match(shown_text(condition_fields(cnd)), "secret")
})

test_that("the most specific class comes first, and each parent once", {
  expect_identical(
    error_classes("sitemapr_timeout"),
    c(
      "sitemapr_timeout",
      "sitemapr_fetch_error",
      "sitemapr_source_error",
      "sitemapr_error"
    )
  )
  expect_identical(
    error_classes(c("sitemapr_offline", "sitemapr_bad_input")),
    c("sitemapr_offline", "sitemapr_bad_input", "sitemapr_error")
  )
  expect_identical(error_classes(), "sitemapr_error")
  for (class in setdiff(names(source_failures), fetch_failures)) {
    expect_identical(
      error_classes(class),
      c(class, "sitemapr_source_error", "sitemapr_error")
    )
  }
  expect_in(fetch_failures, names(source_failures))
  # abort() is the only way to raise an error (test-messages.R).
  expect_s3_class(cd_raised(abort("no")), "sitemapr_error")
  expect_s3_class(rlang::catch_cnd(warn("no")), "sitemapr_warning")
})

test_that("the help lists every class of a source error and of a warning", {
  # From the source in a source tree, and as installed under R CMD check.
  rd <- test_path("..", "..", "man", "sitemapr_conditions.Rd")
  rd <- if (file.exists(rd)) {
    tools::parse_Rd(rd)
  } else {
    tools::Rd_db("sitemapr")[["sitemapr_conditions.Rd"]]
  }
  text <- withr::local_tempfile()
  tools::Rd2txt(rd, out = text, options = list(underline_titles = FALSE))
  help <- readLines(text, encoding = "UTF-8")
  for (class in c(names(source_failures), "sitemapr_caller_error")) {
    expect_length(grep(paste0("-- ", class, "\\b"), help), 1L)
  }
  source <- lapply(as.list(asNamespace("sitemapr")), function(x) {
    if (is.function(x)) body(x)
  })
  warned <- function(x) {
    if (!is.call(x)) {
      return(character())
    }
    here <- if (identical(x[[1L]], quote(warn))) x[["class"]]
    c(
      if (is.character(here)) here,
      unlist(lapply(as.list(x)[-1L], warned))
    )
  }
  classes <- unique(unlist(lapply(source, warned)))
  expect_gt(length(classes), 3L)
  for (class in classes) {
    expect_length(grep(paste0("\\b", class, "\\b"), help), 1L)
  }
})

test_that("a wrong choice is a bad input, by its whole word", {
  wrong <- list(
    quote(validate_sitemap("x", mode = "strct")),
    quote(validate_sitemap("x", mode = "str")),
    quote(validate_sitemap("x", mode = NA_character_)),
    quote(validate_sitemap("x", mode = c("strict", "x"))),
    quote(audit_sitemap("x", from = 1)),
    quote(discover_sitemaps("x", from = "site")),
    quote(ruleset_revision("altavista")),
    quote(robots_context_preset("altavista")),
    quote(ruleset_context(submission_channel = "fax"))
  )
  for (call in wrong) {
    cnd <- cd_raised(eval(call))
    expect_s3_class(cnd, "sitemapr_bad_input")
    expect_match(conditionMessage(cnd), "must be|must be one of")
  }
  expect_match(conditionMessage(cd_raised(eval(wrong[[1L]]))), "strict")
  # What was given can be an address with a login, in the wrong place.
  cnd <- cd_raised(validate_sitemap("x", mode = "https://me:s3cret@a.test/"))
  expect_no_match(conditionMessage(cnd), "s3cret", fixed = TRUE)
  expect_identical(ruleset_revision(), ruleset_revision("sitemaps.org"))
  # A name that the value has counts for nothing.
  file <- op_file(urlset_xml("https://a.test/1"))
  expect_identical(
    discover_sitemaps(file, from = c(k = "sitemap")),
    discover_sitemaps(file, from = "sitemap")
  )
})

test_that("an error names the function that the user called", {
  cnd <- cd_raised(read_sitemap("x", limits = 1))
  expect_identical(conditionCall(cnd), quote(read_sitemap()))
  cnd <- cd_raised(sitemapr::audit_sitemap("x", limits = 1))
  expect_identical(conditionCall(cnd), quote(audit_sitemap()))
})

# ---- files -------------------------------------------------------------------

test_that("what can only be a path is never asked for on the web", {
  withr::local_dir(withr::local_tempdir())
  net <- scripted_net(list())
  paths <- c("./s.xml", "../no-such.xml", "~/no-such-file.xml", "in\\s.xml")
  policy <- request_policy(auth = request_auth_bearer("s3cret"))
  for (path in c(paths, "a/b\\s.xml", ".\\s.xml", "/no/such.xml")) {
    for (call in list(read_sitemap, validate_sitemap)) {
      cnd <- cd_raised(call(path, policy = policy))
      expect_s3_class(cnd, "sitemapr_local_read_error")
      expect_match(conditionMessage(cnd), "does not exist", fixed = TRUE)
      expect_identical(cnd$source, path)
    }
    expect_s3_class(
      cd_raised(discover_sitemaps(path, from = "sitemap")),
      "sitemapr_local_read_error"
    )
    expect_s3_class(cd_raised(discover_sitemaps(path)), "sitemapr_bad_input")
    probe <- probe_url(path)
    expect_identical(probe$detected_type, "fetch_error")
    expect_match(probe$problems$message, "does not exist", fixed = TRUE)
  }
  expect_length(net$asked(), 0L)
})

test_that("a folder is no sitemap", {
  dir <- withr::local_tempdir()
  expect_error(read_sitemap(dir), "directory", class = "sitemapr_source_error")
  probe <- expect_no_warning(probe_url(dir))
  expect_identical(probe$detected_type, "fetch_error")
})

test_that("a name that may be a host says that there is no such file either", {
  dir <- withr::local_tempdir()
  withr::local_dir(dir)
  net <- scripted_net(list("https://s.test" = net_answer("", status = 404L)))
  for (name in c("data.test/s.xml", "s.test/s.xml")) {
    cnd <- cd_raised(read_sitemap(name))
    expect_s3_class(cnd, "sitemapr_fetch_error")
    expect_match(conditionMessage(cnd), "no file of that name in", fixed = TRUE)
    expect_match(conditionMessage(cnd), basename(dir), fixed = TRUE)
    probe <- probe_url(name)
    if (probe$detected_type == "fetch_error") {
      expect_match(probe$problems$message, "no file of that name")
    }
  }
  expect_gt(length(net$asked()), 0L)
  cnd <- cd_raised(read_sitemap("https://s.test/s.xml"))
  expect_no_match(conditionMessage(cnd), "file")
})

test_that("a path too long for the system is a file that is not there", {
  path <- file.path(".", strrep("a", 5000L))
  withr::local_options(warn = 2)
  for (read in list(read_sitemap, validate_sitemap)) {
    expect_s3_class(cd_raised(read(path)), "sitemapr_local_read_error")
  }
  expect_identical(probe_url(path)$detected_type, "fetch_error")
})

test_that("discover_sitemaps() reads one sitemap from a file", {
  net <- scripted_net(list(
    "https://a.test/u.xml" = net_sitemap("https://a.test/1")
  ))
  index <- op_file(index_xml("https://a.test/u.xml"))
  tree <- discover_sitemaps(index, from = "sitemap")
  expect_identical(tree$sitemap_url, c(index, "https://a.test/u.xml"))
  expect_identical(tree$page_count, c(1L, 1L))
  tree <- discover_sitemaps(op_file("<cut"), from = "sitemap")
  expect_identical(tree$status, "rejected")
})

test_that("a folder with the name of a site does not stand for the site", {
  withr::local_dir(withr::local_tempdir())
  dir.create("a.test")
  scripted_net(list(
    "https://a.test/sitemap.xml" = net_sitemap("https://a.test/1"),
    "https://a.test" = net_answer("", status = 404L)
  ))
  tree <- discover_sitemaps("a.test")
  expect_identical(sum(tree$status == "accepted"), 1L)
})

test_that("white space around an address counts for nothing", {
  net <- scripted_net(list("https://a.test" = net_sitemap("https://a.test/1")))
  for (x in c(" https://a.test/x", "https://a.test/x \n", "\ta.test/x")) {
    expect_identical(read_sitemap(x)$loc, "https://a.test/1")
  }
  expect_identical(unique(net$asked()), "https://a.test/x")
  # A file can have such a name.
  withr::local_dir(withr::local_tempdir())
  writeLines(urlset_xml("https://a.test/2"), " a.xml")
  expect_identical(read_sitemap(" a.xml")$loc, "https://a.test/2")
})

# ---- warnings ----------------------------------------------------------------

test_that("a child's status is a warning, which ends no reading", {
  scripted_net(list(
    "https://a.test/i.xml" = net_answer(
      index_xml(paste0(cd_site, c("gone.xml", "u.xml"))),
      "application/xml"
    ),
    "https://a.test/gone.xml" = net_answer("", status = 404L),
    "https://a.test/u.xml" = net_sitemap("https://a.test/1")
  ))
  read <- function() read_sitemap("https://a.test/i.xml")
  cnd <- rlang::catch_cnd(read(), "warning")
  expect_s3_class(cnd, "sitemapr_http_warning")
  expect_s3_class(cnd, "sitemapr_warning")
  expect_identical(cnd$status, 404L)
  rows <- tryCatch(suppressWarnings(read()), sitemapr_http_error = identity)
  expect_identical(rows$loc, "https://a.test/1")
  withr::local_options(warn = 2)
  expect_identical(read()$loc, "https://a.test/1")
})

test_that("a warning that the session makes an error says nothing of a file", {
  # The prefix `foo` has no declaration, which the parser only warns of.
  odd <- sub(
    "</loc>",
    "</loc><foo:bar/>",
    urlset_xml("https://a.test/1"),
    fixed = TRUE
  )
  scripted_net(list(
    "https://a.test/i.xml" = net_answer(
      index_xml("https://a.test/odd.xml"),
      "application/xml"
    ),
    "https://a.test/odd.xml" = net_answer(odd, "application/xml")
  ))
  file <- op_file(odd)
  expect_warning(rows <- read_sitemap(file), "foo")
  expect_identical(rows$loc, "https://a.test/1")
  withr::local_options(warn = 2)
  index <- "https://a.test/i.xml"
  for (x in c(file, index)) {
    for (call in list(read_sitemap, validate_sitemap, audit_sitemap)) {
      cnd <- cd_raised(call(x))
      expect_s3_class(cnd, "sitemapr_caller_error")
      expect_s3_class(cnd, "sitemapr_error")
      expect_false(inherits(cnd, "sitemapr_source_error"))
      expect_match(conditionMessage(cnd), "foo", fixed = TRUE)
    }
  }
  probe <- cd_raised(probe_url("https://a.test/odd.xml"))
  expect_s3_class(probe, "sitemapr_caller_error")
})

test_that("a warning of the caller's own function is not lost", {
  files <- c(
    op_file(urlset_xml("https://a.test/1")),
    op_file(urlset_xml("https://a.test/2"))
  )
  mine <- function(rows, source) rlang::warn("mine", class = "my_warning")
  seen <- cd_warnings(audit_sitemap(files, on_urls = mine))
  expect_length(seen, 2L)
  expect_s3_class(seen[[1L]], "my_warning")
})
