# The caller's time limit (setTimeLimit(), R.utils::withTimeout()) ends a call
# with R's own error, wherever it runs out (#133). Each test lets it run out in
# the very step that a handler watches for every error.

tl_text <- gettext("reached elapsed time limit", domain = "R")
tl_out <- function(...) stop(tl_text, call. = FALSE)

expect_time_limit <- function(expr) {
  cnd <- rlang::catch_cnd(expr, "error")
  expect_s3_class(cnd, c("simpleError", "error", "condition"), exact = TRUE)
  expect_identical(conditionMessage(cnd), tl_text)
}

# `f`, a function of ours, where the functions of base R that `...` names are
# replaced.
tl_with <- function(f, ...) {
  environment(f) <- list2env(list(...), parent = environment(f))
  f
}

test_that("a time limit passes through the XML handlers", {
  local_mocked_bindings(
    read_xml = tl_out,
    as_list = tl_out,
    .package = "xml2"
  )
  expect_time_limit(read_sitemap_xml("<urlset/>"))
  expect_time_limit(xml_is_cut("<urlset/>"))
  expect_time_limit(xml_goes_on("<urlset/>"))
  expect_time_limit(element_list(NULL))
  expect_time_limit(probe_xml_details(charToRaw("<urlset/>"), "xml-urlset"))
})

test_that("a time limit passes through the text handler", {
  decode <- tl_with(text_as_string, rawToChar = tl_out)
  expect_time_limit(decode(charToRaw("https://a.test/")))
})

test_that("a time limit passes through the gzip handlers", {
  expect_time_limit(tl_with(gzip_mem_decompress, memDecompress = tl_out)(raw()))
  path <- withr::local_tempfile(fileext = ".gz")
  con <- gzfile(path, "wb")
  writeBin(charToRaw("https://a.test/"), con)
  close(con)
  bytes <- readBin(path, "raw", n = 1000L)
  expect_identical(rawToChar(gzip_decompress(bytes, 100)), "https://a.test/")
  expect_time_limit(tl_with(gzip_stream_inflate, readBin = tl_out)(bytes, 100))
  local_mocked_bindings(open_document = tl_out)
  expect_time_limit(probe_prepare_bytes(bytes))
})

test_that("a time limit passes through the page handlers", {
  local_mocked_bindings(
    read_html = tl_out,
    url_absolute = tl_out,
    .package = "xml2"
  )
  page <- charToRaw("<html></html>")
  expect_time_limit(page_canonical_resolve("/a", "https://a.test/"))
  expect_time_limit(page_html_canonicals(page, "https://a.test/"))
  expect_time_limit(page_meta_robots_facts(page))
  expect_time_limit(page_hreflang_html_links(page, "https://a.test/"))
})

test_that("a time limit passes through the handlers around a source", {
  path <- withr::local_tempfile(lines = "https://a.test/")
  expect_time_limit(tl_with(read_local_bytes, readBin = tl_out)(path, 10))
  expect_time_limit(stream_emit_leaf(tl_out, NULL, NULL))
  expect_time_limit(from_caller(tl_out()))
  expect_time_limit(catch_source_failure(tl_out()))
  expect_time_limit(with_phase("read", "https://a.test/", tl_out()))
})

test_that("a time limit passes through the handlers around a fetch", {
  expect_time_limit(fetch_endpoint_check(tl_out()))
  expect_time_limit(unless_broken(NULL, tl_out()))
  local_mocked_bindings(fetch_source = tl_out)
  expect_time_limit(
    fetch_child_source("https://a.test/", fetch_limits(), "agent")
  )
  local_mocked_bindings(resolve_url = tl_out, .package = "rurl")
  moved <- structure(list(status = 301L), class = "ssrfr_response")
  state <- list(location = "/b", location_count = 1L)
  expect_time_limit(
    fetch_redirect_target(moved, list(state = state), "https://a.test/")
  )
})

test_that("a time limit passes through the robots check", {
  skip_if_not_installed("robotstxtr")
  local_mocked_bindings(robots_decide = tl_out)
  expect_time_limit(robots_evaluate_facts("https://a.test/"))
})

test_that("a time limit passes through the load of robotstxtr", {
  expect_time_limit(tl_with(robotstxtr_available, loadNamespace = tl_out)())
  missing <- function(...) stop("there is no package called 'robotstxtr'")
  expect_false(tl_with(robotstxtr_available, loadNamespace = missing)())
})

test_that("only R's own error is a time limit", {
  theirs <- errorCondition(tl_text, class = "db_error")
  expect_identical(catch_error(stop(theirs), identity), theirs)
})

test_that("an error that a handler gives names the function it is about", {
  expect_call <- function(expr, name) {
    cnd <- rlang::catch_cnd(expr, "error")
    expect_identical(rlang::call_name(conditionCall(cnd)), name)
  }
  expect_call(read_sitemap_xml("<a"), "read_sitemap_xml")
  expect_call(text_as_string(as.raw(0:1)), "text_as_string")
  expect_call(gzip_mem_decompress(as.raw(1:9)), "gzip_mem_decompress")
  expect_call(stream_emit_leaf(stop, NULL, NULL), "stream_emit_leaf")
  expect_call(
    suppressWarnings(read_local_bytes(file.path(tempdir(), "none"), 1)),
    "read_local_bytes"
  )
})

# The handlers above are all there are: a new one that catches every error
# itself would swallow the limit again.
tl_catchers <- list(
  error = c("tryCatch", "withCallingHandlers", "try_fetch"),
  always = c("try", "catch_cnd", "requireNamespace")
)

catches_all <- function(x) {
  if (!is.call(x) && !is.pairlist(x)) {
    return(FALSE)
  }
  head <- if (is.call(x)) x[[1L]]
  mine <- as.character(if (is.call(head)) head[[length(head)]] else head)
  classes <- c("error", "simpleError", "condition")
  here <- length(mine) == 1L &&
    (mine %in%
      tl_catchers$always ||
      mine %in% tl_catchers$error && any(classes %in% names(x)))
  here || any(vapply(as.list(x), catches_all, NA))
}

test_that("no other function catches every error", {
  for (f in expression(
    tryCatch(f(), simpleError = identity),
    rlang::catch_cnd(f(), "error"),
    function(x = try(f())) x,
    (function() tryCatch(f(), error = identity))()
  )) {
    expect_true(catches_all(f), info = deparse(f)[1L])
  }
  ns <- asNamespace("sitemapr")
  functions <- Filter(is.function, as.list(ns, all.names = TRUE))
  # The defaults of the arguments too.
  code <- lapply(functions, function(f) as.call(c(quote(f), as.list(f))))
  expect_setequal(
    names(which(vapply(code, catches_all, NA))),
    # The last two are tested above. .onLoad() runs before any call.
    c(".onLoad", "catch_error", "catch_source_failure", "with_phase")
  )
})
