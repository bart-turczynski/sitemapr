# An error that nobody foresaw is a bug, and ends the call as a
# `sitemapr_internal_error` (#68). It is never recorded as a failed source, and
# no partial result comes back. test-source-failures.R has the failures that are
# recorded.

skip_if_not_installed("httr2")

# The error that ends `expr`, NULL for none.
raised <- function(expr) op_quiet(rlang::catch_cnd(expr, "error"))

# Make the internal function `name` fail, on its `at`th call only.
break_function <- function(name, at = 1L, env = parent.frame()) {
  real <- get(name, envir = asNamespace("sitemapr"))
  calls <- new.env()
  calls$n <- 0L
  broken <- function(...) {
    calls$n <- calls$n + 1L
    if (calls$n == at) {
      stop("injected")
    }
    real(...)
  }
  do.call(
    local_mocked_bindings,
    c(stats::setNames(list(broken), name), list(.env = env))
  )
}

expect_internal <- function(cnd, phase, source, label = NULL) {
  expect_s3_class(cnd, "sitemapr_internal_error")
  expect_identical(
    list(cnd$phase, cnd$source, conditionMessage(cnd$parent)),
    list(phase, source, "injected"),
    label = label
  )
}

# The injected fault gives the same phase and source from each of `calls`.
expect_fault <- function(name, phase, source, calls, x, at = 1L) {
  for (way in names(calls)) {
    cnd <- local({
      break_function(name, at)
      raised(calls[[way]](x))
    })
    expect_internal(cnd, phase, source, label = paste(name, way))
  }
}

serve_two_children <- function(env = parent.frame()) {
  op_serve(
    list(
      "index.xml" = op_index("a.xml", "b.xml"),
      "a.xml" = op_urlset("a1", "a2"),
      "b.xml" = op_urlset("b1"),
      "robots.txt" = paste("Sitemap:", op_url("index.xml"))
    ),
    env
  )
}

good <- op_file(op_urlset("good"), env = teardown_env())
reads <- list(
  read = read_sitemap,
  "read many" = function(x) read_sitemap(c(good, x))
)
validates <- list(
  validate = validate_sitemap,
  "validate many" = function(x) validate_sitemap(c(good, x))
)
audits <- list(
  audit = audit_sitemap,
  "audit many" = function(x) audit_sitemap(c(good, x)),
  dropped = function(x) audit_sitemap(x, collect = FALSE),
  streamed = function(x) audit_sitemap(x, on_urls = function(rows, source) NULL)
)

test_that("a fault in any phase ends the calls that reach it", {
  serve_two_children()
  index <- op_url("index.xml")
  a <- op_url("a.xml")
  all <- c(reads, validates, audits)

  expect_fault("fetch_follow", "fetch", index, all, index)
  expect_fault("fetch_follow", "fetch", op_url("b.xml"), all, index, at = 3L)
  expect_fault("decode_xml", "decode", a, all[c(1L, 3L, 5L)], index, at = 2L)
  expect_fault("expand_index_node", "expand", index, all, index)
  expect_fault("index_row_output", "rows", index, c(reads, audits), index)
  expect_fault(
    "validate_index_locs",
    "validate",
    index,
    c(validates, audits),
    index
  )
  site <- list(site = function(x) audit_sitemap(op_site, from = "root"))
  origin <- "https://example.com"
  expect_fault("discover_robots_sitemaps", "discover", origin, site)
  expect_fault("audit_discovery_manifest", "combine", NA_character_, site)
})

test_that("a fault at a local file names the file", {
  file <- op_file(op_urlset("a"))
  one <- list(read_sitemap, validate_sitemap, audit_sitemap)
  names(one) <- c("read", "validate", "audit")
  expect_fault("source_metadata", "read", file, one, file)
  expect_fault("decode_xml", "decode", file, one, file)
  expect_fault("document_problems", "rows", file, one[-2L], file)
  expect_fault("validate_schema", "validate", file, one[-1L], file)
  none <- NA_character_
  expect_fault("project_typed_rows", "combine", none, one[-2L], file)
  expect_fault("findings_cap_per_code", "combine", none, one[-1L], file)
})

test_that("a validator that fails ends an audit in the same way in each mode", {
  serve_two_children()
  index <- op_url("index.xml")
  delivered <- new.env()
  delivered$leaves <- character(0)
  note <- function(rows, source) {
    delivered$leaves <- c(delivered$leaves, source$final_url)
  }
  modes <- list(
    collected = audit_sitemap,
    dropped = function(x) audit_sitemap(x, collect = FALSE),
    streamed = function(x) audit_sitemap(x, on_urls = note)
  )
  # The function that checks the rows of an index, and one it calls. Collected
  # rows are checked in one go, so there the first fault is the index's.
  local({
    local_mocked_bindings(index_protocol_parts = function(...) stop("injected"))
    ends <- lapply(modes, function(mode) raised(mode(index)))
    a <- op_url("a.xml")
    expect_internal(ends$collected, "validate", index)
    expect_internal(ends$dropped, "validate", a)
    expect_internal(ends$streamed, "validate", a)
    expect_identical(unique(lapply(ends, class)), list(class(ends[[1L]])))
  })
  expect_identical(delivered$leaves, op_url("a.xml"))
  expect_fault(
    "validate_protocol",
    "validate",
    op_url("b.xml"),
    modes,
    index,
    at = 2L
  )
  # A leaf that was delivered is not delivered again.
  expect_identical(delivered$leaves, op_url(c("a.xml", "a.xml", "b.xml")))
})

test_that("a callback that fails is the caller's error, not an internal one", {
  serve_two_children()
  calls <- new.env()
  for (at in 1:2) {
    calls$n <- 0L
    cnd <- raised(audit_sitemap(
      op_url("index.xml"),
      on_urls = function(rows, source) {
        calls$n <- calls$n + 1L
        if (calls$n == at) stop("mine")
      }
    ))
    expect_s3_class(cnd, "sitemapr_stream_callback_error")
    expect_identical(cnd$leaf, op_url(c("a.xml", "b.xml")[at]))
    expect_identical(conditionMessage(cnd$parent), "mine")
    expect_identical(calls$n, at)
  }
})

# Children fetched ahead of their turn: each fault comes out where the index
# lists the child (ADR-008 §5).
test_that("a prefetched child's fault is raised at that child's turn", {
  pages <- c("index.xml", "a.xml", "b.xml", "c.xml")
  serve <- function(broken, env = parent.frame()) {
    op_serve(
      list(
        "index.xml" = op_index("a.xml", "b.xml", "c.xml"),
        "a.xml" = op_urlset("a1"),
        "b.xml" = op_urlset("b1"),
        "c.xml" = op_urlset("c1")
      ),
      env
    )
    real <- fetch_follow
    local_mocked_bindings(
      fetch_follow = function(url, ...) {
        if (url %in% op_url(broken)) {
          stop("injected")
        }
        real(url, ...)
      },
      .env = env
    )
  }
  index <- op_url("index.xml")
  delivered <- new.env()
  audit <- function(...) {
    delivered$leaves <- character(0)
    audit_sitemap(
      index,
      max_active = 2,
      on_urls = function(rows, source) {
        delivered$leaves <- c(delivered$leaves, source$final_url)
      },
      ...
    )
  }
  for (order in list(1:3, 3:1)) {
    withr::local_options(sitemapr.completion_order = order)
    local({
      serve(c("b.xml", "c.xml"))
      expect_internal(raised(audit()), "fetch", op_url("b.xml"))
      expect_identical(delivered$leaves, op_url("a.xml"))
      cnd <- raised(read_sitemap(index, max_active = 2))
      expect_internal(cnd, "fetch", op_url("b.xml"))
      # The callback failed first.
      expect_error(
        audit_sitemap(
          index,
          max_active = 2,
          on_urls = function(rows, source) stop("mine")
        ),
        class = "sitemapr_stream_callback_error"
      )
    })
    # The traversal stops before the child whose fetch broke.
    local({
      serve("c.xml")
      one <- index_limits(max_total_urls = 1)
      stopped <- op_quiet(audit(index_limits = one))
      expect_identical(delivered$leaves, op_url("a.xml"))
      expect_identical(audit_tree(stopped)$status, c("accepted", "rejected"))
    })
  }
})

test_that("an internal error names its source without credentials", {
  expect_identical(
    internal_error_source("https://me:pa@ss@ex.com/a.xml?key=1#x"),
    "https://ex.com/a.xml"
  )
  expect_identical(
    internal_error_source("https://ex.com/@a:b?u=c@d"),
    "https://ex.com/@a:b"
  )
  expect_identical(internal_error_source("dir/a?b#c@d.xml"), "dir/a?b#c@d.xml")
  expect_identical(internal_error_source(NA), NA_character_)

  op_serve(list())
  break_function("fetch_follow")
  cnd <- raised(read_sitemap("https://me:secret@example.com/a.xml?key=hidden"))
  expect_internal(cnd, "fetch", op_url("a.xml"))
  expect_no_match(conditionMessage(cnd), "secret|hidden")
  expect_match(conditionMessage(cnd), "example.com/a.xml (phase", fixed = TRUE)
})

test_that("an error of the caller's own is not called internal", {
  op_serve(list("a.xml" = op_urlset("a")))
  url <- op_url("a.xml")
  mine <- "object 'nowhere' not found"
  expect_error(read_sitemap(url, limits = nowhere), mine, fixed = TRUE)
  expect_error(validate_sitemap(url, limits = nowhere), mine, fixed = TRUE)
  expect_error(validate_sitemap(url, policy = nowhere), mine, fixed = TRUE)
  expect_error(validate_sitemap(url, mode = "nowhere"), "should be one of")
  pages <- function(...) validate_sitemap(url, inspect_pages = TRUE, ...)
  expect_error(pages(page_sample = nowhere), mine, fixed = TRUE)
  expect_error(pages(page_mode = "nowhere"), "should be one of")
  cnd <- raised(read_sitemap(url, policy = "nowhere"))
  expect_s3_class(cnd, "sitemapr_invalid_request_policy")
})

test_that("a warning of ours that the session makes an error is no bug", {
  withr::local_options(warn = 2)
  expect_theirs <- function(expr, message) {
    cnd <- rlang::catch_cnd(expr, "error")
    expect_s3_class(cnd, "sitemapr_caller_error")
    expect_match(conditionMessage(cnd), message, fixed = TRUE)
  }
  op_serve(list("a.xml" = op_urlset("a"), "robots.txt" = "User-agent: *"))
  bad <- "Sitemap: nowhere"
  expect_theirs(
    audit_sitemap(op_site, from = "root", robots_txt = bad),
    "Skipped 1 Sitemap: directive(s)"
  )

  skip_if_not_installed("robotstxtr")
  local_mocked_bindings(
    robots_evaluate_url_v1 = function(...) stop("engine"),
    .package = "robotstxtr"
  )
  expect_theirs(
    validate_sitemap(op_url("a.xml"), check_robots = TRUE),
    "robots allow/disallow check skipped"
  )
})

test_that("an error from the caller's warning handler stays as it is", {
  op_serve(list("a.xml" = list(status = 404L)))
  mine <- function(w) stop("mine")
  for (call in list(read_sitemap, validate_sitemap, audit_sitemap)) {
    cnd <- raised(withCallingHandlers(call(op_url("a.xml")), warning = mine))
    expect_s3_class(cnd, c("simpleError", "error", "condition"), exact = TRUE)
  }
})
test_that("a time limit of the caller's keeps R's own error", {
  # The page sets the limit, so that it always runs out during the fetch.
  slow <- function() {
    setTimeLimit(elapsed = 0.1, transient = TRUE)
    repeat {
      Sys.sleep(0.02)
    }
  }
  index <- op_index("a.xml", "b.xml")
  seen <- op_serve(list("a.xml" = slow, "index.xml" = index))
  withr::defer(setTimeLimit())
  calls <- list(
    read = read_sitemap,
    validate = validate_sitemap,
    audit = audit_sitemap,
    ahead = function(x) audit_sitemap(x, max_active = 2)
  )
  for (call in calls) {
    for (source in op_url(c("a.xml", "index.xml"))) {
      cnd <- raised(call(source))
      setTimeLimit()
      expect_s3_class(cnd, c("simpleError", "error", "condition"), exact = TRUE)
      expect_match(
        conditionMessage(cnd),
        gettext("reached elapsed time limit", domain = "R"),
        fixed = TRUE
      )
    }
  }
  # Nothing is fetched after the child that took too long.
  expect_false(op_url("b.xml") %in% seen$urls)
})

test_that("a fault while a page is inspected ends the call", {
  op_serve(list("a.xml" = op_urlset("a"), "a" = "<html></html>"))
  inspect <- list(pages = function(x) validate_sitemap(x, inspect_pages = TRUE))
  page <- op_url("a")
  expect_fault("page_fetch_follow", "fetch", page, inspect, op_url("a.xml"))
})

# Every class the package raises has to be sorted, or a known failure would be
# reported as a bug.
raised_classes <- function(x) {
  if (!is.call(x)) {
    return(character(0))
  }
  here <- if (identical(x[[1L]], quote(rlang::abort))) {
    Filter(is.character, as.list(x[["class"]]))
  }
  c(unlist(here), unlist(lapply(as.list(x)[-1L], raised_classes)))
}

test_that("every class of error that the package raises is sorted", {
  ns <- asNamespace("sitemapr")
  functions <- Filter(is.function, as.list(ns, all.names = TRUE))
  classes <- unlist(lapply(functions, function(f) raised_classes(body(f))))
  expect_gt(length(unique(classes)), 25L)
  expect_setequal(
    setdiff(classes, c(names(source_failures), call_errors)),
    c(
      "sitemapr_internal_error",
      # Never leave the step that raises them.
      "sitemapr_sparse_error",
      # Come with a class that is listed.
      "sitemapr_header_ceiling",
      "sitemapr_scheme_downgrade",
      # Bugs, if they are ever raised.
      "sitemapr_row_length_error",
      "sitemapr_robots_findings_unsupported"
    )
  )
  expect_length(intersect(names(source_failures), call_errors), 0L)
})
