# The caller's own headers and other sites (#115, ADR-003 §2). What `headers`
# adds goes to the site the caller named, or to what a file they supplied lists.
# Any other site gets the headers in `carry` alone, and the result says which
# were held back: name and site, never a value.

skip_on_cran()

skip_if_not_installed("httr2")

hb_home <- "https://example.com/"
hb_away <- "https://cdn.example.net/"
hb_other <- "https://third.example.org/"
hb_all <- c("authorization", "cookie", "x-api-key", "x-env")
hb_html <- "<html></html>"

hb_policy <- function(carry = NULL, ...) {
  request_policy(
    auth = request_auth_bearer("s3cret-token"),
    headers = list(
      Cookie = "a=s3cret",
      "X-Api-Key" = "s3cret",
      "X-Env" = "s3cret"
    ),
    carry = carry,
    ...
  )
}

hb_list <- function(kind, locs) {
  root <- if (kind == "sitemap") "sitemapindex" else "urlset"
  items <- sprintf("<%s><loc>%s</loc></%s>", kind, locs, kind)
  sprintf("<%s %s>%s</%s>", root, op_ns, paste(items, collapse = ""), root)
}

# Serve `pages` (URL -> a body, a URL to redirect to, a status, "down", or a
# function of the visit's number that gives one of these), run `call`, and give
# its result, what it signaled, and the caller's headers that each URL
# got.
hb_run <- function(pages, call) {
  sent <- new.env(parent = emptyenv())
  visits <- new.env(parent = emptyenv())
  httr2::local_mocked_responses(function(req) {
    got <- sort(intersect(ascii_lower(names(req$headers)), hb_all))
    assign(req$url, got, envir = sent)
    page <- pages[[req$url]]
    if (is.function(page)) {
      visits[[req$url]] <- c(visits[[req$url]], TRUE)
      page <- page(length(visits[[req$url]]))
    }
    if (is.numeric(page)) {
      return(httr2::response(page, url = req$url))
    }
    if (is.null(page)) {
      return(httr2::response(404L, url = req$url))
    }
    if (identical(page, "down")) {
      rlang::abort("no connection", class = "httr2_failure")
    }
    if (startsWith(page, "http")) {
      return(httr2::response(301L, req$url, headers = list(Location = page)))
    }
    httr2::response(200L, url = req$url, body = charToRaw(page))
  })
  heard <- new.env(parent = emptyenv())
  heard$text <- character()
  hear <- function(cnd) {
    heard$text <- c(heard$text, conditionMessage(cnd))
    rlang::cnd_muffle(cnd)
  }
  result <- withCallingHandlers(call(), warning = hear, message = hear)
  # No value of a header is in the result, in how it prints or in a message.
  printed <- utils::capture.output(print(result))
  expect_no_match(c(deparse(result), printed, heard$text), "s3cret")
  list(result = result, sent = as.list(sent), heard = heard$text)
}

# The held-back notes of a result, as "<header> <site>".
hb_problems <- function(x) {
  rows <- if (inherits(x, "sitemapr_probe")) x$problems else sitemap_problems(x)
  rows <- rows[grepl("was held back where", rows$message, fixed = TRUE), ]
  expect_true(all(rows$severity == "info" & rows$category == "fetch"))
  advice <- "If it is no secret, you can name it in `carry`"
  expect_true(all(grepl(advice, rows$message, fixed = TRUE)))
  header <- sub("^The header '([^']+)'.*", "\\1", rows$message)
  paste(header, rows$subject_ref)
}
hb_findings <- function(findings) {
  rows <- findings[findings$code == "FETCH_HEADER_HELD_BACK", ]
  expect_true(all(rows$severity == "info" & rows$subject_type == "report"))
  header <- vapply(rows$evidence, function(e) e$excerpt, "")
  paste(header, sub("#report:held-back-headers$", "", rows$subject_ref))
}
hb_both <- function(site) paste(c("X-Api-Key", "X-Env"), site)
hb_site <- function(x) sub("/$", "", x)

# An index on one site with children on two others and on its own.
hb_index_pages <- function() {
  kids <- paste0(c(hb_home, hb_away, hb_away, hb_other), c("a", "b", "c", "d"))
  pages <- lapply(sprintf("%s/p", kids), function(loc) hb_list("url", loc))
  names(pages) <- kids
  c(list("https://example.com/i.xml" = hb_list("sitemap", kids)), pages)
}

test_that("a child of an online index on another site gets `carry` alone", {
  pages <- hb_index_pages()
  root <- names(pages)[[1L]]
  calls <- list(
    read_sitemap,
    validate_sitemap,
    audit_sitemap,
    function(...) audit_sitemap(..., collect = FALSE),
    function(...) discover_sitemaps(..., from = "sitemap")
  )
  for (call in calls) {
    got <- hb_run(pages, function() call(root, policy = hb_policy()))$sent
    expect_identical(unique(got[names(pages)[1:2]]), list(hb_all))
    expect_identical(unique(got[names(pages)[3:5]]), list(character()))

    # In any case, as header names compare.
    policy <- hb_policy(carry = "x-env")
    got <- hb_run(pages, function() call(root, policy = policy))$sent
    expect_identical(unique(got[names(pages)[1:2]]), list(hb_all))
    expect_identical(unique(got[names(pages)[3:5]]), list("x-env"))
  }
})

test_that("each header and site is named once, however many children it has", {
  pages <- hb_index_pages()
  root <- names(pages)[[1L]]
  # In the order of the sites, whatever was fetched first.
  want <- c(hb_both(hb_site(hb_away)), hb_both(hb_site(hb_other)))
  for (max_active in 1:3) {
    run <- function(call, ...) {
      policy <- hb_policy(max_active = max_active)
      hb_run(pages, function() call(root, policy = policy, ...))$result
    }
    expect_identical(hb_problems(run(read_sitemap)), want)
    expect_identical(hb_findings(run(validate_sitemap)), want)
    expect_identical(
      hb_problems(run(discover_sitemaps, from = "sitemap")),
      want
    )
    for (collect in c(TRUE, FALSE)) {
      audit <- run(audit_sitemap, collect = collect)
      expect_identical(hb_problems(audit), want)
      expect_identical(hb_findings(audit_findings(audit)), want)
    }
  }
  # A header in `carry` is not held back.
  policy <- hb_policy(carry = "X-ENV")
  audit <- hb_run(pages, function() audit_sitemap(root, policy = policy))$result
  want <- paste("X-Api-Key", hb_site(c(hb_away, hb_other)))
  expect_identical(hb_problems(audit), want)
  expect_identical(hb_findings(audit_findings(audit)), want)
})

test_that("a call with several sources names each header and site once", {
  pages <- hb_index_pages()
  second <- paste0(hb_home, "j.xml")
  pages[[second]] <- pages[[1L]]
  roots <- c(names(pages)[[1L]], second)
  want <- c(hb_both(hb_site(hb_away)), hb_both(hb_site(hb_other)))
  run <- function(call, ...) {
    hb_run(pages, function() call(roots, policy = hb_policy(), ...))$result
  }
  expect_identical(hb_problems(run(read_sitemaps)), want)
  expect_identical(hb_findings(run(validate_sitemaps)), want)
  audit <- run(audit_sitemap)
  expect_identical(hb_findings(audit_findings(audit)), want)
  # Each source is the site named for itself, so nothing is held back.
  roots <- paste0(c(hb_home, hb_away), "s.xml")
  pages <- lapply(sprintf("%s/p", roots), function(loc) hb_list("url", loc))
  names(pages) <- roots
  expect_identical(hb_findings(run(validate_sitemaps)), character())
})

test_that("nothing is said when nothing was held back", {
  pages <- hb_index_pages()
  root <- names(pages)[[1L]]
  policies <- list(
    request_policy(),
    # Neither credentials, which `carry` cannot send, nor what every site gets.
    request_policy(
      auth = request_auth_bearer("s3cret-token"),
      headers = list(Cookie = "a=s3cret", "User-Agent" = "me")
    ),
    hb_policy(carry = c("X-Env", "x-api-key"))
  )
  for (policy in policies) {
    audit <- hb_run(pages, function() audit_sitemap(root, policy = policy))
    expect_identical(hb_problems(audit$result), character())
    expect_identical(hb_findings(audit_findings(audit$result)), character())
    tree <- hb_run(pages, function() {
      discover_sitemaps(root, from = "sitemap", policy = policy)
    })
    expect_identical(nrow(sitemap_problems(tree$result)), 0L)
  }
  # Nor of a site that no request reached.
  pages <- pages[c(root, paste0(hb_home, "a"))]
  limits <- index_limits(max_total_sitemaps = 1)
  audit <- hb_run(pages, function() {
    policy <- hb_policy(max_active = 3)
    audit_sitemap(root, policy = policy, index_limits = limits)
  })
  expect_identical(hb_problems(audit$result), character())
})

test_that("a redirect to another site is reported like a child there", {
  from <- paste0(hb_home, "s.xml")
  to <- paste0(hb_away, "s.xml")
  pages <- list(to, hb_list("url", paste0(hb_away, "p")))
  names(pages) <- c(from, to)
  want <- hb_both(hb_site(hb_away))
  run <- function(call, ...) {
    got <- hb_run(pages, function() call(from, policy = hb_policy(), ...))
    expect_identical(
      got$sent[c(from, to)],
      stats::setNames(
        list(hb_all, character()),
        c(from, to)
      )
    )
    got$result
  }
  expect_identical(hb_problems(run(read_sitemap)), want)
  expect_identical(hb_findings(run(validate_sitemap)), want)
  expect_identical(hb_problems(run(probe_url)), want)
  expect_identical(hb_problems(run(discover_sitemaps, from = "sitemap")), want)
})

test_that("a site that refuses the request is named as well", {
  pages <- list(
    "https://example.com/i.xml" = hb_list(
      "sitemap",
      paste0(hb_away, "gone.xml")
    )
  )
  for (max_active in 1:2) {
    policy <- hb_policy(max_active = max_active)
    got <- hb_run(pages, function() {
      audit_sitemap(names(pages), policy = policy)
    })
    expect_identical(hb_problems(got$result), hb_both(hb_site(hb_away)))
    codes <- audit_findings(got$result)$code
    expect_true(all(c("FETCH_FAILED", "FETCH_HEADER_HELD_BACK") %in% codes))
  }
})

test_that("a request that fails without a header names it", {
  from <- paste0(hb_home, "s.xml")
  to <- paste0(hb_away, "s.xml")
  hint <- function(...) {
    paste0("Held back from it, as another site led there: ", ..., ".")
  }
  run <- function(pages, x, carry = NULL) {
    policy <- hb_policy(carry = carry)
    hb_run(pages, function() {
      tryCatch(
        read_sitemap(x, policy = policy),
        sitemapr_http_error = conditionMessage
      )
    })$result
  }
  moved <- stats::setNames(list(to), from)
  heard <- run(moved, from)
  expect_length(heard, 1L)
  expect_match(heard, hint("'X-Api-Key', 'X-Env'"), fixed = TRUE)
  expect_match(heard, "name it in `carry` of request_policy()", fixed = TRUE)
  heard <- run(moved, from, carry = "x-env")
  expect_match(heard, hint("'X-Api-Key'"), fixed = TRUE)
  # The http retry of a bare address is another site as well.
  heard <- run(list("https://example.com/s.xml" = "down"), "example.com/s.xml")
  expect_match(heard, hint("'X-Api-Key', 'X-Env'"), fixed = TRUE)
  # Nothing was held back from the site itself, or with both in `carry`.
  plain <- c(
    run(list(), from),
    run(moved, from, carry = c("X-Env", "X-API-KEY"))
  )
  expect_identical(plain, sprintf("HTTP 404 while fetching %s.", c(from, to)))
})

test_that("a site that answered is named when the request failed after it", {
  loop <- paste0(hb_away, c("login", "back"))
  index <- paste0(hb_home, "i.xml")
  pages <- c(
    list(hb_list("sitemap", c(paste0(hb_home, "a"), paste0(hb_other, "b")))),
    list(loop[[1L]], loop[[2L]], loop[[1L]], "down")
  )
  names(pages) <- c(index, paste0(hb_home, "a"), loop, paste0(hb_other, "b"))
  for (max_active in 1:3) {
    policy <- hb_policy(max_active = max_active)
    got <- hb_run(pages, function() audit_sitemap(index, policy = policy))
    # The other child's site gave no answer.
    expect_identical(hb_problems(got$result), hb_both(hb_site(hb_away)))
  }
})

test_that("a site that answered only before a retry is named", {
  local_mocked_bindings(retry_sleep = function(seconds) NULL)
  index <- paste0(hb_home, "i.xml")
  busy <- paste0(hb_away, "a.xml")
  for (max_active in 1:2) {
    policy <- hb_policy(max_active = max_active, retry = request_retry())
    pages <- list(
      hb_list("sitemap", busy),
      function(visit) if (visit == 1L) 503L else "down"
    )
    names(pages) <- c(index, busy)
    got <- hb_run(pages, function() audit_sitemap(index, policy = policy))
    expect_true("FETCH_FAILED" %in% audit_findings(got$result)$code)
    expect_identical(hb_problems(got$result), hb_both(hb_site(hb_away)))
  }
})

test_that("the first site is named when a redirect leads back to it", {
  from <- paste0(hb_home, "s.xml")
  over <- paste0(hb_away, "s.xml")
  back <- paste0(hb_home, "back.xml")
  pages <- list(over, back, hb_list("url", paste0(hb_home, "p")))
  names(pages) <- c(from, over, back)
  got <- hb_run(pages, function() read_sitemap(from, policy = hb_policy()))
  # Nothing of the caller's comes with the second request to it.
  expect_identical(got$sent[[from]], hb_all)
  expect_identical(got$sent[[back]], character())
  want <- hb_both(rep(hb_site(c(hb_away, hb_home)), each = 2L))
  expect_identical(hb_problems(got$result), want)
  # A redirect inside the site keeps them.
  pages[[from]] <- back
  got <- hb_run(pages, function() read_sitemap(from, policy = hb_policy()))
  expect_identical(got$sent[[back]], hb_all)
  expect_identical(hb_problems(got$result), character())
})

test_that("a site that got the headers is not named, however it is written", {
  from <- paste0(hb_home, "s.xml")
  dot <- sub("(//[^/]+)", "\\1.", paste0(hb_home, "b.xml"))
  back <- paste0(hb_home, "c.xml")
  pages <- list(dot, back, hb_list("url", paste0(hb_home, "p")))
  names(pages) <- c(from, dot, back)
  got <- hb_run(pages, function() read_sitemap(from, policy = hb_policy()))
  for (url in names(pages)) {
    expect_identical(got$sent[[url]], hb_all, info = url)
  }
  expect_identical(hb_problems(got$result), character())
})

test_that("a site whose answer was too large is named", {
  index <- paste0(hb_home, "i.xml")
  child <- paste0(hb_away, "a.xml")
  pages <- list(hb_list("sitemap", child), strrep("x", 5000L))
  names(pages) <- c(index, child)
  got <- hb_run(pages, function() {
    limits <- fetch_limits(max_bytes = 2000)
    audit_sitemap(index, policy = hb_policy(), limits = limits)
  })
  expect_true(
    "FETCH_BODY_CEILING_EXCEEDED" %in% audit_findings(got$result)$code
  )
  expect_identical(hb_problems(got$result), hb_both(hb_site(hb_away)))
})

test_that("the bytes of a sitemap are from the site of an address", {
  pages <- hb_index_pages()
  bytes <- pages[[1L]]
  for (source_url in c("https://example.com/i.xml", "example.com/i.xml")) {
    got <- hb_run(pages, function() {
      discover_sitemaps_from_bytes(bytes, source_url, policy = hb_policy())
    })
    expect_identical(got$sent[[paste0(hb_home, "a")]], hb_all)
    expect_identical(got$sent[[paste0(hb_away, "b")]], character())
    want <- c(hb_both(hb_site(hb_away)), hb_both(hb_site(hb_other)))
    expect_identical(hb_problems(got$result), want)
  }
})

test_that("a held-back header does not make an audit incomplete", {
  pages <- hb_index_pages()
  root <- names(pages)[[1L]]
  audit <- hb_run(pages, function() {
    audit_sitemap(root, policy = hb_policy(), coverage = TRUE)
  })$result
  expect_gt(nrow(sitemap_problems(audit)), 0L)
  coverage <- compare_sitemap_audits(audit, audit, coverage = TRUE)$coverage
  expect_identical(coverage$old, "complete")
})

test_that("the http retry of a bare address gets `carry` alone", {
  pages <- list(
    "https://example.com/s.xml" = "down",
    "http://example.com/s.xml" = hb_list("url", "http://example.com/p")
  )
  policy <- hb_policy(carry = "X-Env")
  got <- hb_run(pages, function() {
    read_sitemap("example.com/s.xml", policy = policy)
  })
  expect_identical(got$sent[["https://example.com/s.xml"]], hb_all)
  expect_identical(got$sent[["http://example.com/s.xml"]], "x-env")
  expect_identical(hb_problems(got$result), "X-Api-Key http://example.com")
})

test_that("a sitemap that robots.txt puts on another site gets `carry` alone", {
  home <- paste0(hb_home, "s.xml")
  away <- paste0(hb_away, "s.xml")
  pages <- lapply(c(home, away), function(url) hb_list("url", paste0(url, "p")))
  names(pages) <- c(home, away)
  robots <- paste("Sitemap:", c(home, away), collapse = "\n")
  calls <- list(
    function(...) discover_sitemaps(..., use_known_paths = FALSE),
    function(...) audit_sitemap(..., from = "root", use_known_paths = FALSE),
    function(...) {
      audit_sitemap(
        ...,
        from = "root",
        use_known_paths = FALSE,
        collect = FALSE
      )
    }
  )
  for (call in calls) {
    got <- hb_run(pages, function() {
      call(hb_home, policy = hb_policy(), robots_txt = robots)
    })
    expect_identical(got$sent[[home]], hb_all)
    expect_identical(got$sent[[away]], character())
    expect_identical(hb_problems(got$result), hb_both(hb_site(hb_away)))
  }
  expect_identical(
    hb_findings(audit_findings(got$result)),
    hb_both(hb_site(hb_away))
  )
})

test_that("an inspected page on another site gets `carry` alone", {
  sitemap <- paste0(hb_home, "s.xml")
  near <- paste0(hb_home, "p")
  moved <- paste0(hb_home, "moved")
  away <- paste0(hb_away, "p")
  pages <- list(
    hb_list("url", c(near, moved, away)),
    hb_html,
    paste0(hb_other, "p"),
    hb_html,
    hb_html
  )
  names(pages) <- c(sitemap, near, moved, away, pages[[3L]])
  got <- hb_run(pages, function() {
    policy <- hb_policy(carry = "X-Env")
    validate_sitemap(sitemap, policy = policy, inspect_pages = TRUE)
  })
  expect_identical(unique(got$sent[c(sitemap, near, moved)]), list(hb_all))
  expect_identical(unique(got$sent[c(away, pages[[3L]])]), list("x-env"))
  expect_identical(
    hb_findings(got$result),
    paste("X-Api-Key", hb_site(c(hb_away, hb_other)))
  )
})

test_that("the pages of a local sitemap or archive get everything", {
  pages <- list(hb_html, hb_html)
  names(pages) <- paste0(c(hb_home, hb_away), "p")
  body <- hb_list("url", names(pages))
  archive <- op_file(op_gzip(op_tar(list("s.xml" = body))), ".tar.gz")
  for (file in c(op_file(body), archive)) {
    got <- hb_run(pages, function() {
      validate_sitemap(file, policy = hb_policy(), inspect_pages = TRUE)
    })
    expect_identical(unique(got$sent[names(pages)]), list(hb_all))
    expect_identical(hb_findings(got$result), character())
  }
})

test_that("a site that a local index names is the site for what it leads to", {
  index <- paste0(hb_home, "i.xml")
  near <- paste0(hb_home, "a.xml")
  child <- paste0(hb_away, "b.xml")
  listed <- paste0(hb_away, "c.xml")
  pages <- list(
    hb_list("sitemap", c(near, child)),
    hb_list("url", paste0(hb_home, "p")),
    hb_list("url", paste0(hb_away, "p")),
    hb_list("url", paste0(hb_away, "q"))
  )
  names(pages) <- c(index, near, child, listed)
  file <- op_file(hb_list("sitemap", c(index, listed)))
  for (max_active in 1:2) {
    policy <- hb_policy(max_active = max_active)
    got <- hb_run(pages, function() audit_sitemap(file, policy = policy))
    expect_identical(unique(got$sent[c(index, near, listed)]), list(hb_all))
    # The same site as `listed`, which the file names, but reached from `index`.
    expect_identical(got$sent[[child]], character())
    expect_identical(hb_problems(got$result), hb_both(hb_site(hb_away)))
    findings <- audit_findings(got$result)
    expect_identical(hb_findings(findings), hb_both(hb_site(hb_away)))
  }
})

test_that("the check is reported as one that ran", {
  pages <- hb_index_pages()
  verdict <- function(policy, x = names(pages)[[1L]], ...) {
    findings <- hb_run(pages, function() {
      validate_sitemap(x, policy = policy, ...)
    })$result
    checks <- check_verdicts(findings)
    checks$verdict[checks$code == "FETCH_HEADER_HELD_BACK"]
  }
  expect_identical(verdict(hb_policy()), "fired")
  expect_identical(verdict(request_policy()), "passed")
  # The pages of a local file can lead to another site as well.
  file <- op_file(hb_list("url", paste0(hb_home, "p")))
  pages[[paste0(hb_home, "p")]] <- paste0(hb_away, "p")
  pages[[paste0(hb_away, "p")]] <- hb_html
  expect_identical(verdict(hb_policy(), file, inspect_pages = TRUE), "fired")
})
