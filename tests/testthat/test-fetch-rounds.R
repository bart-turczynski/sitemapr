# Children of an index fetched side by side (R/fetch-rounds.R, ADR-008 §2).
#
# The fake batch (helper-fake-ssrfr.R) fetches the hops of a round one after the
# other, in an order that a test sets, so a server that answers differently each
# time still gives every child its answer. The last tests run the real ssrfr
# against a local server that counts its open requests.

skip_on_cran()

# httr2 serves the mocked responses (Suggests).
skip_if_not_installed("httr2")

fr_a <- "https://a.example/"
fr_b <- "https://b.example/"

fr_to <- function(location) {
  list(status = 302L, headers = list(Location = location))
}

# Serve `pages`, a URL's body, list(status =, headers =, body =) or function of
# the visit's number that returns one of these or raises. Records each request
# as `requests`, `<URL> <names of the caller's headers it had>`.
fr_serve <- function(pages, env = parent.frame()) {
  log <- new.env(parent = emptyenv())
  log$requests <- character()
  log$urls <- character()
  httr2::local_mocked_responses(
    function(req) {
      sent <- setdiff(ascii_lower(names(req$headers)), "user-agent")
      log$urls <- c(log$urls, req$url)
      log$requests <- c(
        log$requests,
        paste(c(req$url, sort(sent)), collapse = " ")
      )
      page <- pages[[req$url]]
      if (is.function(page)) {
        page <- page(sum(log$urls == req$url))
      }
      if (is.null(page)) {
        page <- list(status = 404L)
      }
      if (!is.list(page)) {
        page <- list(body = page)
      }
      httr2::response(
        status_code = if (is.null(page$status)) 200L else page$status,
        url = req$url,
        headers = as.list(page$headers),
        body = charToRaw(if (is.null(page$body)) "" else page$body)
      )
    },
    env = env
  )
  log
}

# An index with every kind of child: nested, redirected inside the site and to
# another, retried with and without Retry-After, failing in each way, refused,
# listed twice, and no address at all.
fr_children <- c(
  paste0(fr_a, c("1.xml", "nest.xml", "moved.xml", "away.xml", "busy.xml")),
  paste0(fr_a, c("later.xml", "gone.xml", "slow.xml", "down.xml", "loop.xml")),
  paste0(fr_a, c("big.xml", "bad.xml", "html.xml", "back.xml", "1.xml")),
  "http://127.0.0.1/x.xml",
  " ",
  "http://169.254.169.254/y.xml",
  paste0(fr_b, c("1.xml", "to-a.xml", "nest.xml")),
  sprintf("%sn%d.xml", fr_a, 1:12),
  paste0(fr_a, "index.xml")
)

fr_site <- function() {
  leaf <- function(name) urlset_xml(paste0(fr_a, name, "/", 1:2))
  after <- function(page, ...) {
    function(visit) if (visit == 1L) list(...) else page
  }
  pages <- list(
    "index.xml" = do.call(index_xml, as.list(fr_children)),
    "1.xml" = leaf("one"),
    "nest.xml" = index_xml(
      paste0(fr_a, c("n3.xml", "deep.xml", "gone.xml", "moved.xml")),
      paste0(fr_b, "1.xml")
    ),
    "deep.xml" = index_xml(paste0(fr_a, c("n4.xml", "p.xml", "q.xml"))),
    "moved.xml" = fr_to("/moved-2.xml"),
    "moved-2.xml" = fr_to("moved-3.xml"),
    "moved-3.xml" = leaf("moved"),
    "away.xml" = fr_to(paste0(fr_b, "back-to-a.xml")),
    "busy.xml" = after(leaf("busy"), status = 503L),
    "later.xml" = after(
      leaf("later"),
      status = 429L,
      headers = list("Retry-After" = "3")
    ),
    "gone.xml" = list(status = 410L),
    "slow.xml" = function(visit) op_timeout(),
    "down.xml" = function(visit) op_unreachable(),
    "loop.xml" = fr_to("loop.xml"),
    "big.xml" = strrep("x", 5000L),
    "bad.xml" = "<urlset><url>",
    "html.xml" = "<html><body>no</body></html>",
    "back.xml" = fr_to("1.xml"),
    "p.xml" = leaf("p"),
    "q.xml" = leaf("q")
  )
  for (n in 1:12) {
    pages[[sprintf("n%d.xml", n)]] <- leaf(paste0("n", n))
  }
  names(pages) <- paste0(fr_a, names(pages))
  other <- list(
    "1.xml" = urlset_xml(paste0(fr_b, "one")),
    "back-to-a.xml" = fr_to(paste0(fr_a, "p.xml")),
    "to-a.xml" = fr_to(paste0(fr_a, "q.xml")),
    "nest.xml" = index_xml(paste0(fr_a, "n5.xml"), paste0(fr_b, "2.xml")),
    "2.xml" = urlset_xml(paste0(fr_b, "two"))
  )
  names(other) <- paste0(fr_b, names(other))
  c(pages, other)
}

fr_policy <- function(...) {
  request_policy(
    headers = list("X-Key" = "k", "X-Trace" = "t"),
    auth = request_auth_bearer("s3cret"),
    carry = "X-Trace",
    retry = request_retry(max_tries = 2L, retry_on_failure = TRUE),
    ...
  )
}

# Everything that `source` gives: the rows with their records and problems, the
# findings with their manifest, the warnings, and the requests of both calls,
# sorted, as their order is not promised.
fr_everything <- function(source, max_active) {
  args <- list(
    source,
    policy = fr_policy(max_active = max_active),
    limits = fetch_limits(max_bytes = 2e4, max_redirects = 4L)
  )
  lapply(list(read = read_sitemap, check = validate_sitemap), function(call) {
    log <- fr_serve(fr_site())
    log$warned <- character()
    result <- withCallingHandlers(
      do.call(call, args),
      warning = function(cnd) {
        log$warned <- c(log$warned, conditionMessage(cnd))
        invokeRestart("muffleWarning")
      }
    )
    if (!is.null(attr(result, "sources"))) {
      attr(result, "sources")$timing <- 0
    }
    list(result = result, warned = log$warned, requests = sort(log$requests))
  })
}

fr_sent <- function(requests) {
  sub("^\\S+ ?", "", requests)
}
fr_all_headers <- "authorization x-key x-trace"
# The requests in `many` besides those in `one`, which are all there.
fr_more <- function(many, one) {
  for (request in one) {
    at <- match(request, many)
    expect_false(is.na(at))
    many <- many[-at]
  }
  many
}
# A redirect to a sitemap that was read is not followed. A chain that is fetched
# ahead of its turn follows it, where that sitemap is due in the same block.
fr_followed <- paste0(
  fr_a,
  c("1.xml ", "p.xml ", "q.xml "),
  c(fr_all_headers, "x-trace", "x-trace")
)

test_that("the output and the requests are the same at every max_active", {
  local_mocked_bindings(retry_sleep = function(seconds) NULL)
  one <- fr_everything(paste0(fr_a, "index.xml"), 1L)
  expect_gt(nrow(one$read$result), 30L)
  expect_gt(length(unique(one$check$result$code)), 5L)
  # A retry after an answer, after a set wait, and after each failure.
  again <- one$read$requests[duplicated(one$read$requests)]
  retried <- paste0(fr_a, c("busy.xml", "later.xml", "slow.xml", "down.xml"))
  expect_true(all(retried %in% sub(" .*", "", again)))

  many <- list(
    list(2L, 100:1),
    list(8L, 1:32),
    list(8L, 32:1),
    list(8L, c(7L, 3L, 9L, 1L)),
    list(100L, 100:1)
  )
  for (run in many) {
    permute_completion_order(run[[2L]])
    got <- fr_everything(paste0(fr_a, "index.xml"), run[[1L]])
    for (call in c("read", "check")) {
      more <- fr_more(got[[call]]$requests, one[[call]]$requests)
      expect_in(more, fr_followed)
      got[[call]]$requests <- one[[call]]$requests
    }
    expect_identical(got, one)
  }
})

test_that("a list in a file reads the same at every max_active", {
  local_mocked_bindings(retry_sleep = function(seconds) NULL)
  file <- op_file(do.call(index_xml, as.list(fr_children)))
  one <- fr_everything(file, 1L)
  many <- fr_everything(file, 8L)
  output <- function(run) lapply(run, `[`, c("result", "warned"))
  expect_identical(output(many), output(one))

  # The file's own entry for each of these two gets all the headers. An index on
  # another site lists it too, after a chain without them, and that request can
  # have another answer.
  twice <- c(paste0(fr_a, "n5.xml"), paste0(fr_b, "1.xml"))
  for (call in c("read", "check")) {
    asked <- one[[call]]$requests
    expect_identical(sum(paste(twice, fr_all_headers) %in% asked), 2L)
    expect_identical(sum(asked %in% paste(twice, "x-trace")), 2L)
    expect_in(fr_more(many[[call]]$requests, asked), fr_followed)
  }
})

test_that("no header reaches another site because fetches overlap", {
  local_mocked_bindings(retry_sleep = function(seconds) NULL)
  requests <- fr_everything(paste0(fr_a, "index.xml"), 8L)$read$requests
  to_b <- requests[startsWith(requests, fr_b)]
  # Listed by a.example or by itself, and led to by a redirect from there.
  expect_setequal(
    to_b,
    paste0(
      fr_b,
      c("1.xml", "to-a.xml", "nest.xml", "2.xml", "back-to-a.xml"),
      " x-trace"
    )
  )
  # a.example gets them all, but for the two that a redirect from b.example
  # led to, besides being listed.
  to_a <- requests[startsWith(requests, fr_a)]
  led <- paste0(fr_a, c("p.xml", "q.xml"), " x-trace")
  expect_true(all(led %in% to_a))
  expect_identical(unique(fr_sent(setdiff(to_a, led))), fr_all_headers)
})

test_that("robots.txt is requested once for each site at any max_active", {
  skip_if_no_robots_check()
  pages <- fr_site()[paste0(fr_a, sprintf("n%d.xml", 1:6))]
  pages[[paste0(fr_a, "index.xml")]] <- do.call(
    index_xml,
    as.list(c(names(pages), paste0(fr_b, "1.xml")))
  )
  pages[[paste0(fr_b, "1.xml")]] <- urlset_xml(paste0(fr_b, "one"))
  robots <- paste0(c(fr_a, fr_b), "robots.txt")
  pages[robots] <- list(list(
    headers = list("Content-Type" = "text/plain"),
    body = "User-agent: *\nDisallow: /n1/\n"
  ))
  check <- function(max_active) {
    log <- fr_serve(pages)
    found <- validate_sitemap(
      paste0(fr_a, "index.xml"),
      check_robots = TRUE,
      policy = request_policy(max_active = max_active)
    )
    list(found = found, asked = sort(log$urls))
  }
  one <- check(1L)
  expect_identical(one$asked, sort(names(pages)))
  expect_true("ROBOTS_DISALLOWED" %in% one$found$code)
  expect_identical(check(8L), one)
})

# ---- how far ahead -----------------------------------------------------------

test_that("a call that stops early has asked for no more than one block", {
  children <- sprintf("%sc%d.xml", fr_a, 1:300)
  pages <- lapply(children, function(url) {
    urlset_xml(sprintf("%s/%d", url, 1:2))
  })
  names(pages) <- children
  root <- paste0(fr_a, "index.xml")
  pages[[root]] <- do.call(index_xml, as.list(children))
  read <- function(max_active, rows) {
    log <- fr_serve(pages)
    probe <- local_inflight_probe()
    got <- op_quiet(read_sitemap(
      root,
      max_active = max_active,
      index_limits = index_limits(max_total_urls = rows)
    ))
    expect_identical(nrow(got), as.integer(rows))
    list(asked = length(log$urls) - 1L, peak = probe$peak_inflight())
  }
  expect_identical(read(2L, 2), list(asked = 8L, peak = 2L))
  expect_identical(read(2L, 20), list(asked = 16L, peak = 2L))
  # 100 is the most, whatever is asked for.
  expect_identical(read(1000L, 2), list(asked = 300L, peak = 100L))
})

test_that("an answer that is never used is let go when its child is met", {
  # Each `a` redirects to the `b` after it, which is then a sitemap that was
  # read already. Four children are fetched ahead at a time.
  pairs <- rbind(paste0(fr_a, "a", 1:6), paste0(fr_a, "b", 1:6))
  pages <- c(
    stats::setNames(lapply(pairs[2L, ], fr_to), pairs[1L, ]),
    stats::setNames(lapply(pairs[2L, ], urlset_xml), pairs[2L, ])
  )
  log <- fr_serve(pages)
  ahead <- prefetch_index_children
  local_mocked_bindings(
    children_ahead = 2L,
    prefetch_index_children = function(..., acc) {
      log$held <- c(log$held, length(names(acc$fetch_cache)))
      ahead(..., acc = acc)
    }
  )
  got <- expand_index(
    paste0(fr_a, "index.xml"),
    tibble::tibble(loc = c(pairs)),
    policy = request_policy(max_active = 2L)
  )
  expect_identical(nrow(got$rows), 6L)
  expect_identical(log$held, c(0L, 0L, 0L))
})

test_that("children without an answer don't end the fetching side by side", {
  # Each takes a slot of the limit, and no more are asked for than there are.
  urls <- sprintf("%sc%d.xml", fr_a, 1:12)
  pages <- c(
    rep(list(function(visit) op_unreachable()), 9L),
    lapply(urls[10:12], urlset_xml)
  )
  log <- fr_serve(stats::setNames(pages, urls))
  batch <- fetch_hops
  local_mocked_bindings(fetch_hops = function(hops, max_active) {
    log$rounds <- c(log$rounds, length(hops))
    batch(hops, max_active)
  })
  got <- expand_index(
    paste0(fr_a, "index.xml"),
    tibble::tibble(loc = urls),
    limits = index_limits(max_total_sitemaps = 11L),
    policy = request_policy(max_active = 2L)
  )
  expect_identical(nrow(got$rows), 2L)
  expect_identical(log$rounds, c(8L, 3L))
  expect_identical(log$urls, urls[1:11])
})

# ---- the clock ---------------------------------------------------------------

# A clock that only a sleep moves, for a throttle of `interval` seconds, and
# what it read at each request to `pages`.
fr_clock <- function(interval, pages, env = parent.frame()) {
  clock <- new.env(parent = emptyenv())
  clock$at <- 1000
  clock$sent <- list()
  timed <- lapply(stats::setNames(nm = names(pages)), function(url) {
    function(visit) {
      clock$sent[[url]] <- c(clock$sent[[url]], clock$at - 1000)
      page <- pages[[url]]
      if (is.function(page)) page(visit) else page
    }
  })
  fr_serve(timed, env)
  clock$state <- throttle_state_new(
    request_throttle(min_interval = interval),
    now = function() clock$at,
    sleep = function(seconds) clock$at <- clock$at + seconds
  )
  clock
}

test_that("a throttled round holds one hop for each host", {
  urls <- c(
    paste0(fr_a, c("1.xml", "2.xml", "3.xml")),
    paste0(fr_b, c("1.xml", "to-a.xml"))
  )
  pages <- stats::setNames(rep(list(urlset_xml(fr_a)), 5L), urls)
  pages[[urls[[5L]]]] <- fr_to(paste0(fr_a, "4.xml"))
  pages[[paste0(fr_a, "4.xml")]] <- urlset_xml(fr_a)
  clock <- fr_clock(5, pages)
  probe <- local_inflight_probe()
  got <- fetch_side_by_side(urls, max_active = 8L, throttle_state = clock$state)
  expect_identical(vapply(got, `[[`, 0L, "status"), rep(200L, 5L))
  expect_identical(probe$peak_inflight(), 2L)
  expect_identical(
    unlist(clock$sent)[names(pages)],
    stats::setNames(c(0, 5, 10, 0, 5, 15), names(pages))
  )
})

test_that("one wait between requests holds for the whole call", {
  index <- paste0(fr_a, "index.xml")
  leaves <- paste0(fr_a, 1:2, ".xml")
  pages <- list(do.call(index_xml, as.list(leaves)), urlset_xml(fr_a))
  pages[[3L]] <- urlset_xml(paste0(fr_a, "p"))
  names(pages) <- c(index, leaves)
  robots <- stats::setNames(
    list(list(
      body = paste("Sitemap:", index),
      headers = list("Content-Type" = "text/plain")
    )),
    paste0(fr_a, "robots.txt")
  )
  page <- list(
    body = "<html><head></head></html>",
    headers = list("Content-Type" = "text/html")
  )
  html <- stats::setNames(list(page, page), paste0(fr_a, c("", "p")))
  slow <- request_policy(throttle = request_throttle(min_interval = 5))
  build <- throttle_state_new

  # The seconds at which `call` sent its requests. Each part of a call that
  # builds a state of its own starts without a wait.
  sent <- function(call, pages) {
    clock <- fr_clock(5, pages, env = parent.frame())
    local_mocked_bindings(throttle_state_new = function(throttle, ...) {
      if (!is.null(throttle)) {
        build(throttle, now = clock$state$now, sleep = clock$state$sleep)
      }
    })
    suppressWarnings(call())
    sort(unlist(clock$sent, use.names = FALSE))
  }
  three <- c(0, 5, 10)
  expect_identical(sent(\() read_sitemap(index, policy = slow), pages), three)
  expect_identical(
    sent(\() validate_sitemap(index, policy = slow), pages),
    three
  )
  expect_identical(sent(\() audit_sitemap(index, policy = slow), pages), three)
  expect_identical(
    sent(\() discover_sitemaps(index, from = "sitemap", policy = slow), pages),
    three
  )
  # From one source to the next.
  expect_identical(
    sent(\() read_sitemaps(leaves, policy = slow), pages),
    c(0, 5)
  )
  # From robots.txt to the index and its children.
  root <- \() {
    audit_sitemap(
      fr_a,
      from = "root",
      use_known_paths = FALSE,
      policy = slow
    )
  }
  expect_identical(sent(root, c(pages, robots)), c(0, 5, 10, 15))
  # From the last sitemap to the first page.
  inspect <- \() validate_sitemap(index, inspect_pages = TRUE, policy = slow)
  expect_identical(sent(inspect, c(pages, html)), c(0, 5, 10, 15, 20))
})

# A replacement for fetch_hops() whose hops start together at once and take
# `took` seconds each, by the URL, on `clock`.
fr_timed_hops <- function(clock, took) {
  fetch <- fetch_hop
  function(hops, ...) {
    ready <- vapply(hops, inherits, logical(1L), "ssrfr_binding")
    results <- hops
    results[ready] <- lapply(hops[ready], function(hop) {
      result <- fetch(hop)
      hop$state$elapsed <- took(hop$url)
      result
    })
    took <- vapply(hops[ready], function(hop) hop$state$elapsed, numeric(1L))
    clock$at <- clock$at + max(took)
    results
  }
}

test_that("a host's interval counts from the end of its own hop (#142)", {
  fast <- paste0(fr_a, 1:2, ".xml")
  slow <- paste0(fr_b, 1:2, ".xml")
  urls <- c(fast, slow)
  pages <- stats::setNames(lapply(urls, urlset_xml), urls)
  clock <- fr_clock(5, pages)
  took <- function(url) if (startsWith(url, fr_b)) 9 else 1
  local_mocked_bindings(fetch_hops = fr_timed_hops(clock, took))
  fetch_side_by_side(urls, max_active = 2L, throttle_state = clock$state)
  # The round of the first two ends after 9 seconds. The fast host was done
  # after one, so its next hop is due by then.
  expect_identical(unlist(clock$sent[fast], use.names = FALSE), c(0, 9))
  expect_identical(unlist(clock$sent[slow], use.names = FALSE), c(0, 14))

  # One host, in rounds and by turns.
  urls <- paste0(fr_a, 1:3, ".xml")
  pages <- stats::setNames(lapply(urls, urlset_xml), urls)
  took <- function(url) 3
  rounds <- fr_clock(5, pages)
  local_mocked_bindings(fetch_hops = fr_timed_hops(rounds, took))
  fetch_side_by_side(urls, throttle_state = rounds$state)
  expect_identical(unlist(rounds$sent, use.names = FALSE), c(0, 8, 16))
  turns <- fr_clock(5, pages)
  timed <- fr_timed_hops(turns, took)
  local_mocked_bindings(fetch_hop = function(hop) timed(list(hop))[[1L]])
  lapply(urls, fetch_source, throttle_state = turns$state)
  expect_identical(unlist(turns$sent, use.names = FALSE), c(0, 8, 16))
})

test_that("a retry's wait counts from the end of its own hop (#142)", {
  fast <- paste0(fr_a, "1.xml")
  slow <- paste0(fr_b, "1.xml")
  answer <- function(visit) {
    if (visit == 1L) list(status = 503L) else urlset_xml(fr_a)
  }
  pages <- stats::setNames(list(answer, urlset_xml(fr_b)), c(fast, slow))
  clock <- fr_clock(5, pages)
  took <- function(url) if (startsWith(url, fr_b)) 9 else 1
  local_mocked_bindings(fetch_hops = fr_timed_hops(clock, took))
  retry <- request_retry(max_tries = 2L, backoff_min = 3, backoff_max = 3)
  fetch_side_by_side(
    c(fast, slow),
    policy = request_policy(retry = retry),
    max_active = 2L,
    throttle_state = clock$state
  )
  # Due after 1 + 3 seconds, and by the throttle after 1 + 5, but the round of
  # both hosts ends after 9.
  expect_identical(clock$sent[[fast]], c(0, 9))
})

test_that("a retry of a failed preparation waits from there (#142)", {
  bad <- paste0(fr_a, "1.xml")
  slow <- paste0(fr_b, "1.xml")
  pages <- stats::setNames(
    list(urlset_xml(fr_a), urlset_xml(fr_b)),
    c(bad, slow)
  )
  clock <- fr_clock(1, pages)
  took <- function(url) if (startsWith(url, fr_b)) 9 else 1
  prepare <- fetch_prepare_hop
  tried <- new.env(parent = emptyenv())
  local_mocked_bindings(
    fetch_hops = fr_timed_hops(clock, took),
    fetch_prepare_hop = function(target, ...) {
      if (identical(target, bad) && is.null(tried$once)) {
        tried$once <- TRUE
        return(fake_failure("unresolvable"))
      }
      prepare(target, ...)
    }
  )
  retry <- request_retry(
    max_tries = 2L,
    backoff_min = 3,
    backoff_max = 3,
    retry_on_failure = TRUE
  )
  fetch_side_by_side(
    c(bad, slow),
    policy = request_policy(retry = retry),
    max_active = 2L,
    throttle_state = clock$state
  )
  # Due after 3 seconds, but the round of the slow host ends after 9.
  expect_identical(clock$sent[[bad]], 9)
})

test_that("a clock set back in a wait or a lookup takes no gap away (#142)", {
  urls <- paste0(fr_a, 1:3, ".xml")
  pages <- function(real) {
    page <- function(visit) {
      real$sent <- c(real$sent, real$at)
      urlset_xml(fr_a)
    }
    stats::setNames(rep(list(page), 3L), urls)
  }
  prepare <- fetch_prepare_hop
  for (during in c("wait", "lookup")) {
    for (rounds in c(TRUE, FALSE)) {
      real <- new.env(parent = emptyenv())
      real$at <- 0
      real$back <- 0
      fr_serve(pages(real))
      state <- throttle_state_new(
        request_throttle(min_interval = 5),
        now = function() 1000 + real$at - real$back,
        sleep = function(seconds) {
          real$at <- real$at + seconds
          if (during == "wait") real$back <- 10
        }
      )
      local_mocked_bindings(fetch_prepare_hop = function(...) {
        if (during == "lookup" && real$at > 0) {
          real$back <- 10
        }
        prepare(...)
      })
      if (rounds) {
        fetch_side_by_side(urls, throttle_state = state)
      } else {
        lapply(urls, fetch_source, throttle_state = state)
      }
      expect_identical(real$sent, c(0, 5, 10), info = paste(during, rounds))
    }
  }
})

test_that("a sleep moves the clock on by its length, and no less (#142)", {
  # The machine's clock is set back by `back` seconds during the sleep, and the
  # sleep lasts `lasted` of the five seconds asked for.
  after <- function(back, lasted = 5) {
    at <- new.env(parent = emptyenv())
    at$read <- 1000
    clock <- clock_new(
      now = function() at$read,
      sleep = function(seconds) at$read <- at$read + lasted - back
    )
    clock_sleep(clock, 5)
    first <- clock_now(clock)
    at$read <- at$read + 1
    c(first, clock_now(clock))
  }
  expect_identical(after(0), c(1005, 1006))
  expect_identical(after(0, lasted = 4), c(1005, 1006))
  expect_identical(after(0, lasted = 7), c(1007, 1008))
  expect_identical(after(3), c(1005, 1006))
  expect_identical(after(3600), c(1005, 1006))
})

test_that("a clock set back takes no retry's wait away (#142)", {
  url <- paste0(fr_a, "1.xml")
  real <- new.env(parent = emptyenv())
  real$at <- 0
  real$back <- 0
  page <- function(visit) {
    real$sent <- c(real$sent, real$at)
    real$back <- 60
    if (visit < 3L) list(status = 503L) else urlset_xml(fr_a)
  }
  fr_serve(stats::setNames(list(page), url))
  build <- clock_new
  local_mocked_bindings(clock_new = function(...) {
    build(
      now = function() 1000 + real$at - real$back,
      sleep = function(seconds) real$at <- real$at + seconds
    )
  })
  retry <- request_retry(max_tries = 3L, backoff_min = 3, backoff_max = 6)
  fetch_side_by_side(url, policy = request_policy(retry = retry))
  expect_identical(real$sent, c(0, 3, 9))
})

test_that("a clock that is set back takes no gap away (#142)", {
  urls <- paste0(fr_a, 1:3, ".xml")
  # The first fetch ends with the clock ten seconds back. `real` goes on.
  for (rounds in c(TRUE, FALSE)) {
    real <- new.env(parent = emptyenv())
    real$at <- 0
    real$back <- 0
    pages <- lapply(urls, function(url) {
      function(visit) {
        real$sent <- c(real$sent, real$at)
        real$back <- 10
        urlset_xml(fr_a)
      }
    })
    fr_serve(stats::setNames(pages, urls))
    state <- throttle_state_new(
      request_throttle(min_interval = 5),
      now = function() 1000 + real$at - real$back,
      sleep = function(seconds) real$at <- real$at + seconds
    )
    if (rounds) {
      fetch_side_by_side(urls, throttle_state = state)
    } else {
      lapply(urls, fetch_source, throttle_state = state)
    }
    expect_identical(real$sent, c(0, 5, 10))
  }
})

test_that("a hop that never started takes no slot (#142)", {
  state <- throttle_state_new(request_throttle(min_interval = 5))
  hop <- list(budget = list(elapsed = 2), state = list(elapsed = 6))
  chain <- list(host = "a.example", prepared = hop)
  chain_reserve(chain, 100, state)
  expect_length(state$next_allowed, 0L)
  # It waited 3 seconds for its slot, and took 4 of the chain's 6.
  chain$prepared$state$started <- 3
  chain_reserve(chain, 100, state)
  expect_identical(state$next_allowed, list(a.example = 112))
  # A refused hop has no state at all.
  chain <- list(host = "b.example", prepared = fake_refusal("loopback"))
  chain_reserve(chain, 100, state)
  expect_named(state$next_allowed, "a.example")
})

test_that("a wait for the throttle takes nothing from a chain's own time", {
  # Four seconds each, of which a retry takes one. The hosts' slots are a
  # minute apart.
  pages <- lapply(1:3, function(i) {
    function(visit) if (visit == 1L) list(status = 503L) else urlset_xml(fr_a)
  })
  names(pages) <- paste0(fr_a, 1:3, ".xml")
  policy <- request_policy(retry = request_retry(max_tries = 2L))
  limits <- fetch_limits(timeout = 4)
  side_by_side <- fr_clock(60, pages)
  many <- fetch_side_by_side(
    names(pages),
    limits,
    policy,
    max_active = 8L,
    throttle_state = side_by_side$state
  )
  by_turns <- fr_clock(60, pages)
  one <- lapply(names(pages), function(url) {
    local_mocked_bindings(retry_sleep = by_turns$state$sleep)
    fetch_child_source(url, limits, "ua", policy, by_turns$state)
  })
  for (got in list(many, one)) {
    expect_identical(vapply(got, `[[`, 0L, "status"), rep(200L, 3L))
    expect_true(all(vapply(got, `[[`, 0, "timing") < 4))
  }
  gaps <- diff(sort(unlist(side_by_side$sent, use.names = FALSE)))
  expect_identical(gaps, rep(60, 5L))
})

test_that("a chain counts what its fetches took, alone and in a round", {
  # Each fetch takes 2.5 seconds. After that and the wait of one, a retry has
  # half a second of four left, which is too little.
  urls <- paste0(fr_a, 1:2, ".xml")
  log <- fr_serve(stats::setNames(rep(list(list(status = 503L)), 2L), urls))
  one <- fetch_hop
  many <- fetch_hops
  took <- function(hop) hop$state$elapsed <- 2.5
  local_mocked_bindings(
    retry_sleep = function(seconds) NULL,
    fetch_hop = function(hop) {
      result <- one(hop)
      took(hop)
      result
    },
    fetch_hops = function(hops, max_active) {
      results <- many(hops, max_active)
      lapply(hops, took)
      results
    }
  )
  policy <- request_policy(retry = request_retry(max_tries = 2L))
  for (case in list(
    list(timeout = 4, requests = 2L, least = 2.5),
    list(timeout = 60, requests = 4L, least = 6)
  )) {
    limits <- fetch_limits(timeout = case$timeout)
    for (read in list(
      function() fetch_side_by_side(urls, limits, policy),
      function() lapply(urls, fetch_child_source, limits, "ua", policy)
    )) {
      log$urls <- character()
      got <- op_quiet(read())
      expect_length(log$urls, case$requests)
      expect_gte(min(vapply(got, `[[`, 0, "timing")), case$least)
    }
  }
})

test_that("a chain that waits for its retry holds up no other", {
  slept <- new.env(parent = emptyenv())
  local_mocked_bindings(retry_sleep = function(seconds) {
    slept$for_s <- c(slept$for_s, seconds)
    slept$at <- proc.time()[["elapsed"]]
  })
  pages <- list(
    function(visit) {
      if (visit > 1L) {
        return(urlset_xml(fr_a))
      }
      slept$asked <- proc.time()[["elapsed"]]
      list(status = 503L, headers = list("Retry-After" = "9"))
    },
    fr_to("2b.xml"),
    fr_to("2c.xml"),
    urlset_xml(fr_a)
  )
  names(pages) <- paste0(fr_a, c("1.xml", "2.xml", "2b.xml", "2c.xml"))
  log <- fr_serve(pages)
  got <- fetch_side_by_side(
    names(pages)[1:2],
    policy = request_policy(retry = request_retry(max_tries = 2L))
  )
  expect_identical(vapply(got, `[[`, 0L, "status"), c(200L, 200L))
  expect_identical(
    log$urls,
    paste0(fr_a, c("1.xml", "2.xml", "2b.xml", "2c.xml", "1.xml"))
  )
  # The wait is 9 s from the answer on, less what has passed since.
  expect_length(slept$for_s, 1L)
  expect_gte(slept$for_s, 9 - (slept$at - slept$asked) - 0.01)
  expect_lte(slept$for_s, 9)
})

# ---- what one hop may do to the others ---------------------------------------

test_that("a hop that got no open file is fetched again by itself", {
  urls <- paste0(fr_a, 1:3, ".xml")
  pages <- stats::setNames(lapply(urls, urlset_xml), urls)
  batch <- fetch_hops
  short <- function(hops, max_active) {
    lacking <- lapply(hops[-1L], function(hop) {
      fake_failure("pin-mismatch", check = "absent")
    })
    c(batch(hops[1L], max_active), lacking)
  }
  log <- fr_serve(pages)
  local_mocked_bindings(fetch_hops = short)
  got <- fetch_side_by_side(urls, max_active = 3L)
  expect_identical(vapply(got, `[[`, 0L, "status"), rep(200L, 3L))
  expect_identical(log$urls, urls)

  # Another address than the one that was checked stays a failure, and so does a
  # trace that could not be read: something may have been sent.
  for (detail in list(
    list(check = "other-address"),
    list(check = "absent", callback = "debug")
  )) {
    local_mocked_bindings(fetch_hops = function(hops, max_active) {
      lapply(hops, function(hop) {
        do.call(fake_failure, c("pin-mismatch", detail))
      })
    })
    got <- fetch_side_by_side(urls, max_active = 3L)
    expect_identical(
      vapply(got, fetch_failure_code, character(1)),
      rep("FETCH_FAILED", 3L)
    )
    expect_identical(log$urls, urls)
  }
})

test_that("a hop that is fetched again takes its host's slot anew", {
  # The round takes 6 seconds of an interval of 5, and only then is the hop on
  # the second host fetched. Its next request is due 5 seconds later.
  urls <- c(paste0(fr_a, "1.xml"), paste0(fr_b, c("1.xml", "2.xml")))
  clock <- fr_clock(5, stats::setNames(lapply(urls, urlset_xml), urls))
  batch <- fetch_hops
  local_mocked_bindings(fetch_hops = function(hops, max_active) {
    if (length(hops) == 1L) {
      return(batch(hops, max_active))
    }
    clock$at <- clock$at + 6
    c(batch(hops[1L], 1L), list(fake_failure("pin-mismatch", check = "absent")))
  })
  fetch_side_by_side(urls, max_active = 8L, throttle_state = clock$state)
  expect_identical(clock$sent[[urls[[2L]]]], 6)
  expect_identical(clock$sent[[urls[[3L]]]], 11)
})

test_that("an error in one chain ends that chain alone", {
  urls <- paste0(fr_a, 1:3, ".xml")
  fr_serve(stats::setNames(lapply(urls, urlset_xml), urls))
  for (step in c("fetch_chain_prepare", "fetch_chain_settle")) {
    real <- sitemapr_test_internal(step)
    broken <- function(chain, ...) {
      if (chain$url == urls[[2L]]) {
        stop("injected")
      }
      real(chain, ...)
    }
    got <- local({
      do.call(local_mocked_bindings, stats::setNames(list(broken), step))
      fetch_side_by_side(urls, max_active = 3L)
    })
    expect_s3_class(got[[2L]], "sitemapr_internal_error")
    expect_identical(got[[2L]]$source, urls[[2L]])
    expect_identical(vapply(got[-2L], `[[`, 0L, "status"), c(200L, 200L))
  }
})

test_that("an error over a host's slot ends its own chain alone", {
  urls <- paste0(fr_a, 1:3, ".xml")
  clock <- fr_clock(5, stats::setNames(lapply(urls, urlset_xml), urls))
  real <- throttle_host_key
  local_mocked_bindings(throttle_host_key = function(url) {
    if (url == urls[[2L]]) stop("injected") else real(url)
  })
  got <- fetch_side_by_side(urls, throttle_state = clock$state)
  expect_s3_class(got[[2L]], "sitemapr_internal_error")
  expect_identical(got[[2L]]$source, urls[[2L]])
  expect_identical(vapply(got[-2L], `[[`, 0L, "status"), c(200L, 200L))
})

test_that("an error of the whole batch names no child", {
  local_mocked_bindings(fetch_hops = function(...) stop("injected"))
  fr_serve(list())
  cnd <- expect_error(
    fetch_side_by_side(paste0(fr_a, 1:2, ".xml")),
    class = "sitemapr_internal_error"
  )
  expect_identical(cnd$source, NA_character_)
})

test_that("the caller's time limit ends the call during a round", {
  local_mocked_bindings(fetch_chain_settle = function(...) {
    stop("reached elapsed time limit")
  })
  fr_serve(list())
  expect_error(
    fetch_side_by_side(paste0(fr_a, 1:2, ".xml")),
    "^reached elapsed time limit$"
  )
})

# ---- the real ssrfr ----------------------------------------------------------

# A server whose sitemaps take a third of a second each. `/peak` tells how many
# requests were open at once, and starts again.
fr_slow_app <- function() {
  app <- webfakes::new_app()
  app$locals$open <- 0L
  app$locals$peak <- 0L
  app$get("/peak", function(req, res) {
    peak <- app$locals$peak
    app$locals$peak <- 0L
    res$send(as.character(peak))
  })
  app$get(webfakes::new_regexp("^/(?<name>.*)$"), function(req, res) {
    if (is.null(res$locals$seen)) {
      res$locals$seen <- TRUE
      app$locals$open <- app$locals$open + 1L
      app$locals$peak <- max(app$locals$peak, app$locals$open)
      return(res$delay(1 / 3))
    }
    app$locals$open <- app$locals$open - 1L
    if (startsWith(req$params$name, "moved")) {
      return(res$redirect(sub("moved", "/leaf", req$params$name, fixed = TRUE)))
    }
    res$set_type("text/plain")
    res$send(paste0("https://a.example/", req$params$name, "\n"))
  })
  app
}

test_that("fetches overlap on a real server, and no more than max_active", {
  skip_if_not_installed("webfakes")
  server <- webfakes::local_app_process(
    fr_slow_app(),
    opts = webfakes::server_opts(num_threads = 20L)
  )
  local_loopback_policy(loopback_port(server$url("/")))
  peak <- function() {
    con <- url(server$url("/peak"))
    on.exit(close(con))
    as.integer(readLines(con, warn = FALSE))
  }
  urls <- server$url(paste0("/", c(paste0("leaf", 1:6), "moved7", "moved8")))
  children <- data.frame(loc = urls)
  read <- function(max_active) {
    got <- expand_index(
      server$url("/index"),
      children,
      max_active = max_active
    )
    list(got = stable_sources(got), peak = peak())
  }
  one <- read(1L)
  expect_identical(one$peak, 1L)
  expect_identical(nrow(one$got$rows), 8L)
  for (max_active in c(3L, 8L)) {
    many <- read(max_active)
    expect_gt(many$peak, 1L)
    expect_lte(many$peak, max_active)
    expect_identical(many$got, one$got)
  }
})
