# How many redirects are followed, and which are an error (#81): Google follows
# 10, sitemapr 20, and a robots.txt gets 5.

skip_on_cran()

# A server where `<name>-<n>` takes `n` redirects to `<name>-0`, which has
# `body`. `loop-1` and `loop-0` redirect to each other.
rc_serve <- function(..., env = parent.frame()) {
  bodies <- list(...)
  hop <- function(to) list(status = 301L, headers = list(Location = op_url(to)))
  pages <- list("loop-0" = hop("loop-1"), "loop-1" = hop("loop-0"))
  for (name in names(bodies)) {
    at <- function(n) sprintf("%s-%d", name, n)
    pages[[at(0L)]] <- bodies[[name]]
    pages[at(1:25)] <- lapply(at(0:24), hop)
  }
  op_serve(pages, env = env)
}

rc_page <- "<html><head></head><body>x</body></html>"
rc_code <- "FETCH_REDIRECT_LIMIT"

test_that("the default follows 20 redirects, and an option or argument wins", {
  expect_identical(fetch_limits()$max_redirects, 20L)
  withr::local_options(sitemapr.max_redirects = 3L)
  expect_identical(fetch_limits()$max_redirects, 3L)
  expect_identical(fetch_limits(max_redirects = 12)$max_redirects, 12L)
})

test_that("a page is told by the number of its redirects", {
  rc_serve(
    p = list(body = rc_page, headers = list("Content-Type" = "text/html"))
  )
  found <- function(path, ...) {
    f <- validate_sitemap(
      op_file(op_urlset(path)),
      inspect_pages = TRUE,
      limits = fetch_limits(...)
    )
    f <- f[f$code %in% c("PAGE_STATUS_REDIRECT", "PAGE_REDIRECT_CHAIN"), ]
    paste(f$code, f$severity, sub("^[^ ]+ [^ ]+ [^ ]+ ", "", f$message))
  }
  to <- function(n, s) {
    sprintf(
      "PAGE_STATUS_REDIRECT warning redirects to %s (%d redirect%s).",
      op_url("p-0"),
      n,
      s
    )
  }
  expect_identical(found("p-0"), character(0))
  expect_identical(found("p-1"), to(1L, ""))
  expect_identical(found("p-5"), to(5L, "s"))
  expect_identical(found("p-10"), to(10L, "s"))
  for (n in c(11L, 20L)) {
    expect_identical(
      found(paste0("p-", n)),
      sprintf(
        "PAGE_REDIRECT_CHAIN error is reached after %d redirects; %s.",
        n,
        "Google follows 10 at most"
      )
    )
  }
  over <- "PAGE_REDIRECT_CHAIN error was not reached: it redirects more than"
  expect_identical(
    found("p-21"),
    paste(over, "20 times (Google follows 10 at most).")
  )
  expect_identical(
    found("loop-0"),
    paste(over, "20 times, in a loop (Google follows 10 at most).")
  )
  # Under a lower limit of the caller nobody knows what Google would do.
  own <- "(the `max_redirects` of this call)."
  expect_identical(found("p-5", max_redirects = 3), paste(over, "3 times", own))
  expect_identical(found("p-2", max_redirects = 1), paste(over, "1 time", own))
  expect_identical(found("p-3", max_redirects = 3), to(3L, "s"))

  f <- validate_sitemap(
    op_file(op_urlset("p-20", "p-21")),
    inspect_pages = TRUE
  )
  f <- f[f$code == "PAGE_REDIRECT_CHAIN", ]
  expect_setequal(
    vapply(f$evidence, `[[`, "", "excerpt"),
    c("20 redirects", "more than 20 redirects")
  )
})

test_that("a submitted sitemap is read after 20 redirects, an error above 10", {
  rc_serve(s = op_urlset("1"))
  for (n in c(1L, 5L, 10L, 11L, 20L)) {
    url <- op_url("s-", n)
    audit <- audit_sitemap(url)
    f <- audit_findings(audit)
    expect_identical(audit_urls(audit)$loc, op_url("1"))
    if (n <= 10L) {
      expect_false(rc_code %in% f$code)
      next
    }
    f <- f[f$code == rc_code, ]
    expect_identical(f$severity, "error")
    expect_identical(f$subject_ref, url)
    expect_identical(
      f$message,
      sprintf(
        "Sitemap %s is reached after %d redirects; Google follows 10 at most.",
        url,
        n
      )
    )
  }
  expect_in(rc_code, validate_sitemap(op_url("s-11"))$code)
  expect_identical(read_sitemap(op_url("s-11"))$loc, op_url("1"))
})

test_that("a sitemap that is not reached has the same code", {
  rc_serve(s = op_urlset("1"))
  for (path in c("s-21", "loop-0")) {
    url <- op_url(path)
    expect_error(read_sitemap(url), class = "sitemapr_redirect_limit")
    several <- validate_sitemaps(c(url, op_url("s-0")))
    for (f in list(audit_findings(audit_sitemap(url)), several)) {
      f <- f[f$layer == "fetch", ]
      expect_identical(f$code, rc_code)
      expect_identical(f$severity, "error")
      expect_match(f$message, "it redirects more than 20 times")
      expect_match(f$message, "(Google follows 10 at most)", fixed = TRUE)
      expect_identical(grepl("loop,|in a loop", f$message), path == "loop-0")
    }
  }
  own <- tryCatch(
    read_sitemap(op_url("s-5"), limits = fetch_limits(max_redirects = 4)),
    error = conditionMessage
  )
  expect_match(own, "more than 4 times (the `max_redirects`", fixed = TRUE)
  expect_no_match(own, "Google")
})

test_that("an index child is followed and told like a submitted sitemap", {
  paths <- c(paste0("s-", c(1L, 5L, 10L)), "a-11", "b-20", "s-21", "loop-0")
  rc_serve(
    s = op_urlset("1"),
    a = op_urlset("2"),
    b = op_urlset("3"),
    i = do.call(op_index, as.list(paths))
  )
  index <- op_url("i-0")
  rows <- op_quiet(read_sitemap(index))
  expect_setequal(rows$loc, op_url(1:3))
  f <- op_quiet(validate_sitemap(index))
  streamed <- op_quiet(audit_sitemap(index, collect = FALSE))
  expect_identical(audit_findings(streamed), f)
  # A child that was not reached is a gap, one that was reached is not.
  checks <- check_verdicts(f)
  gap <- checks$missed[checks$code == "ENCODING_NOT_UTF8"][[1L]]
  expect_identical(gap, rc_code)
  f <- f[f$layer == "fetch", ]
  expect_identical(unique(f$code), rc_code)
  expect_identical(unique(f$severity), "error")
  expect_setequal(f$subject_ref, op_url(c("a-11", "b-20", "s-21", "loop-0")))
  message <- function(path) f$message[f$subject_ref == op_url(path)]
  expect_match(message("a-11"), "is reached after 11 redirects")
  expect_match(message("b-20"), "is reached after 20 redirects")
  expect_match(message("s-21"), "more than 20 times (Google", fixed = TRUE)
  expect_match(message("loop-0"), "more than 20 times, in a loop")
})

test_that("two long chains to one sitemap are two errors", {
  rc_serve(
    s = op_urlset("1"),
    i = op_index("s-11", "s-12", "s-0")
  )
  chains <- op_url(c("s-11", "s-12"))
  told <- function(f) {
    f <- f[f$code == rc_code, ]
    expect_identical(
      sub("^Sitemap ([^ ]+) .*$", "\\1", f$message),
      f$subject_ref
    )
    sort(f$subject_ref)
  }
  expect_identical(told(validate_sitemap(op_url("i-0"))), chains)
  streamed <- audit_sitemap(op_url("i-0"), collect = FALSE)
  expect_identical(told(audit_findings(streamed)), chains)
  for (x in list(chains, rev(chains), c(op_url("s-0"), chains))) {
    expect_identical(told(validate_sitemaps(x)), chains)
    expect_identical(told(audit_findings(audit_sitemap(x))), chains)
  }
})

test_that("a long chain is told when what it leads to cannot be read", {
  rc_serve(
    t = list(
      body = c(as.raw(c(0xFF, 0xFE)), charToRaw(op_url("1"))),
      headers = list("Content-Type" = "text/plain")
    ),
    h = "<!DOCTYPE html><html></html>",
    o = "<foo></foo>",
    i = op_index("t-11", "h-11", "o-11"),
    s = op_urlset("1")
  )
  codes <- c(
    t = "UNSUPPORTED_FORMAT",
    h = "UNSUPPORTED_HTML_MASQUERADE",
    o = "UNSUPPORTED_ROOT"
  )
  told <- function(f) {
    chain <- f$code == rc_code
    list(
      sort(f$subject_ref[chain]),
      sort(grep("^UNSUPPORTED_", f$code, value = TRUE))
    )
  }
  expect_identical(
    told(validate_sitemap(op_url("i-0"))),
    list(op_url(c("h-11", "o-11", "t-11")), sort(unname(codes)))
  )
  for (name in names(codes)) {
    url <- op_url(name, "-11")
    several <- validate_sitemaps(c(url, op_url("s-0")))
    audit <- audit_findings(audit_sitemap(url))
    for (f in list(several, audit)) {
      expect_identical(told(f), list(url, codes[[name]]))
    }
    # The document was read, so that is what left the checks without rows.
    checks <- attr(audit, "source_checks")
    expect_identical(unique(checks$reason), codes[[name]])
  }
})

test_that("a loop that the last redirect closes is named", {
  hop <- list(status = 301L, headers = list(Location = op_url("self")))
  op_serve(list(self = hop, to = hop))
  read <- function(path, limit) {
    tryCatch(
      read_sitemap(op_url(path), limits = fetch_limits(max_redirects = limit)),
      sitemapr_redirect_limit = conditionMessage
    )
  }
  expect_match(read("self", 0L), "more than 0 times, in a loop", fixed = TRUE)
  expect_match(read("to", 1L), "more than 1 time, in a loop", fixed = TRUE)
  expect_no_match(read("to", 0L), "loop")
})

test_that("an address without a scheme is told by the chain that worked", {
  secure <- op_url("s-0")
  plain <- function(n) sub("^https", "http", op_url("s-", n))
  pages <- lapply(plain(0:10), function(to) {
    list(status = 301L, headers = list(Location = to))
  })
  names(pages) <- plain(1:11)
  pages[[plain(0)]] <- op_urlset("1")
  httr2::local_mocked_responses(function(req) {
    if (startsWith(req$url, "https:")) {
      rlang::abort("refused", class = c("httr2_failure", "httr2_error"))
    }
    page <- pages[[req$url]]
    if (is.character(page)) {
      page <- list(status = 200L, body = charToRaw(page))
    }
    do.call(httr2::response, page)
  })
  f <- validate_sitemap(sub("^https://", "", op_url("s-11")))
  f <- f[f$code == rc_code, ]
  expect_match(f$message, paste(plain(11), "is reached after 11"), fixed = TRUE)
})

test_that("a capture that did not reach its sitemap has failed", {
  rc_serve(s = op_urlset("1"))
  state <- function(path) {
    audit <- audit_sitemap(op_url(path), coverage = TRUE)
    compare_sitemap_audits(audit, audit, coverage = TRUE)$coverage$old
  }
  expect_identical(state("loop-0"), "failed")
  expect_identical(state("s-11"), state("s-1"))
})

test_that("robots.txt keeps its limit of 5 redirects", {
  robots <- paste("Sitemap:", op_url("s-0"))
  tried <- function(n, ...) {
    hop <- function(to) {
      list(status = 301L, headers = list(Location = op_url(to)))
    }
    pages <- stats::setNames(
      c(
        list(hop(paste0("r-", n - 1L))),
        lapply(seq_len(n - 1L) - 1L, function(i) {
          hop(paste0("r-", i))
        })
      ),
      c("robots.txt", if (n > 1L) paste0("r-", seq_len(n - 1L)))
    )
    pages[["r-0"]] <- robots
    server <- op_serve(c(pages, "s-0" = op_urlset("1")))
    tree <- sitemap_tree(op_site, use_known_paths = FALSE, ...)
    list(sitemaps = tree$sitemap_url, requests = length(server$urls))
  }
  expect_identical(tried(5L)$sitemaps, op_url("s-0"))
  expect_identical(tried(6L), list(sitemaps = character(0), requests = 6L))
  high <- fetch_limits(max_redirects = 30)
  expect_identical(tried(6L, net_limits = high)$sitemaps, character(0))
  # A lower limit of the caller wins here too.
  low <- fetch_limits(max_redirects = 2)
  expect_identical(tried(3L, net_limits = low)$requests, 3L)
})
