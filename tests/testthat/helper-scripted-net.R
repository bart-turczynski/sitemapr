# A scripted network for the tests of the safety settings and the login (seor
# ADR 0016). Both sitemapr's own requests and those of the robots check get
# their answers from `routes`, a list by URL (or by site, for every path of it),
# and each request is noted. Nothing goes online: an address without a route
# fails like a dead host.
#
# `net$asked()` gives the URLs, `net$log()` one row for each request, with what
# it carried.
scripted_net <- function(routes, env = parent.frame()) {
  seen <- new.env(parent = emptyenv())
  httr2::local_mocked_responses(
    function(req) {
      headers <- httr2::req_get_headers(req, "reveal")
      field <- function(name) {
        value <- headers[ascii_lower(names(headers)) == name]
        if (length(value)) as.character(value[[1L]]) else NA_character_
      }
      row <- data.frame(
        url = req$url,
        user_agent = if (is.null(req$options$useragent)) {
          NA_character_
        } else {
          req$options$useragent
        },
        login = field("authorization"),
        key = field("x-key")
      )
      seen$log <- rbind(seen$log, row)
      route <- routes[[req$url]]
      if (is.null(route)) {
        route <- routes[[sub("^([^:]+://[^/]+).*$", "\\1", req$url)]]
      }
      if (is.function(route)) {
        route <- route(req, field)
      }
      if (is.null(route)) {
        rlang::abort("no route", class = "httr2_failure")
      }
      if (inherits(route, "condition")) {
        stop(route)
      }
      if (inherits(route, "ssrfr_failure")) {
        return(route)
      }
      route$url <- req$url
      do.call(httr2::response, route)
    },
    env = env
  )
  log <- function() seen$log
  list(
    log = log,
    asked = function(pattern = "") {
      grep(pattern, as.character(log()$url), value = TRUE)
    }
  )
}

net_answer <- function(body = "", type = "text/plain", status = 200L, ...) {
  list(
    status_code = status,
    headers = list(`Content-Type` = type, ...),
    body = charToRaw(body)
  )
}

net_robots <- function(...) net_answer(paste0(c(...), "\n", collapse = ""))

net_sitemap <- function(...) {
  net_answer(
    paste0(
      "<urlset xmlns=\"http://www.sitemaps.org/schemas/sitemap/0.9\">",
      paste0("<url><loc>", c(...), "</loc></url>", collapse = ""),
      "</urlset>"
    ),
    "application/xml"
  )
}

net_moved <- function(to, status = 302L) {
  net_answer("", status = status, Location = to)
}

net_page <- function(title = "Sign in", status = 200L) {
  net_answer(
    sprintf("<!DOCTYPE html><html><title>%s</title></html>", title),
    "text/html",
    status
  )
}

net_timeout <- function() {
  rlang::catch_cnd(rlang::abort("timed out", class = "httr2_timeout"))
}

# The findings of one code.
found <- function(findings, code) {
  findings[findings$code %in% code, , drop = FALSE]
}

# ssrfr's code in each finding's evidence, NA where there is none.
found_reason <- function(findings) {
  vapply(
    findings$evidence,
    function(cell) {
      if (is.null(cell$reason_code)) NA_character_ else cell$reason_code
    },
    ""
  )
}

# The message and the fields of a condition, without its backtrace, which quotes
# the caller's own call.
condition_fields <- function(cnd) {
  c(
    conditionMessage(cnd),
    unclass(cnd)[setdiff(names(cnd), c("trace", "call"))]
  )
}

# Everything a caller can see of `x` as text: its values, attributes and print.
shown_text <- function(x) {
  file <- tempfile()
  on.exit(unlink(file))
  dput(x, file, control = "all")
  paste(
    c(readLines(file, warn = FALSE), utils::capture.output(print(x))),
    collapse = "\n"
  )
}
