# Helpers for the tests that hold read_sitemap(), validate_sitemap() and
# audit_sitemap() to one path (#68): a scripted server, documents, and what each
# entry point makes of one source.

op_site <- "https://example.com/"
op_ns <- 'xmlns="http://www.sitemaps.org/schemas/sitemap/0.9"'

op_url <- function(...) paste0(op_site, ..., recycle0 = TRUE)

# Entries take <lastmod>s, so that date checks have something to read.
op_urlset <- function(..., lastmod = "2024-01-02") {
  locs <- c(...)
  urls <- sprintf(
    "<url><loc>%s</loc><lastmod>%s</lastmod></url>",
    op_url(locs),
    rep_len(lastmod, length(locs))
  )
  sprintf("<urlset %s>%s</urlset>", op_ns, paste(urls, collapse = ""))
}

op_index <- function(...) {
  locs <- op_url(c(...))
  children <- sprintf("<sitemap><loc>%s</loc></sitemap>", locs)
  sprintf(
    "<sitemapindex %s>%s</sitemapindex>",
    op_ns,
    paste(children, collapse = "")
  )
}

op_gzip <- function(x) {
  file <- withr::local_tempfile()
  con <- gzfile(file, "wb")
  writeBin(if (is.raw(x)) x else charToRaw(x), con)
  close(con)
  readBin(file, "raw", file.size(file))
}

# A tar of `members`, a named list of character or raw contents. A name that
# ends in "/" is a directory.
op_tar <- function(members) {
  put <- function(block, at, text) {
    text <- charToRaw(text)
    block[at + seq_along(text)] <- text
    block
  }
  blocks <- lapply(seq_along(members), function(i) {
    name <- names(members)[[i]]
    body <- members[[i]]
    body <- if (is.character(body)) charToRaw(body) else body
    head <- put(raw(512L), 0L, name)
    head <- put(head, 124L, sprintf("%011o", length(body)))
    head <- put(head, 156L, if (endsWith(name, "/")) "5" else "0")
    head <- put(head, 257L, "ustar")
    c(head, body, raw(-length(body) %% 512L))
  })
  c(unlist(blocks), raw(1024L))
}

op_file <- function(x, fileext = ".xml", env = parent.frame()) {
  path <- withr::local_tempfile(fileext = fileext, .local_envir = env)
  writeBin(if (is.raw(x)) x else charToRaw(x), path)
  path
}

# Serve `pages` (path -> a body, or list(status =, body =, headers =), or a
# function that raises) and record every request, in order, in the returned
# environment. A path not listed is a 404.
op_serve <- function(pages, env = parent.frame()) {
  seen <- new.env(parent = emptyenv())
  seen$urls <- character(0)
  httr2::local_mocked_responses(
    function(req) {
      seen$urls <- c(seen$urls, req$url)
      page <- pages[[sub(op_site, "", req$url, fixed = TRUE)]]
      if (is.function(page)) {
        page <- page()
      }
      if (is.null(page)) {
        page <- list(status = 404L)
      }
      if (!is.list(page)) {
        page <- list(body = page)
      }
      body <- page$body
      httr2::response(
        status_code = if (is.null(page$status)) 200L else page$status,
        url = req$url,
        headers = utils::modifyList(
          list("Content-Type" = "application/xml"),
          as.list(page$headers)
        ),
        body = if (is.character(body)) charToRaw(body) else as.raw(body)
      )
    },
    env = env
  )
  seen
}

# The mock errors that the fake ssrfr reports as a timeout and as a failed
# connection.
op_timeout <- function() {
  rlang::abort("slow", class = c("httr2_timeout", "httr2_failure"))
}
op_unreachable <- function() {
  rlang::abort("connection refused", class = "httr2_failure")
}

op_quiet <- function(expr) suppressWarnings(expr)

# The class that tells one failure from another, or "ok".
op_raised <- function(expr) {
  cnd <- op_quiet(tryCatch(
    {
      expr
      NULL
    },
    error = identity
  ))
  if (is.null(cnd)) "ok" else class(cnd)[[1L]]
}

op_joined <- function(x) paste(unique(x), collapse = " ")
