# No message has a control character from a document (#141). The columns that
# hold data keep it.

skip_on_cran()

# ESC, BEL, a C1 control (CSI) and a mark that turns the direction of text.
mt_bad <- "\u001b\u0007\u009b\u202e"
# The same without the characters that XML does not allow.
mt_xml <- "\u009b\u202e"
mt_pattern <- "[\\x01-\\x09\\x0b-\\x1f\\x7f\u0080-\u009f\u202a-\u202e]"

mt_expect_clean <- function(text) {
  expect_false(any(grepl(mt_pattern, text, perl = TRUE)))
}

# The warnings, the messages and the error of `expr`, and its value.
mt_signals <- function(expr) {
  heard <- new.env(parent = emptyenv())
  value <- tryCatch(
    withCallingHandlers(expr, condition = function(cnd) {
      heard$said <- c(heard$said, conditionMessage(cnd))
      if (inherits(cnd, "warning")) invokeRestart("muffleWarning")
    }),
    error = function(cnd) NULL
  )
  list(said = heard$said, value = value)
}

mt_file <- function(text, ext) {
  path <- withr::local_tempfile(fileext = ext, .local_envir = parent.frame())
  writeBin(charToRaw(enc2utf8(text)), path)
  path
}

test_that("message_text() encodes controls and leaves other text", {
  expect_identical(
    message_text(c(i = paste0("a b", mt_bad, "\t\r\n\u00e9"), "x y", NA)),
    c(i = "a b%1B%07%C2%9B%E2%80%AE%09%0D%0A\u00e9", "x y", NA)
  )
  expect_identical(
    message_text(c("a\nb", "a\nb\r"), lines = c(TRUE, FALSE)),
    c("a\nb", "a%0Ab%0D")
  )
  expect_identical(message_text("a\nb\r", lines = TRUE), "a\nb%0D")
  expect_identical(message_text("a\xffb"), "a%FFb")
  expect_identical(message_text(character()), character())
  # The colors of rlang are no text of the document.
  expect_identical(message_text("\033[1mCaused\033[22m\nb", TRUE), "Caused\nb")
})

test_that("a text of many controls takes linear time", {
  make <- function(n) strrep("\u202e\u001b", n)
  shown <- expect_linear_time(message_text, make, 2e4)
  expect_identical(substr(shown, 1L, 12L), "%E2%80%AE%1B")
})

test_that("a session with colors changes no message", {
  path <- mt_file("<urlset><url></urlset>", ".xml")
  said <- function() {
    problems <- attr(read_sitemaps(c(path, path)), "problems")
    callback <- function(...) rlang::abort(c("cb", i = "hint"))
    leaf <- expect_error(stream_emit_leaf(callback, NULL, NULL))
    c(problems$message, conditionMessage(leaf))
  }
  plain <- withr::with_options(list(cli.num_colors = 1L), said())
  colors <- withr::with_options(list(cli.num_colors = 256L), said())
  expect_identical(colors[[1L]], plain[[1L]])
  # rlang colors the causes of a condition that it shows.
  expect_identical(gsub("\033\\[[0-9;]*m", "", colors), plain)
  expect_no_match(colors, "%1B")
})

test_that("abort() and warn() clean what they are given", {
  f <- function() {
    abort(c("a\u001b", i = "b\nc"), class = "k", at = "d\u001b", parent = p)
  }
  p <- simpleError("e\u001b\nf")
  cnd <- expect_error(f(), class = "k")
  expect_identical(
    rlang::cnd_message(cnd, inherit = FALSE),
    "a%1B\ni b%0Ac"
  )
  expect_identical(conditionMessage(cnd$parent), "e%1B\nf")
  expect_identical(cnd$at, "d\u001b")
  # No function that the user called: ours are not theirs to know.
  expect_null(cnd$call)
  expect_null(rlang::catch_cnd(abort("a", call = NULL))$call)
  g <- function() warn("a\u009b", class = "k")
  cnd <- expect_warning(g(), class = "k")
  expect_identical(conditionMessage(cnd), "a%C2%9B")
})

test_that("a parser's warning is given on without controls", {
  x <- paste0("<urlset xmlns:a='", mt_xml, "&#10;Error: b'/>")
  heard <- mt_signals(read_sitemap_xml(x))
  expect_gt(length(heard$said), 0L)
  mt_expect_clean(heard$said)
  expect_no_match(heard$said, "\nError")
})

test_that("no finding on a text sitemap has controls in its message", {
  lines <- c(
    paste0("https://a.test/", mt_bad),
    sprintf("%s/relative", mt_bad),
    paste0("https://user:pw", mt_bad, "@a.test/"),
    paste0("https://a.test:9x", mt_bad, "/"),
    paste0("https://", mt_bad, "/"),
    paste0("ftp://a.test/", mt_bad),
    paste0("https://b.test/#", mt_bad),
    paste0("https://a.test/", strrep("a", 2100L), mt_bad)
  )
  path <- mt_file(paste(lines, collapse = "\n"), ".txt")
  heard <- mt_signals(validate_sitemap(path))
  expect_gt(nrow(heard$value), 4L)
  mt_expect_clean(c(heard$said, heard$value$message))
  heard <- mt_signals(read_sitemap(path))
  mt_expect_clean(c(heard$said, attr(heard$value, "problems")$message))
  expect_true(any(grepl("\u001b", heard$value$loc, fixed = TRUE)))
})

mt_sitemap <- function() {
  mark <- function(tag, value) sprintf("<%s>%s%s</%s>", tag, value, mt_xml, tag)
  loc <- mark("loc", "https://a.test/p")
  urls <- c(
    paste0(
      loc,
      mark("lastmod", "2024"),
      mark("changefreq", "daily"),
      mark("priority", "0.5")
    ),
    paste0(loc, "<priority>7</priority>", mark("foo", "a")),
    paste0(
      loc,
      sprintf(
        "<xhtml:link rel='alternate%1$s' hreflang='xx%1$s' href='/b%1$s'/>",
        mt_xml
      ),
      sprintf(
        "<xhtml:link rel='alternate' hreflang='xx%1$s' href='/b%1$s'/>",
        mt_xml
      )
    ),
    paste0(
      loc,
      "<image:image>",
      mark("image:loc", "/i"),
      mark("image:x", "a"),
      "</image:image>",
      "<video:video>",
      mark("video:thumbnail_loc", "/i"),
      mark("video:duration", "0"),
      mark("video:rating", "9"),
      mark("video:publication_date", "2024"),
      mark("video:family_friendly", "yes"),
      "</video:video>",
      "<news:news><news:publication>",
      mark("news:name", "N"),
      mark("news:language", "x"),
      "</news:publication>",
      mark("news:publication_date", "2024"),
      "</news:news>"
    ),
    mark("loc", "https://a.test:9x/"),
    mark("loc", "&#10;b&#10;c"),
    mark("loc", "ftp://a.test/")
  )
  paste0(
    "<urlset xmlns='http://www.sitemaps.org/schemas/sitemap/0.9'",
    " xmlns:xhtml='http://www.w3.org/1999/xhtml'",
    " xmlns:image='http://www.google.com/schemas/sitemap-image/1.1'",
    " xmlns:video='http://www.google.com/schemas/sitemap-video/1.1'",
    " xmlns:news='http://www.google.com/schemas/sitemap-news/0.9'>",
    paste0("<url>", urls, "</url>", collapse = ""),
    "</urlset>"
  )
}

test_that("no finding on an XML sitemap has controls in its message", {
  path <- mt_file(mt_sitemap(), ".xml")
  heard <- mt_signals(audit_sitemap(
    path,
    checks = c("google", "bing", "yandex")
  ))
  found <- heard$value$findings
  expect_gt(nrow(found), 10L)
  mt_expect_clean(c(heard$said, found$message))
  expect_false(any(grepl("\n", found$message, fixed = TRUE)))
  heard <- mt_signals(read_sitemap(path))
  mt_expect_clean(c(heard$said, attr(heard$value, "problems")$message))
})

test_that("no finding on an index has controls in its message", {
  index <- paste0(
    "<sitemapindex xmlns='http://www.sitemaps.org/schemas/sitemap/0.9'>",
    paste0(
      "<sitemap><loc>",
      c("https://a.test/s", "/b", "ftp://a.test/", "https://a.test:9x/"),
      mt_xml,
      "</loc></sitemap>",
      collapse = ""
    ),
    "</sitemapindex>"
  )
  path <- mt_file(index, ".xml")
  scripted_net(list())
  for (offline in c(TRUE, FALSE)) {
    heard <- mt_signals(validate_sitemap(path, offline = offline))
    expect_gt(nrow(heard$value), 1L)
    mt_expect_clean(c(heard$said, heard$value$message))
  }
  heard <- mt_signals(read_sitemap(path))
  mt_expect_clean(c(heard$said, attr(heard$value, "problems")$message))
})

test_that("no condition about a robots.txt or a root has controls", {
  robots <- c(
    paste0("Sitemap: https://a.test/", mt_bad),
    paste0("Sitemap: ", mt_bad),
    paste0("Sitemap: user:se/secret", mt_bad, "@a.test/")
  )
  scripted_net(list())
  heard <- mt_signals(audit_sitemap(
    "https://a.test/",
    from = "root",
    use_known_paths = FALSE,
    robots_txt = robots
  ))
  expect_gt(nrow(heard$value$findings), 0L)
  mt_expect_clean(c(
    heard$value$findings$message,
    heard$value$problems$message
  ))
  said <- mt_signals(parse_robots_sitemaps(paste(robots, collapse = "\n")))$said
  expect_gt(length(said), 0L)
  mt_expect_clean(c(heard$said, said))
  expect_false(any(grepl("secret", said, fixed = TRUE)))
  for (body in c(
    "<a\u202e/>",
    paste0("<\u00e9 b='", mt_xml, "'/>"),
    paste0("<urlset>&", mt_xml, ";</urlset>"),
    paste0("<urlset></", "x", mt_xml, ">")
  )) {
    path <- mt_file(body, ".xml")
    mt_expect_clean(mt_signals(read_sitemap(path))$said)
    heard <- mt_signals(validate_sitemap(c(path, path)))
    mt_expect_clean(c(heard$said, heard$value$message))
  }
})

test_that("a finding of the robots check has no controls in its message", {
  skip_if_no_robots_check()
  scripted_net(list(
    "https://a.test/robots.txt" = net_robots("User-agent: *", "Disallow: /"),
    "https://a.test/s.txt" = net_answer(paste0("https://a.test/", mt_bad))
  ))
  heard <- mt_signals(validate_sitemap(
    "https://a.test/s.txt",
    check_robots = TRUE
  ))
  said <- found(heard$value, "ROBOTS_DISALLOWED")$message
  expect_length(said, 1L)
  mt_expect_clean(c(heard$said, heard$value$message))
})

test_that("every condition goes through abort() or warn()", {
  around <- function(x) {
    if (!is.call(x)) {
      return(FALSE)
    }
    is_direct <- is.call(x) &&
      is.call(x[[1L]]) &&
      deparse(x[[1L]])[1L] %in% paste0("rlang::", c("abort", "warn", "inform"))
    is_direct || any(vapply(as.list(x), around, NA))
  }
  ns <- asNamespace("sitemapr")
  functions <- Filter(is.function, as.list(ns, all.names = TRUE))
  found <- vapply(functions, function(f) around(body(f)), NA)
  expect_setequal(names(which(found)), c("abort", "warn"))
})
