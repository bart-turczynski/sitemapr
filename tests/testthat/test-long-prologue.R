# What a source is when its root element is not in the first 4,096 bytes, or is
# not ASCII (#64, #30). Every route has to agree: a source submitted alone, an
# index child, an archive member and a guessed path.

lp_ns <- "http://www.sitemaps.org/schemas/sitemap/0.9"
lp_locs <- c("https://ex.com/a", "https://ex.com/b")

lp_urlset <- function(prefix = "") {
  p <- if (nzchar(prefix)) paste0(prefix, ":") else ""
  xmlns <- if (nzchar(prefix)) paste0("xmlns:", prefix) else "xmlns"
  entries <- sprintf("<%surl><%sloc>%s</%sloc></%surl>", p, p, lp_locs, p, p)
  paste0(
    sprintf('<%surlset %s="%s">', p, xmlns, lp_ns),
    paste(entries, collapse = ""),
    sprintf("</%surlset>", p)
  )
}

lp_index <- function(child) {
  sprintf(
    '<sitemapindex xmlns="%s"><sitemap><loc>%s</loc></sitemap></sitemapindex>',
    lp_ns,
    child
  )
}

lp_comment <- function(n) paste0("<!--", strrep("x", n), "-->")

lp_encode <- function(x, to = "UTF-8", bom = raw(0)) {
  c(bom, iconv(enc2utf8(x), "UTF-8", to, toRaw = TRUE)[[1L]])
}

lp_le <- as.raw(c(0xFF, 0xFE))
lp_be <- as.raw(c(0xFE, 0xFF))
lp_u <- "\u00fc"

# The ticket's readable bodies, each with the two URLs above.
lp_readable <- function() {
  decl <- '<?xml version="1.0" encoding="UTF-16LE"?>'
  spaces <- strrep(" ", 3000L)
  list(
    comment = lp_encode(paste0(lp_comment(5000L), lp_urlset())),
    whitespace = lp_encode(paste0(strrep("\n", 5000L), lp_urlset())),
    prefix = lp_encode(lp_urlset(lp_u)),
    utf16le_comment = lp_encode(
      paste0(decl, lp_comment(3000L), lp_urlset()),
      "UTF-16LE"
    ),
    utf16le_prefix = lp_encode(lp_urlset(lp_u), "UTF-16LE", lp_le),
    utf16be_prefix = lp_encode(lp_urlset(lp_u), "UTF-16BE", lp_be),
    utf16le_space = lp_encode(paste0(spaces, lp_urlset()), "UTF-16LE", lp_le),
    utf16be_space = lp_encode(paste0(spaces, lp_urlset()), "UTF-16BE", lp_be)
  )
}

lp_unreadable <- function() {
  list(
    blank = charToRaw("  \n\t\r\n"),
    blank_utf16 = lp_encode(" \n", "UTF-16LE", lp_le),
    bom_only = as.raw(c(0xEF, 0xBB, 0xBF)),
    open_comment = charToRaw("<!-- never closed"),
    cut_root = charToRaw(paste0(lp_comment(5000L), "<urls")),
    bracket = charToRaw("<"),
    png = as.raw(c(0x89, 0x50, 0x4E, 0x47, 0x0D, 0x0A, 0x1A, 0x0A, 0, 0, 0, 13))
  )
}

lp_root <- "https://ex.com/index.xml"
lp_child <- "https://ex.com/sitemap.xml"
lp_leaf <- "https://ex.com/leaf.xml"

lp_serve <- function(body, env = parent.frame()) {
  bodies <- list()
  bodies[[lp_root]] <- charToRaw(lp_index(lp_child))
  bodies[[lp_child]] <- body
  bodies[[lp_leaf]] <- charToRaw(lp_urlset())
  httr2::local_mocked_responses(
    function(req) {
      found <- bodies[[req$url]]
      httr2::response(
        status_code = if (is.null(found)) 404L else 200L,
        url = req$url,
        headers = list("Content-Type" = "application/xml"),
        body = if (is.null(found)) raw(0) else found
      )
    },
    env = env
  )
}

lp_codes <- function(findings) {
  codes <- unique(findings$code)
  sort(codes[!startsWith(codes, "ENCODING_")])
}

test_that("a root the preview misses is read on every route", {
  bodies <- lp_readable()
  for (name in names(bodies)) {
    lp_serve(bodies[[name]])
    expect_identical(read_sitemap(lp_child)$loc, lp_locs, info = name)
    expect_length(lp_codes(validate_sitemap(lp_child)), 0L)
    expect_length(lp_codes(audit_findings(audit_sitemap(lp_child))), 0L)
    # As an index child.
    rows <- read_sitemap(lp_root)
    expect_identical(rows$loc, lp_locs, info = name)
    expect_identical(nrow(problems(rows)), 0L, info = name)
    expect_length(lp_codes(validate_sitemap(lp_root)), 0L)
    # As a guessed path.
    audit <- audit_sitemap("https://ex.com", from = "root", use_robots = FALSE)
    expect_identical(audit_urls(audit)$loc, lp_locs, info = name)
    expect_identical(probe_url(lp_child)$detected_type, "sitemap", info = name)
  }
})

test_that("a local file and an archive member read the same", {
  for (body in lp_readable()) {
    dir <- withr::local_tempdir()
    path <- file.path(dir, "sitemap.xml")
    writeBin(body, path)
    expect_identical(read_sitemap(path)$loc, lp_locs)
    archive <- file.path(dir, "maps.tar.gz")
    withr::with_dir(
      dir,
      utils::tar(archive, "sitemap.xml", compression = "gzip", tar = "internal")
    )
    expect_identical(read_sitemap(archive)$loc, lp_locs)
  }
})

test_that("an index with a long opening comment is expanded", {
  lp_serve(charToRaw(paste0(lp_comment(5000L), lp_index(lp_leaf))))
  expect_identical(read_sitemap(lp_child)$loc, lp_locs)
  expect_length(lp_codes(validate_sitemap(lp_child)), 0L)
  expect_identical(read_sitemap(lp_root)$loc, lp_locs)
  expect_identical(lp_codes(validate_sitemap(lp_root)), "SITEMAP_INDEX_NESTED")
  expect_identical(probe_url(lp_child)$detected_type, "sitemap_index")

  # The sources name the index, so the report counts it as one.
  sources <- audit_sources(audit_sitemap(lp_child))
  expect_identical(sources$format, c("xml-sitemapindex", "xml-urlset"))
  expect_identical(
    attr(read_sitemap(lp_child), "sources")$format,
    sources$format
  )
})

test_that("a malformed sitemap behind a long comment is still a sitemap", {
  broken <- sub("</loc>", "&</loc>", lp_urlset(), fixed = TRUE)
  broken <- paste0(lp_comment(5000L), broken)
  bodies <- list(
    lp_encode(broken),
    lp_encode(broken, "UTF-16LE", lp_le)
  )
  for (body in bodies) {
    lp_serve(body)
    audit <- audit_sitemap("https://ex.com", from = "root", use_robots = FALSE)
    expect_identical(lp_codes(audit_findings(audit)), "UNSUPPORTED_FORMAT")

    dir <- withr::local_tempdir()
    writeBin(body, file.path(dir, "sitemap.xml"))
    archive <- file.path(dir, "maps.tar.gz")
    withr::with_dir(
      dir,
      utils::tar(archive, "sitemap.xml", compression = "gzip", tar = "internal")
    )
    out <- validate_sitemap(archive)
    expect_identical(lp_codes(out), "UNSUPPORTED_FORMAT")
    expect_identical(
      "ENCODING_BOM_DETECTED" %in% out$code,
      identical(body[1:2], lp_le)
    )
  }
})

test_that("an HTML page with a long opening comment is HTML", {
  page <- "<html><head><title>t</title></head><body><p>x</p></body></html>"
  lp_serve(charToRaw(paste0(lp_comment(5000L), page)))
  expect_identical(
    lp_codes(validate_sitemap(lp_child)),
    "UNSUPPORTED_HTML_MASQUERADE"
  )
  expect_identical(probe_url(lp_child)$detected_type, "html")
})

test_that("a blank robots.txt is still a robots.txt", {
  httr2::local_mocked_responses(function(req) {
    httr2::response(200L, url = req$url, body = charToRaw("\n"))
  })
  got <- probe_url("https://ex.com/robots.txt")
  expect_identical(got$detected_type, "robots_txt")
})

test_that("a feed with a long opening comment is a feed", {
  rss <- paste0(
    '<rss version="2.0"><channel><item>',
    "<link>https://ex.com/a</link></item></channel></rss>"
  )
  lp_serve(charToRaw(paste0(lp_comment(5000L), rss)))
  expect_identical(read_sitemap(lp_child)$loc, "https://ex.com/a")
  expect_length(lp_codes(validate_sitemap(lp_child)), 0L)
  expect_identical(read_sitemap(lp_root)$loc, "https://ex.com/a")
})

test_that("what cannot be read fails with a finding on every route", {
  bodies <- lp_unreadable()
  for (name in names(bodies)) {
    lp_serve(bodies[[name]])
    failure <- tryCatch(read_sitemap(lp_child), error = function(cnd) cnd)
    expect_true(
      inherits(failure, "sitemapr_unsupported_format") ||
        inherits(failure, "sitemapr_xml_parse_error"),
      info = name
    )
    expect_identical(
      lp_codes(validate_sitemap(lp_child)),
      "UNSUPPORTED_FORMAT",
      info = name
    )
    expect_identical(
      lp_codes(audit_findings(audit_sitemap(lp_child))),
      "UNSUPPORTED_FORMAT",
      info = name
    )
    expect_identical(nrow(problems(read_sitemap(lp_root))), 1L, info = name)
    child <- validate_sitemap(lp_root)
    expect_identical(lp_codes(child), "UNSUPPORTED_FORMAT", info = name)
    expect_identical(unique(child$subject_ref), lp_child, info = name)
  }
})

test_that("a body the parser accepts but the sniffer refuses is a finding", {
  bodies <- list(charToRaw("<urlset/>"), charToRaw("<foo/>"))
  for (body in bodies) {
    expect_error(
      refuse_format(list(bytes = body, format = "binary", gzip = FALSE)),
      class = "sitemapr_xml_parse_error"
    )
    decoded <- decode_opened(list(bytes = body, format = "binary"), NA)
    failure <- child_failure(decoded)
    # index_outcome_rules gives this kind UNSUPPORTED_FORMAT.
    expect_identical(failure$kind, "other-format")
    expect_match(failure$cause, "sniffed format: binary", fixed = TRUE)
  }
})

test_that("the opening bracket and the root sniff at the preview's edge", {
  root <- "<urlset>"
  for (n in 4090:4100) {
    # Leading whitespace never uses up the preview.
    padded <- paste0(strrep(" ", n), root)
    expect_identical(sniff_format(charToRaw(padded)), "xml-urlset")
    for (to in c("UTF-16LE", "UTF-16BE")) {
      expect_identical(sniff_format(lp_encode(padded, to)), "xml-urlset")
    }
    # A comment of `n` bytes in all, then the root.
    body <- charToRaw(paste0(lp_comment(n - 7L), root))
    expect_identical(sniff_format(body), "xml-urlset", info = as.character(n))
  }
})

test_that("the scan past the preview steps over every kind of prologue", {
  long <- lp_comment(5000L)
  kind <- function(...) sniff_format(charToRaw(paste0(...)))
  expect_identical(
    kind("<?xml version='1.0'?>", long, "<urlset>"),
    "xml-urlset"
  )
  expect_identical(kind(long, "\n<?x y?>\n<foo>"), "xml")
  expect_identical(kind(long, "<!DOCTYPE a [<!ENTITY b '>'>]><feed/>"), "feed")
  expect_identical(kind("<!DOCTYPE urlset>", long, " <urlset/>"), "xml-urlset")
  # No root: the end of the document, or a construct that never ends.
  expect_identical(kind(long), "xml")
  expect_identical(kind(long, " "), "xml")
  expect_identical(kind(long, "<!-- open"), "xml")
  expect_identical(kind(long, "<!DOCTYPE a [ b >"), "xml")
  # The scan gives up on many constructs; the parser still names the root.
  many <- strrep("<?a?>", 10001L)
  expect_identical(kind(many, "<urlset/>"), "xml-urlset")
  expect_identical(kind(many, "<urlset>"), "xml")
})

test_that("the scan reads one declaration, however many there are", {
  seen <- new.env(parent = emptyenv())
  window <- sniff_window
  testthat::local_mocked_bindings(
    sniff_window = function(...) {
      seen$windows <- seen$windows + 1L
      window(...)
    }
  )
  long <- lp_comment(5000L)
  # Each window is 4,096 bytes long, so many of them cost seconds (#112).
  for (body in c(strrep("<!a> ", 12000L), paste0(long, strrep("<!a>", 99L)))) {
    seen$windows <- 0L
    expect_identical(sniff_format(charToRaw(body)), "xml")
    expect_identical(seen$windows, 1L)
  }
  # Comments beside the one DOCTYPE that XML allows are no declarations.
  seen$windows <- 0L
  body <- paste0(long, "<!DOCTYPE urlset>", strrep("<!-- a -->", 99L))
  body <- charToRaw(paste0(body, "<urlset>"))
  expect_identical(sniff_format(body), "xml-urlset")
  expect_identical(seen$windows, 2L)
})

test_that("a DOCTYPE the scan cannot read is left to the parser", {
  entities <- paste(sprintf("<!ENTITY e%d 'v'>", 1:400), collapse = "")
  doctypes <- c(
    "<!DOCTYPE urlset [<!ENTITY a '[x]'>]>",
    "<!DOCTYPE urlset [<!-- ] -->]>",
    "<!DOCTYPE urlset [<!-- ] > <feed> -->]>",
    "<!DOCTYPE urlset [<!ENTITY a '[x]<br/><p>'>]>",
    "<!DOCTYPE urlset SYSTEM \"a>b\">",
    sprintf("<!DOCTYPE urlset [%s]>", entities)
  )
  for (doctype in doctypes) {
    for (comment in c("", lp_comment(5000L))) {
      body <- charToRaw(paste0(doctype, comment, lp_urlset()))
      expect_identical(sniff_format(body), "xml-urlset", info = doctype)
    }
  }
})

test_that("an HTML doctype settles a page that opens with another tag", {
  page <- charToRaw("<!doctype html><h1>404</h1>")
  expect_identical(sniff_format(page), "html")
})

test_that("a root name cut by the preview is not taken for another", {
  roots <- c("<a:urlset>", "<header>", "<feedback>", "<urlset>", "<html>")
  kinds <- c("xml-urlset", "xml", "xml", "xml-urlset", "html")
  for (n in 4080:4097) {
    for (i in seq_along(roots)) {
      body <- charToRaw(paste0(lp_comment(n - 7L), roots[[i]], strrep(" ", 20)))
      expect_identical(
        sniff_format(body),
        kinds[[i]],
        info = paste(n, roots[i])
      )
    }
  }
})

test_that("only a real opening bracket makes content XML", {
  expect_identical(sniff_format(as.raw(c(0x89, 0x3C, 0x00, 0x01))), "binary")
  # U+3C00 in marked UTF-16LE holds the byte of "<", not the character.
  expect_identical(sniff_format(c(lp_le, as.raw(c(0, 0x3C)))), "binary")
  expect_identical(sniff_format(charToRaw(" https://ex.com/<")), "text")
  expect_identical(
    sniff_format(charToRaw(paste0("<!doctype html>", lp_comment(5000L)))),
    "html"
  )
})

test_that("a sitemap behind <!DOCTYPE html> is read after a long prologue", {
  long <- lp_comment(5000L)
  subset <- '<!DOCTYPE html [<!ENTITY a "b">]>'
  sitemaps <- list(
    short = paste0("<!DOCTYPE html>", lp_urlset()),
    comment = paste0("<!DOCTYPE html>", long, lp_urlset()),
    subset = paste0(subset, lp_urlset()),
    both = paste0(subset, long, lp_urlset())
  )
  for (name in names(sitemaps)) {
    path <- op_file(sitemaps[[name]])
    expect_identical(read_sitemap(path)$loc, lp_locs, info = name)
    found <- validate_sitemap(path)$code
    expect_false("UNSUPPORTED_HTML_MASQUERADE" %in% found, info = name)
  }
  root <- function(prologue) {
    sniff_format(charToRaw(paste0(prologue, lp_index(lp_child))))
  }
  expect_identical(root(paste0("<!DOCTYPE html>", long)), "xml-sitemapindex")
  expect_identical(root(subset), "xml-sitemapindex")
})

test_that("a page with a long prologue is still a page", {
  long <- lp_comment(5000L)
  subset <- '<!DOCTYPE html [<!ENTITY a "b">]>'
  page <- "<html><body>x</body></html>"
  # Neither has a root that says so: a tag of its own, and none at all.
  for (rest in c(page, "<my-app/>", "404", "")) {
    for (prologue in c(paste0("<!DOCTYPE html>", long), subset)) {
      body <- charToRaw(paste0(prologue, rest))
      expect_identical(sniff_format(body), "html", info = rest)
    }
  }
})
