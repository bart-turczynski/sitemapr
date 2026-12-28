# A sitemap that uses entities is read and checked like the same one with each
# entity written out (#96). An entity that refers to another one used to stop
# the read with a C stack error.

skip_on_cran()

en_dtd <- function(...) {
  value <- c(...)
  paste0(
    "<!DOCTYPE urlset [",
    paste0("<!ENTITY ", names(value), " '", value, "'>", collapse = ""),
    "]>"
  )
}
en_doc <- function(...) {
  paste0(
    '<urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9" ',
    'xmlns:image="http://www.google.com/schemas/sitemap-image/1.1" ',
    'xmlns:video="http://www.google.com/schemas/sitemap-video/1.1" ',
    'xmlns:news="http://www.google.com/schemas/sitemap-news/0.9" ',
    'xmlns:xhtml="http://www.w3.org/1999/xhtml">',
    "<url><loc>https://example.com/</loc>",
    ...,
    "</url></urlset>"
  )
}
en_file <- function(..., env = parent.frame()) {
  path <- withr::local_tempfile(fileext = ".xml", .local_envir = env)
  writeLines(paste0(...), path)
  path
}
en_rows <- function(path) {
  rows <- read_sitemap(path)
  unclass(rows)[c("loc", "images", "video", "news", "alternates")]
}
# Every finding but the one that says the XSD check cannot read entities.
en_found <- function(path, x = path) {
  out <- validate_sitemaps(x)
  out <- out[out$layer != "schema" & startsWith(out$subject_ref, path), ]
  data.frame(
    code = out$code,
    ref = substring(out$subject_ref, nchar(path) + 1L),
    message = gsub(path, "", out$message, fixed = TRUE)
  )
}
# `body` with entities, and `plain` with the same ones written out, give the
# same rows and findings, alone and in a batch.
expect_written_out <- function(dtd, body, plain) {
  used <- en_file(dtd, en_doc(body))
  spelled <- en_file(en_doc(plain))
  good <- en_file(en_doc())
  testthat::expect_identical(en_rows(used), en_rows(spelled))
  found <- en_found(spelled)
  testthat::expect_identical(en_found(used), found)
  testthat::expect_identical(en_found(used, c(used, good)), found)
}

test_that("an entity that refers to another reads as if written out", {
  dtd <- en_dtd(a = "x", b = "&a;y", c = "&b;&a;", later = "&c;")
  image <- "<image:image><image:loc>https://example.com/%s</image:loc>"
  image <- paste0(image, "</image:image>")
  video <- paste0(
    "<video:video><video:title>%s</video:title>",
    "<video:tag>t</video:tag></video:video>"
  )
  news <- paste0(
    "<news:news><news:publication><news:name>%s</news:name>",
    "<news:language>en</news:language></news:publication></news:news>"
  )
  link <- paste0(
    '<xhtml:link rel="alternate" hreflang="en" ',
    'href="https://example.com/%s">%1$s</xhtml:link>'
  )
  for (body in c(image, video, news, link)) {
    expect_written_out(dtd, sprintf(body, "u&c;v&b;"), sprintf(body, "uxyxvxy"))
    expect_written_out(dtd, sprintf(body, "&a;"), sprintf(body, "x"))
  }
})

test_that("an entity can hold elements, other nodes or nothing", {
  loc <- "<image:loc>https://example.com/i</image:loc>"
  title <- '<image:title class="k">t</image:title>'
  dtd <- en_dtd(
    t = "t",
    none = "",
    title = '<image:title class="k">&t;</image:title>',
    both = paste0(" ", loc, " &title; "),
    mixed = "a<![CDATA[b]]><!-- c -->&t;<?p i?>"
  )
  image <- function(...) paste0("<image:image>", ..., "</image:image>")
  # The parser warns that a prefix inside an entity is not declared.
  same <- function(used, plain) {
    suppressWarnings(
      expect_written_out(dtd, used, plain),
      classes = "simpleWarning"
    )
  }
  same(image("&both;"), image(loc, title))
  same(image("\n  &none;", loc, "\n  &title;\n"), image(loc, title))
  same(image("&title;"), image(title))
  same(image("<image:loc>&none;</image:loc>"), image("<image:loc/>"))
  same(
    image("<image:loc>&mixed;&t;</image:loc>"),
    image("<image:loc>a<![CDATA[b]]><!-- c -->t<?p i?>t</image:loc>")
  )
})

test_that("a parameter entity or a second declaration changes nothing", {
  dtd <- paste0(
    '<!DOCTYPE urlset [<!ENTITY % a "p"><!ENTITY a "x">',
    '<!ENTITY a "z"><!ENTITY b "&a;">]>'
  )
  image <- "<image:image><image:loc>/%s</image:loc></image:image>"
  expect_written_out(dtd, sprintf(image, "&b;"), sprintf(image, "x"))
})

test_that("an external entity is still not read", {
  secret <- withr::local_tempfile()
  writeLines("secret", secret)
  # "file:///C:/..." on Windows, or the address is none and the test empty.
  path <- sub("^/?", "/", normalizePath(secret, winslash = "/"))
  dtd <- sprintf(
    '<!DOCTYPE urlset [<!ENTITY s SYSTEM "file://%s"><!ENTITY b "&s;">]>',
    path
  )
  image <- "<image:image><image:loc>/i%s</image:loc></image:image>"
  expect_written_out(dtd, sprintf(image, "&b;&s;"), sprintf(image, ""))
})

test_that("a document that uses no entity gives the lists of as_list()", {
  body <- paste0(
    '<image:image dim="1" id="2"><!-- c --><image:loc>a<![CDATA[b]]>',
    "</image:loc> <image:title> </image:title><image:x/></image:image>"
  )
  expect_written_out(en_dtd(a = "x"), body, body)
})

# Each entity refers ten times to the one before it.
en_laughs <- function(depth) {
  value <- c("lolololo", strrep(sprintf("&e%d;", seq_len(depth) - 1L), 10L))
  en_dtd(stats::setNames(value, sprintf("e%d", 0:depth)))
}

test_that("entities that multiply are refused, not expanded", {
  # 8 GB of text in under 1 kB.
  body <- "<image:image><image:loc>/&e9;</image:loc></image:image>"
  bomb <- en_file(en_laughs(9L), en_doc(body))
  good <- en_file(en_doc(sub(
    "/&e9;",
    "https://example.com/i",
    body,
    fixed = TRUE
  )))
  # Only a stop: to expand it all takes far longer, and all the memory.
  spent <- cpu_time({
    expect_error(read_sitemap(bomb), class = "sitemapr_xml_parse_error")
    out <- validate_sitemaps(c(bomb, good))
  })
  expect_lt(spent, 20)
  expect_true("UNSUPPORTED_FORMAT" %in% out$code[out$subject_ref == bomb])
  evidence <- findings_evidence(out)
  image <- evidence[evidence$stage == "images", ]
  expect_identical(
    image$state[match(c(bomb, good), image$source)],
    c(
      "missed",
      "checked"
    )
  )
})

test_that("entities within the parser's limit are read whole", {
  # The limit differs between versions of libxml2; each reads this much.
  dtd <- en_dtd(e0 = "lolololo", e1 = strrep("&e0;", 100L))
  body <- "<image:image><image:loc>/&e1;</image:loc></image:image>"
  rows <- en_rows(en_file(dtd, en_doc(body)))
  text <- unlist(rows$images[[1L]])
  expect_identical(unname(text), paste0("/", strrep("lolololo", 100L)))
})

test_that("many declarations take time in proportion", {
  # Each reference once led through all the declarations after it: minutes.
  make <- function(n, env = parent.frame()) {
    at <- seq_len(n)
    value <- stats::setNames(sprintf("x%d", at), sprintf("a%d", at))
    image <- "<image:image><image:loc>/&a%d;</image:loc></image:image>"
    body <- paste(sprintf(image, at), collapse = "")
    en_file(en_dtd(value), en_doc(body), env = env)
  }
  rows <- expect_linear_time(en_rows, make, 4000L)
  expect_identical(unname(unlist(rows$images)), sprintf("/x%d", 1:4000))
})

test_that("one field can use every entity in linear time", {
  make <- function(n, env = parent.frame()) {
    name <- sprintf("a%d", seq_len(n))
    loc <- paste0("/", paste0("&", name, ";", collapse = ""))
    image <- "<image:image><image:loc>%s</image:loc></image:image>"
    value <- stats::setNames(rep("x", n), name)
    en_file(en_dtd(value), en_doc(sprintf(image, loc)), env = env)
  }
  rows <- expect_linear_time(en_rows, make, 40000L)
  text <- unlist(rows$images[[1L]])
  expect_identical(unname(text), paste0("/", strrep("x", 40000L)))
})

test_that("finding an entity takes the same time however many there are", {
  name <- function(n) sprintf("a%d", seq_len(n))
  find <- function(declared) {
    vapply(declared, entity_index(declared), 0L, USE.NAMES = FALSE)
  }
  expect_identical(expect_linear_time(find, name, 40000L), 1:40000)
})

test_that("an entity may have any name", {
  image <- "<image:image><image:loc>/%s</image:loc></image:image>"
  # R takes no variable name over 10,000 bytes.
  for (name in c(strrep("n", 10001L), "names", "T", "parent.frame")) {
    dtd <- en_dtd(stats::setNames("x", name))
    used <- sprintf(image, sprintf("&%s;&%s;", name, name))
    expect_written_out(dtd, used, sprintf(image, "xx"))
  }
})

test_that("an entity that is not declared has no text", {
  # Not an error, as the DTD that is not read could declare it.
  image <- "<image:image><image:loc>/i%s</image:loc></image:image>"
  dtds <- c(
    "<!DOCTYPE urlset SYSTEM 'a.dtd'>",
    "<!DOCTYPE urlset SYSTEM 'a.dtd' [<!ENTITY a 'x'>]>"
  )
  for (dtd in dtds) {
    suppressWarnings(
      expect_written_out(dtd, sprintf(image, "&zz;"), sprintf(image, ""))
    )
  }
})
