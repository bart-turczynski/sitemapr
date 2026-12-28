# An image, video or news entry without a field it needs, and an entry with two
# addresses, each get an error of their own (#78). SCHEMA_INVALID names neither
# the entry nor the field.

skip_on_cran()

er_doc <- function(...) {
  paste0(
    '<urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9" ',
    'xmlns:image="http://www.google.com/schemas/sitemap-image/1.1" ',
    'xmlns:video="http://www.google.com/schemas/sitemap-video/1.1" ',
    'xmlns:news="http://www.google.com/schemas/sitemap-news/0.9">',
    "<url><loc>https://example.com/ok</loc></url>",
    "<url><loc>https://example.com/a</loc>",
    ...,
    "</url></urlset>"
  )
}
er_tag <- function(tag, ...) sprintf("<%s>%s</%s>", tag, paste0(...), tag)
er_fields <- function(ns, fields) {
  paste(
    sprintf("<%s:%s>%s</%s:%s>", ns, names(fields), fields, ns, names(fields)),
    collapse = ""
  )
}
er_image <- function(...) er_tag("image:image", ...)
er_video_fields <- c(
  thumbnail_loc = "https://example.com/t.jpg",
  title = "Title",
  description = "Text",
  content_loc = "https://example.com/v.mp4"
)
er_video <- function(fields) er_tag("video:video", er_fields("video", fields))
er_news <- function(
  publication = c(name = "Name", language = "en"),
  rest = c(publication_date = "2024-01-01", title = "Title")
) {
  er_tag(
    "news:news",
    if (length(publication)) {
      er_tag("news:publication", er_fields("news", publication))
    },
    er_fields("news", rest)
  )
}

er_codes <- c(
  "PROTOCOL_IMAGE_FIELD_INVALID",
  "PROTOCOL_VIDEO_FIELD_INVALID",
  "PROTOCOL_NEWS_FIELD_INVALID",
  "PROTOCOL_LOC_MULTIPLE"
)

er_file <- function(xml, env = parent.frame()) {
  path <- withr::local_tempfile(fileext = ".xml", .local_envir = env)
  writeLines(xml, path)
  path
}

er_found <- function(x) {
  out <- validate_sitemaps(x)
  out <- out[out$code %in% er_codes, ]
  expect_true(all(out$severity == "error"))
  out
}

# One case: the entry content, and what each finding on it has to say.
expect_required <- function(content, kind, code, says) {
  path <- er_file(er_doc(content))
  out <- er_found(path)
  expect_identical(out$code, rep(code, length(says)))
  expect_identical(
    out$subject_ref,
    rep(paste0(path, "#entry:2:", kind, ":1"), length(says))
  )
  for (text in says) {
    expect_identical(sum(grepl(text, out$message, fixed = TRUE)), 1L)
  }
}

test_that("complete entries have no finding", {
  good <- er_doc(
    er_image("<image:loc>https://cdn.example.net/a.jpg</image:loc>"),
    er_video(er_video_fields),
    er_video(c(
      er_video_fields[1:3],
      player_loc = "https://example.com/player"
    )),
    er_news()
  )
  expect_identical(nrow(validate_sitemap(er_file(good))), 0L)
})

test_that("text in CDATA or next to a comment counts as present", {
  fields <- er_video_fields
  fields[["title"]] <- "\n <![CDATA[Title]]>\n"
  fields[["description"]] <- "<!-- x -->Text"
  good <- er_doc(
    er_image(
      "<image:loc><!-- x --> https://example.com/a.jpg </image:loc>"
    ),
    er_video(fields)
  )
  expect_identical(nrow(er_found(er_file(good))), 0L)
})

test_that("an image without a usable address is an error", {
  cases <- list(
    c("", "missing <image:loc>"),
    c("<image:loc/>", "missing <image:loc>"),
    c("<image:loc> \n </image:loc>", "missing <image:loc>"),
    c("<image:title>x</image:title>", "missing <image:loc>"),
    c("<image:loc>/a.jpg</image:loc>", "'/a.jpg' is not an absolute"),
    c("<image:loc>//e.com/a.jpg</image:loc>", "is not an absolute"),
    c("<image:loc>data:image/png,x</image:loc>", "is not an absolute"),
    c("<image:loc>https:///</image:loc>", "no valid host and port"),
    c("<image:loc>https://e.com:99999/a</image:loc>", "no valid host and port")
  )
  for (case in cases) {
    expect_required(
      er_image(case[[1L]]),
      "image",
      "PROTOCOL_IMAGE_FIELD_INVALID",
      case[[2L]]
    )
  }
})

test_that("each unusable image has its own finding", {
  path <- er_file(er_doc(
    er_image("<image:loc>https://example.com/a.jpg</image:loc>"),
    er_image("<image:loc>a.jpg</image:loc>"),
    er_image("<image:loc>https://localhost/a.jpg</image:loc>"),
    er_image("<image:loc/>")
  ))
  expect_identical(
    er_found(path)$subject_ref,
    paste0(path, c("#entry:2:image:2", "#entry:2:image:4"))
  )
})

test_that("each required video field that is missing or blank is an error", {
  code <- "PROTOCOL_VIDEO_FIELD_INVALID"
  for (field in names(er_video_fields)) {
    says <- if (field == "content_loc") {
      "neither <video:player_loc> nor <video:content_loc>"
    } else {
      sprintf("missing <video:%s>", field)
    }
    without <- er_video_fields[names(er_video_fields) != field]
    expect_required(er_video(without), "video", code, says)
    blank <- er_video_fields
    blank[[field]] <- " "
    expect_required(er_video(blank), "video", code, says)
  }
  expect_required(
    er_video(er_video_fields["content_loc"]),
    "video",
    code,
    sprintf("missing <video:%s>", names(er_video_fields)[1:3])
  )
})

test_that("each required news field that is missing or blank is an error", {
  code <- "PROTOCOL_NEWS_FIELD_INVALID"
  publication <- c(name = "Name", language = "en")
  rest <- c(publication_date = "2024-01-01", title = "Title")
  blank <- function(x, field) replace(x, field, "")
  for (field in names(publication)) {
    says <- sprintf("missing <news:%s>", field)
    kept <- publication[names(publication) != field]
    expect_required(er_news(kept), "news", code, says)
    expect_required(er_news(blank(publication, field)), "news", code, says)
  }
  for (field in names(rest)) {
    says <- sprintf("missing <news:%s>", field)
    kept <- rest[names(rest) != field]
    expect_required(er_news(rest = kept), "news", code, says)
    expect_required(er_news(rest = blank(rest, field)), "news", code, says)
  }
  expect_required(er_news(NULL), "news", code, "missing <news:publication>")
})

test_that("index children and archive members get the same findings", {
  bad <- er_doc(
    er_image("<image:loc>a.jpg</image:loc>"),
    er_video(er_video_fields[-1L]),
    er_news(NULL),
    "<loc>https://example.com/second</loc>"
  )
  alone <- er_found(er_file(bad))
  expect_setequal(alone$code, er_codes)

  root <- "https://example.com/index.xml"
  child <- "https://example.com/child.xml"
  bodies <- list()
  bodies[[root]] <- index_xml(child)
  bodies[[child]] <- bad
  local_index_server(bodies)
  listed <- er_found(root)
  expect_identical(listed$message, alone$message)
  expect_true(all(startsWith(listed$subject_ref, paste0(child, "#entry:2"))))
  streamed <- audit_findings(audit_sitemap(root, collect = FALSE))
  expect_identical(
    streamed$message[streamed$code %in% er_codes],
    alone$message
  )

  dir <- withr::local_tempdir()
  path <- withr::local_tempfile(fileext = ".tar.gz")
  withr::with_dir(dir, {
    writeLines(bad, "a.xml")
    utils::tar(path, "a.xml", compression = "gzip", tar = "internal")
  })
  packed <- er_found(path)
  expect_setequal(packed$message, alone$message)
})

test_that("a second address in an entry is reported where it is lost", {
  path <- er_file(er_doc("<loc>https://example.com/b</loc>"))
  rows <- read_sitemap(path)
  expect_identical(
    rows$loc,
    c("https://example.com/ok", "https://example.com/a")
  )
  message <- paste(
    "Entry 2 has more than one <loc>; only the first is read,",
    "not 'https://example.com/b'."
  )
  expect_identical(sitemap_problems(rows)$message, message)
  out <- er_found(path)
  expect_identical(out$code, "PROTOCOL_LOC_MULTIPLE")
  expect_identical(out$subject_ref, paste0(path, "#entry:2"))
  expect_identical(out$message, message)
  expect_identical(out$evidence[[1L]]$excerpt, "https://example.com/b")
})

test_that("a repeated or blank second loc loses no address", {
  same <- c("https://example.com/a", "HTTPS://Example.com:443/a", " ", "")
  for (loc in er_tag("loc", same)) {
    path <- er_file(er_doc(loc))
    expect_identical(nrow(er_found(path)), 0L)
    expect_identical(nrow(sitemap_problems(read_sitemap(path))), 0L)
  }
})

test_that("two addresses that cannot be compared are two addresses", {
  other <- c("https://example.com/A", "/a", "https://u:p@example.com/a")
  for (loc in other) {
    expect_identical(nrow(er_found(er_file(er_doc(er_tag("loc", loc))))), 1L)
  }
})

test_that("comparing two addresses stays quick on hostile ones", {
  start <- "https://example.com/"
  pairs <- function(end) {
    list(
      a = rep(paste0(start, end, "a"), each = 200L),
      b = rep(paste0(start, end, "b"), each = 200L)
    )
  }
  same <- function(x) same_loc(x$a, x$b)
  # Long ones, which are read once and never parsed.
  long <- function(n) pairs(c(strrep(" ", n), strrep("../", n %/% 2)))
  expect_false(any(expect_linear_time(same, long, 1e5)))
  # Short ones, which the parser is slow on, take no longer than as many plain
  # addresses of that length, give or take a pause of R's own.
  short <- pairs(c(
    strrep(" ", 490L),
    strrep("../", 160L),
    strrep("%2e%2E/", 70L),
    strrep("\u00e9", 480L),
    strrep("@", 480L)
  ))
  usual <- cpu_time(same(pairs(paste0(strrep("p", 480L), 1:5))))
  spent <- cpu_time(expect_false(any(same(short))))
  expect_lt(spent, max(2 * usual, 1))
  host <- c("https://example.com/", "https://EXAMPLE.com/")
  known <- paste0(host, ".well-known/x")
  expect_true(same_loc(known[1L], known[2L]))
})

test_that("a field is read whole, whatever nodes its text is in", {
  text <- c(
    "https://example.com/<![CDATA[i]]>.jpg",
    "https://example.com/<!-- c -->i.jpg",
    "<?p i?>https://example.com/i.jpg",
    "https://example.com/&i;.jpg"
  )
  dtd <- '<!DOCTYPE urlset [<!ENTITY i "i"><!ENTITY n "60"><!ENTITY o "o">]>'
  for (loc in text) {
    xml <- paste0(dtd, er_doc(er_image(er_tag("image:loc", loc))))
    expect_identical(nrow(er_found(er_file(xml))), 0L, info = loc)
  }
  # An entity's own value can have several nodes, or none.
  value <- "<!-- c -->a<![CDATA[b]]>"
  dtd <- '<!DOCTYPE urlset [<!ENTITY i "%s"><!ENTITY e "">]>'
  dtd <- sprintf(dtd, value)
  loc <- er_tag("image:loc", "https://example.com/&i;.jpg")
  images <- er_doc(er_image(loc), er_image(er_tag("image:loc", "&e;")))
  images <- er_found(er_file(paste0(dtd, images)))
  expect_match(images$subject_ref, "image:2$")
  dtd <- '<!DOCTYPE urlset [<!ENTITY n "60"><!ENTITY o "o">]>'
  video <- er_video(c(er_video_fields, duration = "&n;"))
  expect_identical(nrow(er_found(er_file(paste0(dtd, er_doc(video))))), 0L)
  expect_required(
    er_image(er_tag("image:loc", "/<![CDATA[a]]><!-- c -->b")),
    "image",
    "PROTOCOL_IMAGE_FIELD_INVALID",
    "'/ab' is not an absolute"
  )
  for (loc in c("<!-- c -->", "<?p i?>", "<![CDATA[ ]]>")) {
    path <- er_file(er_doc(er_image(er_tag("image:loc", loc))))
    expect_identical(er_found(path)$code, er_codes[1L], info = loc)
  }
})

test_that("a blank first loc is a missing one, whatever follows", {
  xml <- paste0(
    '<urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">',
    "<url><loc/><loc>https://example.com/a</loc></url>",
    '<url xmlns=""><loc>https://example.com/b</loc></url>',
    "<url><loc>https://example.com/c</loc><loc>https://example.com/d</loc>",
    "<loc>https://example.com/e</loc></url></urlset>"
  )
  path <- er_file(xml)
  out <- validate_sitemap(path)
  out <- out[startsWith(out$code, "PROTOCOL_LOC"), ]
  expect_identical(
    sort(out$code),
    c(rep("PROTOCOL_LOC_MISSING", 2L), "PROTOCOL_LOC_MULTIPLE")
  )
  lost <- out[out$code == "PROTOCOL_LOC_MULTIPLE", ]
  expect_identical(lost$subject_ref, paste0(path, "#entry:2"))
  expect_match(lost$message, "https://example.com/d", fixed = TRUE)
})

test_that("a sitemap index with two addresses in an entry reports it", {
  entry <- function(...) {
    paste0("<sitemap>", paste0("<loc>", c(...), "</loc>", collapse = ""))
  }
  index <- function(...) {
    paste0(
      '<sitemapindex xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">',
      paste0(c(...), "</sitemap>", collapse = ""),
      "</sitemapindex>"
    )
  }
  root <- "https://example.com/index.xml"
  nested <- "https://example.com/nested.xml"
  a <- "https://example.com/a.xml"
  lost <- "https://example.com/lost.xml"
  bodies <- list()
  bodies[[root]] <- index(entry(nested))
  bodies[[nested]] <- index(entry(a, lost))
  bodies[[a]] <- urlset_xml("https://example.com/page")
  local_index_server(bodies)
  out <- er_found(root)
  expect_identical(out$code, "PROTOCOL_LOC_MULTIPLE")
  expect_identical(
    out$subject_ref,
    index_child_subject_ref(nested, 1L, a)
  )
  # Read as an index of its own, the finding is the same one.
  expect_identical(er_found(nested)$message, out$message)
  both <- er_found(c(root, nested))
  expect_identical(both$subject_ref, out$subject_ref)
  expect_match(
    sitemap_problems(read_sitemap(root))$message,
    lost,
    fixed = TRUE,
    all = FALSE
  )
})
