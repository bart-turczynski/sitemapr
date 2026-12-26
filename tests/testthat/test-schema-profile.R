# The wrapper for a sitemap with extensions, and where the schema files are
# loaded from (R/schema-profile.R).

core_ns <- "http://www.sitemaps.org/schemas/sitemap/0.9"
image_ns <- "http://www.google.com/schemas/sitemap-image/1.1"
news_ns <- "http://www.google.com/schemas/sitemap-news/0.9"

# A sitemap with one image, whose tag is `tag`.
image_sitemap <- function(tag = "loc") {
  xml2::read_xml(sprintf(
    paste0(
      "<urlset xmlns=\"%s\" xmlns:image=\"%s\">",
      "<url><loc>https://a.test/a</loc><image:image>",
      "<image:%s>https://a.test/i.jpg</image:%s></image:image></url></urlset>"
    ),
    core_ns,
    image_ns,
    tag,
    tag
  ))
}

# The bundled schemas, copied to a new folder of this name.
schemas_in <- function(name, env = parent.frame()) {
  dir <- file.path(withr::local_tempdir(.local_envir = env), name)
  dir.create(dir)
  file.copy(list.files(schema_dir(), full.names = TRUE), dir)
  dir
}

test_that("the wrapper imports every namespace by the name of its file", {
  imports <- c("sitemap.xsd", "sitemap-image.xsd")
  names(imports) <- c(core_ns, image_ns)
  nodes <- xml2::xml_children(xml2::read_xml(schema_wrapper_xsd(imports)))
  expect_identical(xml2::xml_name(nodes), c("import", "import"))
  expect_identical(xml2::xml_attr(nodes, "namespace"), names(imports))
  expect_identical(xml2::xml_attr(nodes, "schemaLocation"), unname(imports))
})

test_that("the folder of the library makes no difference (#157)", {
  names <- c("plain", "Program Files", "a%20b", "a#b", "50% & more")
  if (l10n_info()[["UTF-8"]]) {
    names <- c(names, "J\u00f6rg", "\u65e5\u672c")
  }
  expected <- validate_schema(image_sitemap("nope"), "https://a.test/s.xml")
  expect_match(expected$message, "Element <nope> in the image namespace")
  for (name in names) {
    dir <- schemas_in(name)
    expect_identical(
      nrow(validate_schema(image_sitemap(), schemas_dir = dir)),
      0L,
      info = name
    )
    expect_identical(
      validate_schema(image_sitemap("nope"), "https://a.test/s.xml", dir),
      expected,
      info = name
    )
  }
})

test_that("the working directory is the same after a schema check", {
  before <- getwd()
  validate_schema(image_sitemap())
  expect_identical(getwd(), before)
  expect_error(in_folder(tempdir(), stop("no")), "no")
  expect_identical(getwd(), before)
})

test_that("a schema check works from a folder that was deleted", {
  skip_on_os("windows") # The folder in use cannot be deleted there.
  gone <- withr::local_tempdir()
  withr::local_dir(gone)
  unlink(gone, recursive = TRUE)
  expect_identical(nrow(validate_schema(image_sitemap())), 0L)
})

test_that("schema files that can't be loaded are no fault of the sitemap", {
  for (file in c("sitemap.xsd", "sitemap-image.xsd")) {
    dir <- schemas_in("broken")
    unlink(file.path(dir, file))
    expect_error(
      validate_schema(image_sitemap(), schemas_dir = dir),
      "schema files in .* could not be loaded"
    )
  }
  # A file that is there but damaged.
  writeLines("<xs:schema", file.path(dir, "sitemap-image.xsd"))
  expect_no_warning(
    expect_error(
      validate_schema(image_sitemap(), schemas_dir = dir),
      "could not be loaded"
    )
  )
})

test_that("a call reports unloadable schema files as an internal error", {
  dir <- schemas_in("broken")
  unlink(file.path(dir, "sitemap-image.xsd"))
  local_mocked_bindings(schema_dir = function() dir)
  file <- withr::local_tempfile(fileext = ".xml")
  xml2::write_xml(image_sitemap(), file)
  cnd <- expect_error(
    validate_sitemap(file, offline = TRUE),
    class = "sitemapr_internal_error"
  )
  expect_match(conditionMessage(cnd$parent), "could not be loaded")
})

test_that("a wrapper with several extensions validates a document", {
  doc <- xml2::read_xml(paste0(
    "<urlset xmlns=\"",
    core_ns,
    "\" xmlns:image=\"",
    image_ns,
    "\" xmlns:news=\"",
    news_ns,
    "\"><url><loc>https://a.test/a</loc>",
    "<image:image><image:loc>https://a.test/i.jpg</image:loc></image:image>",
    "<news:news><news:publication>",
    "<news:name>Example</news:name><news:language>en</news:language>",
    "</news:publication>",
    "<news:publication_date>2026-07-04</news:publication_date>",
    "<news:title>Headline</news:title></news:news></url></urlset>"
  ))
  profile <- schema_resolve_profile("urlset", c(core_ns, image_ns, news_ns))
  expect_identical(profile$kind, "runtime")
  expect_null(schema_errors(doc, profile, schema_dir()))
})
