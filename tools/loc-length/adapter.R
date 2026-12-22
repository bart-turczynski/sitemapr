# Run from the checkout root. Read only the id and XML for each case.
pkg <- pkgload::load_all(".", helpers = FALSE, quiet = TRUE)$env
inputs <- jsonlite::fromJSON(file("stdin"), simplifyVector = FALSE)

observe <- function(input) {
  doc <- pkg$read_sitemap_xml(charToRaw(input$xml))
  schema <- pkg$validate_schema(doc, schemas_dir = "inst/schemas")
  rows <- pkg$parse_urlset(xml2::xml_root(doc), NA_character_)
  stopifnot(nrow(rows) == 1L, !is.na(rows$loc), nzchar(rows$loc))
  protocol <- pkg$validate_loc_urls(rows, NA_character_, NA_character_)
  fields <- c("code", "severity")
  list(
    id = input$id,
    schema = schema[fields],
    protocol = protocol[fields]
  )
}

cat(jsonlite::toJSON(lapply(inputs, observe), auto_unbox = TRUE), "\n")
