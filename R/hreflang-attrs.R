# Read the `rel`/`hreflang`/`href` attributes off one `xml2::as_list()`
# `<xhtml:link>` element (an empty list carrying those values as R attributes).
# `exact = TRUE` guards against R's partial attribute-name matching. Each field
# is the raw character value or `NULL` when the attribute is absent.
hreflang_link_attrs <- function(link) {
  list(
    rel = attr(link, "rel", exact = TRUE),
    hreflang = attr(link, "hreflang", exact = TRUE),
    href = attr(link, "href", exact = TRUE)
  )
}

# Every `<xhtml:link>` of an `alternates` list-column, as parallel vectors in
# document order: its `entry` (row) and its position `link` in that entry, both
# from 1, and its raw `rel`, `hreflang` and `href`, NA for an absent attribute.
hreflang_link_table <- function(alternates) {
  sizes <- lengths(alternates)
  links <- do.call(c, unname(as.list(alternates[sizes > 0L])))
  attrs <- lapply(links, hreflang_link_attrs)
  list(
    entry = rep(seq_along(sizes), sizes),
    link = sequence(sizes),
    rel = hreflang_attr_column(attrs, "rel"),
    hreflang = hreflang_attr_column(attrs, "hreflang"),
    href = hreflang_attr_column(attrs, "href")
  )
}

hreflang_attr_column <- function(attrs, name) {
  vapply(
    attrs,
    function(a) {
      if (is.null(a[[name]])) NA_character_ else as.character(a[[name]])
    },
    character(1L)
  )
}
