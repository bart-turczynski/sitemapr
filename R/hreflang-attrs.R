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
