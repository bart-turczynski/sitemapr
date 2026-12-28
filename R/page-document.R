# The page as the canonical, hreflang and noindex checks read it (Layer E,
# Contract B): one way to parse the body, to find its elements and to resolve an
# address on it. Internal only.

# The media type of a response, lowercased; NA without a Content-Type.
page_media_type <- function(headers) {
  value <- page_header_values(headers, "Content-Type")
  type <- vapply(value, fetch_media_type, "", USE.NAMES = FALSE)
  c(ascii_lower(type[!is.na(type)]), NA_character_)[[1L]]
}

# Does the terminal response declare an HTML content type? Only an HTML body can
# be `absent` of an on-page canonical (a non-HTML file legitimately has none ->
# not_applicable, no MISSING). A missing/blank Content-Type is treated as HTML
# (the fetch reached a usable body and we parse it as markup).
page_content_is_html <- function(art) {
  type <- page_media_type(art$terminal_headers)
  is.na(type) || grepl("html", type, fixed = TRUE)
}

# The parsed body, or NULL for one without elements: an empty one, one that
# does not parse, and plain text or JSON, which can show HTML but has none.
page_document <- function(body, headers = list()) {
  type <- page_media_type(headers)
  if (length(body) == 0L || !(is.na(type) || grepl("html|xml", type))) {
    return(NULL)
  }
  encoding <- page_encoding(body, headers)
  doc <- catch_error(
    # libxml2 can refuse a name that it does not know.
    suppressWarnings(xml2::read_html(body, encoding = encoding)),
    function(e) NULL
  )
  # Nor can it use each one that the page itself names.
  if (is.null(doc)) {
    doc <- catch_error(
      suppressWarnings(xml2::read_html(body, encoding = "UTF-8")),
      function(e) NULL
    )
  }
  doc
}

# The encoding to read `body` in, by HTML's order: a byte-order mark, the
# charset of the Content-Type, a <meta> near the start. "" leaves it to libxml2,
# which reads the last. Without any, bytes that are valid UTF-8 are UTF-8, which
# not every libxml2 takes them for.
page_encoding <- function(body, headers = list()) {
  marked <- bom_encoding_of(body)
  if (!is.na(marked)) {
    return(marked)
  }
  value <- page_header_values(headers, "Content-Type")
  charset <- page_header_charset(value)
  if (!is.na(charset)) {
    return(page_charset(charset))
  }
  start <- page_ascii(body[seq_len(min(length(body), 1024L))])
  if (grepl("(?i)<meta[^>]+charset\\s*=", start, perl = TRUE)) {
    return("")
  }
  # The size limit can cut the last character.
  last <- max(which(body < as.raw(0x80)), 0L)
  text <- body[seq_len(last)]
  valid <- !any(text == as.raw(0L)) && validUTF8(rawToChar(text))
  if (valid) "UTF-8" else ""
}

# The first charset that the values of a Content-Type name, or NA for none and
# for one that nobody knows.
page_header_charset <- function(value) {
  params <- unlist(
    lapply(sub("^[^;]*", "", value), page_link_params),
    recursive = FALSE
  )
  name <- vapply(params, `[[`, "", "name")
  charset <- vapply(params, `[[`, "", "value")[name == "charset"]
  charset <- gsub("^[\\s\"']+|[\\s\"',].*$", "", charset, perl = TRUE)
  charset <- c(charset[nzchar(charset)], NA_character_)[[1L]]
  known <- catch_error(iconv("a", charset, "UTF-8"), function(e) NA_character_)
  if (is.na(known)) NA_character_ else charset
}

# The encoding that a page means by `name`: a browser reads one that says
# Latin-1 or ASCII as windows-1252, which has more characters (WHATWG Encoding,
# "Names and labels").
page_charset <- function(name) {
  latin <- paste0(
    "^(ansi_x3\\.4-1968|(us-)?ascii|cp819|(x-)?cp1252|ibm819|iso-ir-100|",
    "iso[-_]?8859-?1|iso_8859-1:1987|l1|latin1|csisolatin1|windows-1252)$"
  )
  if (grepl(latin, ascii_lower(name))) "windows-1252" else name
}

# The ASCII text in `bytes`, with a space for each other byte.
page_ascii <- function(bytes) {
  bytes[bytes == as.raw(0L) | bytes >= as.raw(0x80)] <- as.raw(0x20)
  rawToChar(bytes)
}

# The elements of `doc` that `xpath` finds, without those in an element whose
# content is text or, for <template>, no part of the page (HTML, "Parsing HTML
# documents"). An older libxml2 makes elements of that text.
page_elements <- function(doc, xpath) {
  inert <- c(
    "textarea",
    "template",
    "title",
    "xmp",
    "iframe",
    "noembed",
    "noframes"
  )
  inside <- paste0("ancestor::", inert, collapse = " or ")
  xml2::xml_find_all(doc, sprintf("%s[not(%s)]", xpath, inside))
}

# What the relative addresses in the page are resolved against: the first <base
# href>, itself resolved against the response's address, or else that address. A
# base with `data:` or `javascript:` counts for nothing (HTML, "Set the frozen
# base URL").
page_base <- function(doc, final_url) {
  href <- xml2::xml_attr(page_elements(doc, "//base[@href]"), "href")
  base <- if (length(href) > 0L) page_resolve(href[[1L]], final_url) else NA
  if (is.na(base) || grepl("^(data|javascript):", base)) final_url else base
}

# An address of the page as a browser reads it (WHATWG URL): a letter outside
# ASCII, a space or a `|` is escaped. NA for an empty one, and for one that
# cannot be read.
page_resolve <- function(raw, base) {
  raw <- trim_space(as.character(raw))
  if (length(raw) == 0L || is.na(raw) || !nzchar(raw)) {
    return(NA_character_)
  }
  out <- catch_error(
    rurl::resolve_url(
      raw,
      base,
      url_standard = "whatwg",
      output = "serialized"
    ),
    function(e) NA_character_
  )
  if (length(out) != 1L || is.na(out) || !nzchar(out)) {
    return(NA_character_)
  }
  url_serialized_keep_malformed(out, raw, base)
}

# Addresses of a page as a finding shows them: without a login (#172). Only for
# that: two addresses are compared as they are.
page_shown <- function(addresses) {
  login <- !is.na(addresses) & !grepl("^mailto:", ascii_lower(addresses))
  addresses[login] <- vapply(addresses[login], refused_source_ref, "")
  unname(addresses)
}

# One address `raw`, as the page writes it. Where `resolved` can be read, that
# says whether there is a login: "me@2.0/x" is a path.
page_shown_raw <- function(raw, resolved) {
  if (is.na(resolved) || page_shown(resolved) != resolved) {
    return(page_shown(raw))
  }
  raw
}

# Has the page an address there that cannot be read? An empty one is none.
page_unreadable <- function(raw, resolved) {
  is.na(resolved) & !is.na(raw) & nzchar(trim_space(as.character(raw)))
}

# The key that two resolved addresses are compared by (ADR-005): build_loc_key()
# or, for one without a host such as `mailto:`, its text.
page_address_key <- function(resolved) {
  parsed <- parse_url_adapter(resolved)
  ifelse(is.na(parsed$host), resolved, build_loc_key(parsed))
}
