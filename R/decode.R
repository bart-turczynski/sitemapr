# One decoder for every kind of source (#66; architecture.md §3).
#
# Every route that has a source's bytes asks here what the file is: a file on
# disk, a fetched document, a child of a sitemap index, a member of an archive.
# The answer is always data. A file that cannot be read comes back with the
# reason, and each caller decides what that means: read_sitemap() raises
# (parse_dispatch()), validation makes a finding, and index expansion records an
# outcome. Two things raise here, at once: a file that inflates past the
# ceiling, and an XML attribute whose name R cannot hold.
#
# Two steps:
#   open_document()  inflates a gzip stream and sniffs what is in it. That is
#                    all probe_url() needs (ADR-007 §2). Whether it is a tar,
#                    which only a local file may be, shows here too
#                    (is_local_archive()), without a second inflation.
#   decode_opened()  parses what was opened, once.
#
# A decoded document is a list, made of what each step learned:
#   outer    what the bytes sniff as, "gzip" for a compressed file
#   gzip     whether they were compressed
#   stored   their length in bytes
#   format   what the document sniffs as, inflated (NA if it did not inflate)
#   bytes    the document, inflated (NULL if it did not inflate)
#   size     its length in bytes (NA if it did not inflate)
#   kind     "urlset", "sitemapindex", "text" or "feed"
#   failure  why it is not one, from decode_failures; NULL if it is
#   cause    the condition of the parser that failed, where one did
#   root     the name of the root element of an XML document
#   doc      its tree
#   warnings what the XML parser warned of, see replay_xml_warnings()
#   rows, children, missing_locs, problems, variant, lines
#            what the parser of its kind returns

# Why a file cannot be read as a sitemap. Index expansion uses the same words
# for its outcomes (index_outcome_kinds, R/index-outcomes.R).
decode_failures <- c(
  "malformed-gzip", # the gzip stream is corrupt or cut
  "not-well-formed", # the sniffer took it for XML, and it does not parse
  "undecodable-text", # text that is not UTF-8 at all
  "unsupported-root", # XML with another root element
  "unsupported-feed", # a feed in a dialect this package does not read
  "html-page",
  "other-format" # empty, binary, a tar, or a gzip stream in another
)

# The sniffed formats that go to the XML sitemap parser.
xml_sitemap_formats <- c("xml-urlset", "xml-sitemapindex", "xml")

decode_failed <- function(opened, failure, cause = NULL) {
  stopifnot(failure %in% decode_failures)
  opened$failure <- failure
  opened$cause <- cause
  opened
}

# ---- first step: inflate and sniff -------------------------------------------

# `outer` is what the bytes sniff as, for a caller who knows.
open_document <- function(
  bytes,
  max_bytes = default_max_decompressed(),
  outer = sniff_format(bytes)
) {
  opened <- list(
    outer = outer,
    gzip = identical(outer, "gzip"),
    stored = as.numeric(length(bytes)),
    format = outer,
    bytes = bytes,
    size = as.numeric(length(bytes))
  )
  if (!opened$gzip) {
    return(opened)
  }
  inflated <- tryCatch(
    gzip_decompress(bytes, max_bytes),
    sitemapr_decompression_error = function(cnd) cnd
  )
  if (inherits(inflated, "condition")) {
    opened$format <- NA_character_
    opened$size <- NA_real_
    opened["bytes"] <- list(NULL)
    return(decode_failed(opened, "malformed-gzip", inflated))
  }
  opened$bytes <- inflated
  opened$size <- as.numeric(length(inflated))
  opened$format <- sniff_format(inflated)
  opened
}

# Whether an opened local file is a `.tar.gz`, by its content.
is_local_archive <- function(opened) {
  opened$gzip &&
    is.null(opened$failure) &&
    local_archive_payload(opened$bytes, opened$format)
}

# ---- second step: parse ------------------------------------------------------

# `source_sitemap` goes into the rows, `problem_ref` into the refs of
# undecodable text lines. They differ for an archive member. `lines_only` leaves
# the rows and problems of a text document out (parse_text_document()).
decode_opened <- function(
  opened,
  source_sitemap,
  problem_ref = source_sitemap,
  lines_only = FALSE
) {
  if (!is.null(opened$failure)) {
    return(opened)
  }
  if (opened$format %in% xml_sitemap_formats) {
    return(decode_xml(opened, source_sitemap))
  }
  switch(
    opened$format,
    text = decode_text(opened, source_sitemap, problem_ref, lines_only),
    feed = decode_feed(opened, source_sitemap),
    html = decode_failed(opened, "html-page"),
    decode_failed(opened, "other-format")
  )
}

decode_document <- function(bytes, source_sitemap) {
  decode_opened(open_document(bytes), source_sitemap)
}

decode_text <- function(opened, source_sitemap, problem_ref, lines_only) {
  parsed <- tryCatch(
    parse_text_document(
      opened$bytes,
      source_sitemap,
      problem_ref,
      lines_only
    ),
    sitemapr_text_parse_error = function(cnd) cnd
  )
  if (inherits(parsed, "condition")) {
    return(decode_failed(opened, "undecodable-text", parsed))
  }
  c(opened, parsed)
}

# Parse the bytes as XML, once. The parser's warnings are signaled as usual, and
# kept for replay_xml_warnings(), also when it fails after them.
decode_tree <- function(opened) {
  parsed <- record_warnings(tryCatch(
    read_sitemap_xml(opened$bytes),
    sitemapr_xml_parse_error = function(cnd) cnd
  ))
  opened$warnings <- parsed$warnings
  doc <- parsed$value
  if (inherits(doc, "condition")) {
    return(decode_failed(opened, "not-well-formed", doc))
  }
  opened$doc <- doc
  opened$root <- xml2::xml_name(xml2::xml_root(doc))
  opened
}

# The `value` of `expr` and the `warnings` it gave, which are signaled as usual.
record_warnings <- function(expr) {
  seen <- new.env(parent = emptyenv())
  seen$warnings <- list()
  value <- withCallingHandlers(
    expr,
    warning = function(w) seen$warnings <- c(seen$warnings, list(w))
  )
  list(value = value, warnings = seen$warnings)
}

decode_xml <- function(opened, source_sitemap) {
  tree <- decode_tree(opened)
  if (!is.null(tree$failure)) {
    return(tree)
  }
  if (is.na(schema_root_kind(tree$root))) {
    return(decode_failed(tree, "unsupported-root"))
  }
  c(tree, sitemap_xml_content(tree$doc, source_sitemap))
}

# A feed of an unsupported dialect keeps its tree, and what a sitemap root under
# a wrong sniff lists: validation goes by its root.
decode_feed <- function(opened, source_sitemap) {
  tree <- decode_tree(opened)
  if (!is.null(tree$failure)) {
    return(tree)
  }
  parsed <- tryCatch(
    feed_content(tree$doc, source_sitemap),
    sitemapr_unsupported_feed = function(cnd) cnd
  )
  if (inherits(parsed, "condition")) {
    if (!is.na(schema_root_kind(tree$root))) {
      tree <- c(tree, sitemap_xml_content(tree$doc, source_sitemap))
    }
    return(decode_failed(tree, "unsupported-feed", parsed))
  }
  c(tree, parsed)
}

# ---- what callers do with it -------------------------------------------------

# The document without its bytes and its tree, once a caller has taken what it
# needs from them. An index child is released before its rows are handed on or
# its own children are read (architecture.md §10).
decode_release <- function(decoded) {
  decoded[c("bytes", "doc")] <- NULL
  decoded
}

# The XML parser's warnings again, in order, for a projection that used to parse
# the document itself. The first parse signals them as they come.
replay_xml_warnings <- function(decoded) {
  for (w in decoded$warnings) {
    warning(w)
  }
}

# The decoded document, or the error of the parser that could not read it. An
# unsupported root or feed is no such error: validation reports it by its name.
decoded_or_abort <- function(decoded) {
  if (any(decoded$failure %in% c("not-well-formed", "undecodable-text"))) {
    rlang::cnd_signal(decoded$cause)
  }
  decoded
}

# A decoded document as read_sitemap() reads it: list(kind, rows, children, …),
# or an error for one it cannot read. A tar is an archive only as a local file
# (PRD §1).
parse_dispatch <- function(decoded) {
  if (!is.null(decoded$cause)) {
    rlang::cnd_signal(decoded$cause)
  }
  if (decoded$format %in% xml_sitemap_formats) {
    return(xml_read_result(decoded))
  }
  if (!is.null(decoded$failure)) {
    rlang::abort(
      if (decoded$gzip && identical(decoded$format, "tar")) {
        paste(
          "tar.gz archives are supported only as local files,",
          "not over the network."
        )
      } else {
        sprintf(
          "Unsupported sitemap content (sniffed format: %s).",
          decoded$format
        )
      },
      class = "sitemapr_unsupported_format",
      format = decoded$format
    )
  }
  fields <- c("kind", "variant", "rows", "children", "problems")
  decoded[intersect(fields, names(decoded))]
}
