# Byte-level format sniffer (Layer B, architecture.md §3).
#
# Pure, side-effect-free, no-network. The fetch engine calls
# `sniff_format()` on the RAW response body bytes (the kind returned by
# an ssrfr response's `body` / `readBin(..., what = "raw")`) to classify a
# source by its CONTENT, independent of file extension or Content-Type header.
#
# This is a LIGHTWEIGHT leading-bytes scan, NOT a parser. It never pulls in
# `xml2` and never attempts a full XML parse, but for one rare case
# (sniff_deep_root()). Full root-element / namespace
# extraction is a downstream slice's job; here we only peek at the first element
# name enough to distinguish the sitemap roots from other XML/HTML.
#
# The returned value is ONE string from this closed set:
#   "empty", "gzip", "tar", "xml-urlset", "xml-sitemapindex", "feed", "xml",
#   "html", "text", "binary"
# tests/testthat/test-sniff.R pins "xml-urlset" and "gzip" as
# non-negotiable; the remaining names follow docs/architecture.md / docs/PRD.md.
#
# Kinds, in detection order (gzip and tar are tested before emptiness):
#   1. empty   — zero bytes, or nothing but a BOM and whitespace.
#   2. gzip    — leading magic 1f 8b. A .tar.gz is gzip-wrapped, so it correctly
#                sniffs as "gzip" (outer layer); only an uncompressed tar is
#                "tar".
#   3. tar     — ASCII "ustar" at byte offset 257 (POSIX tar header), and NULs.
#   4. xml/html — skip BOM + whitespace + XML decl/comments/PIs/DOCTYPE, then
#                read the first element name; sitemap roots are checked BEFORE
#                the generic HTML markers because both start with "<". Content
#                that starts with "<" and shows no root is "xml", never text or
#                binary.
#   5. text vs binary — printable-ratio heuristic (see sniff_is_text()). Markup
#                behind text that lists no address has the format of the markup
#                (see sniff_behind_text()).

# ---- helpers: low-level byte access ------------------------------------------

# TRUE when the raw vector begins with the given integer byte sequence.
sniff_starts_with <- function(bytes, magic) {
  n <- length(magic)
  if (length(bytes) < n) {
    return(FALSE)
  }
  all(as.integer(bytes[seq_len(n)]) == magic)
}

# Where the content starts: past a byte-order mark and any leading XML
# whitespace, in UTF-8 or UTF-16. However long that whitespace is, it never
# uses up the preview (#64). Returns `at`, the position of the first byte that
# is neither (one past the end when there is none), `markup`, whether the
# character there is "<", and `unit`, how the content encodes characters. That
# is byte by byte for a UTF-16 mark on content that does not open with "<": the
# mark may be wrong.
sniff_content_start <- function(bytes) {
  unit <- sniff_code_unit(bytes)
  n <- length(bytes)
  at <- unit$from
  size <- 4096
  while (at + unit$width - 1L <= n) {
    block <- bytes[seq(at, min(n, at + size - 1))]
    low <- block
    wide <- FALSE
    if (unit$width == 2L) {
      block <- block[seq_len(length(block) - length(block) %% 2L)]
      low <- block[c(unit$low == 0L, unit$low == 1L)]
      wide <- block[c(unit$low == 1L, unit$low == 0L)] != 0L
    }
    blank <- low == 0x20L | low == 0x0AL | low == 0x0DL | low == 0x09L
    other <- which(wide | !blank)
    if (length(other) > 0L) {
      first <- other[[1L]]
      markup <- low[[first]] == 0x3CL && !any(wide[first], na.rm = TRUE)
      return(list(
        at = at + (first - 1L) * unit$width,
        markup = markup,
        unit = if (markup) unit else sniff_single_byte
      ))
    }
    at <- at + length(block)
    size <- min(size * 16, 2^20)
  }
  list(at = at, markup = FALSE, unit = sniff_single_byte)
}

# The whitespace XML allows before markup: tab, line feed, return, space.
sniff_xml_space <- c(0x09L, 0x0AL, 0x0DL, 0x20L)

# How the leading bytes encode characters: `from`, the first byte past a
# byte-order mark, `width`, the bytes per character, and `low`, the offset of a
# character's low byte. Without a mark, UTF-16 is told by a NUL beside a first
# character that can open a document (whitespace or "<"); anything else reads
# byte by byte.
sniff_code_unit <- function(bytes) {
  if (sniff_starts_with(bytes, c(0xEF, 0xBB, 0xBF))) {
    return(list(from = 4L, width = 1L, low = 0L))
  }
  if (sniff_starts_with(bytes, c(0xFF, 0xFE))) {
    return(list(from = 3L, width = 2L, low = 0L))
  }
  if (sniff_starts_with(bytes, c(0xFE, 0xFF))) {
    return(list(from = 3L, width = 2L, low = 1L))
  }
  first <- as.integer(utils::head(bytes, 2L))
  opens <- first %in% c(sniff_xml_space, 0x3CL)
  if (length(first) == 2L && sum(opens) == 1L && any(first == 0L)) {
    return(list(from = 1L, width = 2L, low = which(opens) - 1L))
  }
  sniff_single_byte
}

sniff_single_byte <- list(from = 1L, width = 1L, low = 0L)

# ---- helpers: tar ------------------------------------------------------------

# POSIX (ustar) tar puts the magic "ustar" at offset 257 (0-based) in the first
# 512-byte header block. We need at least offset+5 bytes to read it.
#
# The five bytes are compared RAW, never via `rawToChar()`: decoding raises
# `embedded nul in string` on a NUL followed by a non-NUL, and this predicate
# runs on unvetted bytes before anything has classified them. Routing the magic
# through a string made the sniffer — the first thing every entry point calls —
# raise a bare base R error on the very binary inputs the "binary"
# classification exists to name (SITE-ctkdkuna). Testing five ASCII bytes needs
# no decoding; this matches `sniff_starts_with()`'s byte-comparison idiom.
#
# A document can have the word there too (#106). A header also has NULs, many in
# a row, as they pad its fields. No text has three: in UTF-16, two of them would
# be the character U+0000. The header's checksum would tell as well, but reading
# an archive does not check it, and one with a wrong sum should stay readable.
sniff_is_tar <- function(bytes) {
  if (length(bytes) < 262L) {
    return(FALSE)
  }
  header <- bytes[seq_len(min(512L, length(bytes)))]
  all(header[258:262] == charToRaw("ustar")) &&
    length(grepRaw(raw(3L), header, fixed = TRUE)) > 0L
}

# ---- helpers: text vs binary -------------------------------------------------

# Decide whether the bytes look like decodable text.
#
# Rule (documented threshold): a single NUL byte (0x00) means binary outright.
# Otherwise count "control" bytes — C0 controls below 0x20 that are NOT the
# common text whitespace (TAB 0x09, LF 0x0a, CR 0x0d, FF 0x0c) plus the DEL
# byte 0x7f. If such control bytes are more than 10% of the (sampled) content,
# treat it as binary; otherwise text. High bytes (>= 0x80) are NOT counted as
# control: they are valid UTF-8 continuation/lead bytes and legitimate text.
# Only the first 4096 bytes are sampled — enough to classify cheaply.
sniff_is_text <- function(bytes) {
  n <- length(bytes)
  if (n == 0L) {
    return(FALSE)
  }
  sample_n <- min(n, 4096L)
  sample <- as.integer(bytes[seq_len(sample_n)])
  if (any(sample == 0L)) {
    return(FALSE)
  }
  allowed_ws <- c(0x09L, 0x0AL, 0x0CL, 0x0DL)
  is_control <- (sample < 0x20L & !(sample %in% allowed_ws)) | sample == 0x7FL
  mean(is_control) <= 0.10
}

# ---- helpers: XML / HTML markup ----------------------------------------------

# The bytes (BOM already stripped) as ASCII, for looking for "<", element names
# and HTML keywords. What is not ASCII becomes "_", which a name may hold and no
# markup ends with: dropped, it would join its neighbors, and "-é->" would
# end a comment (#90). Control characters are dropped. `unit` is how the bytes
# encode characters (sniff_code_unit()).
sniff_ascii <- function(bytes, unit = sniff_code_unit(bytes)) {
  other <- FALSE
  if (unit$width == 2L) {
    n <- length(bytes) %/% 2L
    low <- 2L * seq_len(n) - 1L + unit$low
    other <- bytes[low + 1L - 2L * unit$low] != 0L
    bytes <- bytes[low]
  }
  bytes[other | bytes > 0x7EL] <- charToRaw("_")
  bytes[bytes >= 0x09L]
}

# A short preview of the leading bytes in ASCII, lowercase for markup probing.
# `lower = FALSE` keeps the source's own case for callers that quote what they
# read (R/encoding-facts.R).
sniff_markup_preview <- function(
  bytes,
  max_bytes = 4096L,
  lower = TRUE,
  unit = sniff_code_unit(bytes)
) {
  preview <- rawToChar(sniff_ascii(utils::head(bytes, max_bytes), unit))
  if (lower) ascii_lower(preview) else preview
}

# The start of a declaration up to the ">" or "[" that ends it. Its quoted
# identifiers can hold either, or a whole tag (XML 1.0 section 2.8, #102).
sniff_declaration_head <- "(?:[^>\\[\"']++|\"[^\"]*\"|'[^']*')*+"

# Strip a single `<! ... >` declaration (e.g. `<!DOCTYPE ...>`) from the front
# of `s`, accounting for a DOCTYPE internal subset in brackets whose own
# declarations may contain ">". A naive "consume to the first >" stops inside
# the subset and strands "]>...<root>", e.g. for
# `<!DOCTYPE urlset [ <!ENTITY xxe SYSTEM "..."> ]>`. When a "[" opens before
# the closing ">", skip from "[" to the matching "]" and then to the next ">".
# Returns the same list shape as strip_one_prologue_token().
strip_declaration <- function(s) {
  stopped <- list(done = TRUE, s = "")
  head <- regexpr(paste0("^<!", sniff_declaration_head), s, perl = TRUE)
  end <- attr(head, "match.length") + 1L
  stop <- substring(s, end, end)
  if (stop == ">") {
    return(list(done = FALSE, s = substring(s, end + 1L)))
  }
  if (stop != "[") {
    return(stopped) # the declaration or a quoted identifier does not end
  }
  close <- regexpr("]", substring(s, end + 1L), fixed = TRUE)
  if (close < 0L) {
    return(stopped) # unterminated internal subset
  }
  close_abs <- end + close
  after_gt <- regexpr(">", substring(s, close_abs + 1L), fixed = TRUE)
  if (after_gt < 0L) {
    return(stopped) # subset closed but no trailing ">"
  }
  list(done = FALSE, s = substring(s, close_abs + after_gt + 1L))
}

# Consume one XML prologue construct from the front of `s`: a comment
# <!-- ... -->, a processing instruction / declaration <? ... ?>, or the
# DOCTYPE / other <! ... > markup. `s` must already have its leading whitespace
# stripped and be non-empty. Returns a list:
#   $done  TRUE when stripping should stop — either the front is the root
#          element (returned in $s) or an unterminated construct was hit
#          ($s == "");
#          FALSE when one construct was consumed and the loop should continue.
#   $s     the remaining string.
strip_one_prologue_token <- function(s) {
  if (startsWith(s, "<!--")) {
    s <- substring(s, 5L) # the dashes that open it cannot also close it
    end <- regexpr("-->", s, fixed = TRUE)
    if (end < 0L) {
      return(list(done = TRUE, s = "")) # unterminated comment
    }
    return(list(done = FALSE, s = substring(s, end + 3L)))
  }
  if (startsWith(s, "<?")) {
    end <- regexpr("?>", s, fixed = TRUE)
    if (end < 0L) {
      return(list(done = TRUE, s = ""))
    }
    return(list(done = FALSE, s = substring(s, end + 2L)))
  }
  if (startsWith(s, "<!")) {
    return(strip_declaration(s))
  }
  list(done = TRUE, s = s) # root element reached
}

# Drop leading whitespace and any sequence of XML prologue constructs that may
# precede the root element: the <?xml ...?> declaration, processing instructions
# <? ... ?>, comments <!-- ... -->, and the DOCTYPE / other <! ... > markup.
# Returns the remaining string starting at (or before) the root element.
sniff_strip_prologue <- function(s) {
  repeat {
    s <- sub("^[[:space:]]+", "", s)
    if (!nzchar(s)) {
      return(s)
    }
    step <- strip_one_prologue_token(s)
    if (step$done) {
      return(step$s)
    }
    s <- step$s
  }
}

# Classify a markup root element (prologue already stripped) into a format name,
# or NA_character_ when nothing matches. Order matters: sitemap roots win over
# feed roots, which win over the HTML / generic-XML catch-alls. An optional
# namespace prefix like "ns:urlset" is allowed, plus attributes/namespaces after
# the element name. A prefix outside ASCII previews as "_".
sniff_classify_root <- function(root) {
  ns <- "([a-z0-9_.-]*:)?"
  tail <- "([[:space:]>/]|$)"
  # Ordered dispatch: the first matching pattern wins. Sitemap roots are listed
  # before feed roots so a urlset / sitemapindex always wins; the generic-XML
  # catch-all is last. (HTML, with several markers, is matched separately.)
  # RSS (`<rss>`) and Atom (`<feed>`) share the one "feed" classification.
  patterns <- c(
    "xml-urlset" = paste0("^<", ns, "urlset", tail),
    "xml-sitemapindex" = paste0("^<", ns, "sitemapindex", tail),
    "feed" = paste0("^<", ns, "(rss|feed)", tail),
    "xml" = paste0("^<", ns, "[a-z][a-z0-9_.-]*", tail)
  )
  # HTML markers, checked before the generic-XML catch-all so markup like
  # <html>/<head>/<body> is "html", but after the sitemap/feed roots so an XML
  # sitemap is never mistaken for HTML.
  html_tags <- "^<(head|body|title|meta|table|div|span|p|a|ul|ol|li)"
  is_html <- startsWith(root, "<!doctype html") ||
    grepl(paste0("^<html", tail), root) ||
    grepl(paste0(html_tags, tail), root)
  for (i in seq_along(patterns)) {
    if (names(patterns)[i] == "xml" && is_html) {
      return("html")
    }
    if (grepl(patterns[[i]], root)) {
      return(names(patterns)[i])
    }
  }
  NA_character_
}

# A DOCTYPE with an internal subset. Its end needs a parser: a "]", a ">" or a
# whole tag can stand inside its quoted values and comments.
sniff_doctype_subset <- paste0("<!doctype", sniff_declaration_head, "\\[")

# Detect a markup format from raw bytes — an XML sitemap root, a feed, HTML, or
# generic XML — or NA_character_ when the bytes are not recognizable markup.
# Builds a lowercase ASCII preview of the content from `start`
# (sniff_content_start()), drops the XML prologue, then classifies the root
# element. Content that opens with "<" but whose root the preview does not
# settle (a long comment, a truncated document, a DOCTYPE with an internal
# subset) is looked at further, and is "xml" at least (#64). Behind
# `<!doctype html ...>` it is HTML instead, unless the root is a sitemap's or a
# feed's (#107).
sniff_classify_markup <- function(bytes, start = sniff_content_start(bytes)) {
  end <- min(length(bytes), start$at + 4095)
  preview <- sniff_markup_preview(
    bytes[seq.int(start$at, end)],
    unit = start$unit
  )
  trimmed <- sub("^[[:space:]]+", "", preview)
  if (!startsWith(trimmed, "<")) {
    return(NA_character_)
  }
  root <- sniff_strip_prologue(trimmed)
  whole <- end == length(bytes) || grepl("^<[^[:space:]>/]+[[:space:]>/]", root)
  whole <- whole && !grepl(sniff_doctype_subset, trimmed, perl = TRUE)
  fmt <- if (whole) sniff_classify_root(root) else NA_character_
  if (is.na(fmt) && start$markup) {
    fmt <- sniff_deep_root(bytes, start)
  }
  html <- fmt %in% c("xml", NA) && startsWith(trimmed, "<!doctype html")
  if (html) "html" else fmt
}

# The format of markup whose root the preview does not show, "xml" when none is
# found. Rare, so only here is the whole document read: scanned first, which
# also names the root of a malformed document, and then parsed, which copes
# with any DOCTYPE. The parse that follows elsewhere raises the warnings.
sniff_deep_root <- function(bytes, start) {
  ascii <- sniff_ascii(bytes[seq.int(start$at, length(bytes))], start$unit)
  scanned <- sniff_prologue_end(ascii)
  root <- if (is.na(scanned)) {
    # Bytes in an encoding that only the HTTP header names are read as Latin-1
    # here: the names of the roots are ASCII.
    tryCatch(
      suppressWarnings({
        doc <- read_sitemap_xml(bytes, "ISO-8859-1")
        sprintf("<%s>", xml2::xml_name(xml2::xml_root(doc)))
      }),
      sitemapr_xml_parse_error = function(cnd) ""
    )
  } else {
    sniff_window(ascii, scanned)
  }
  fmt <- sniff_classify_root(ascii_lower(root))
  if (is.na(fmt)) "xml" else fmt
}

# Up to 4,096 characters of `ascii` from position `at`, lowercase.
sniff_window <- function(ascii, at) {
  sniff_markup_preview(ascii[seq.int(at, min(length(ascii), at + 4095))])
}

# The position in `ascii` of the first markup that is not prologue, or NA. It
# steps from one construct to the next without copying what remains, unlike
# sniff_strip_prologue(), so a long document is read once. A prologue of more
# than `max_tokens` constructs is given up on, and so is a DOCTYPE that has an
# internal subset, is longer than the preview or leaves text behind. So is a
# second declaration: XML allows one DOCTYPE (XML 1.0 section 2.8 [22]), and
# each costs a preview of its own (#112).
sniff_prologue_end <- function(ascii, max_tokens = 10000L) {
  at <- 1L
  declared <- FALSE
  for (i in seq_len(max_tokens)) {
    found <- sniff_next_opening(ascii, at)
    if (found$kind == "root") {
      return(found$at)
    }
    declares <- found$kind == "declaration"
    if (found$kind == "none" || (declares && declared)) {
      return(NA_integer_)
    }
    declared <- declared || declares
    at <- found$at + sniff_token_length(ascii, found$at, found$opening)
  }
  NA_integer_
}

# The first thing in `ascii` from position `at` that is no space: its position,
# its first four characters, and what they open. That is the "root" or another
# element, a "declaration", a comment or processing instruction ("other"), or
# "none" for text or the end.
sniff_next_opening <- function(ascii, at) {
  if (is.na(at) || at > length(ascii)) {
    return(list(kind = "none"))
  }
  at <- grepRaw("[^ \t\r\n]", ascii, offset = at)
  if (length(at) == 0L) {
    return(list(kind = "none"))
  }
  opening <- rawToChar(ascii[seq.int(at, min(length(ascii), at + 3L))])
  kind <- if (!startsWith(opening, "<")) {
    "none"
  } else if (grepl("^<[^!?]", opening, useBytes = TRUE)) {
    "root"
  } else if (startsWith(opening, "<!") && opening != "<!--") {
    "declaration"
  } else {
    "other"
  }
  list(at = at, opening = opening, kind = kind)
}

# The length of the comment, processing instruction or declaration at `at`, NA
# when it does not end.
sniff_token_length <- function(ascii, at, opening) {
  if (startsWith(opening, "<!") && opening != "<!--") {
    window <- sniff_window(ascii, at)
    if (grepl(paste0("^", sniff_doctype_subset), window, perl = TRUE)) {
      return(NA)
    }
    step <- strip_declaration(window)
    return(if (step$done) NA else nchar(window) - nchar(step$s))
  }
  close <- if (opening == "<!--") "-->" else "?>"
  # The dashes that open a comment cannot also close it.
  from <- if (opening == "<!--") at + 4L else at
  end <- grepRaw(close, ascii, offset = from, fixed = TRUE)
  if (length(end) == 0L) NA else end - at + nchar(close)
}

# ---- helpers: markup behind text ---------------------------------------------

# An XML declaration, or the root element of a sitemap, an index or a feed, at
# the start of a line or after white space. The byte in front of it is anything
# but visible ASCII, as a no-break space and a second byte-order mark end in a
# byte above that.
sniff_markup_start <- paste0(
  "[^!-~]<(\\?xml[ \t\r\n]|",
  "([a-z0-9_.-]*:)?(urlset|sitemapindex|rss|feed)[ \t\r\n>/])"
)

# The format of markup with text in front of it, such as the notice of a PHP
# page (#152), or NA. No parser takes such a document, so it is refused like one
# with a blank line in front of its declaration. `at` is where the content
# starts. A text sitemap lists addresses, so a line with one before the markup
# says that this is text, whatever the later lines hold.
sniff_behind_text <- function(bytes, at) {
  address <- "[^!-~]*https?://"
  first <- bytes[seq.int(at, min(length(bytes), at + 63))]
  if (length(grepRaw(paste0("^", address), first, ignore.case = TRUE)) > 0L) {
    return(NA_character_)
  }
  found <- grepRaw(sniff_markup_start, bytes, offset = at, ignore.case = TRUE)
  if (length(found) == 0L) {
    return(NA_character_)
  }
  text <- bytes[seq.int(at, found)]
  if (
    length(grepRaw(paste0("[\r\n]", address), text, ignore.case = TRUE)) > 0L
  ) {
    return(NA_character_)
  }
  sniff_classify_markup(bytes[seq.int(found + 1L, length(bytes))])
}

# ---- main entry point --------------------------------------------------------

# Classify raw bytes into exactly one format string from the closed set above.
# `bytes` is a raw vector. NULL or a length-0 raw vector classifies as "empty".
sniff_format <- function(bytes) {
  if (!is.raw(bytes)) {
    bytes <- as.raw(bytes)
  }

  # 2. gzip (covers .gz and .tar.gz — the outer layer).
  if (sniff_starts_with(bytes, c(0x1F, 0x8B))) {
    return("gzip")
  }

  # 3. uncompressed POSIX tar.
  if (sniff_is_tar(bytes)) {
    return("tar")
  }

  # 1. nothing, or nothing but a byte-order mark and whitespace.
  start <- sniff_content_start(bytes)
  if (start$at > length(bytes)) {
    return("empty")
  }

  # 4. XML vs HTML.
  markup <- sniff_classify_markup(bytes, start)
  if (!is.na(markup)) {
    return(markup)
  }

  # 5. text vs binary.
  if (!sniff_is_text(bytes)) {
    return("binary")
  }
  behind <- sniff_behind_text(bytes, start$at)
  if (is.na(behind)) "text" else behind
}
