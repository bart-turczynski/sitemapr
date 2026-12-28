# Bounded, safe local `.tar.gz` archive extraction (architecture.md §9).
#
# Internal only. v1 supports `.tar.gz` from LOCAL files only (never fetched over
# the network; PRD §1). The shared decoder has inflated the outer gzip layer
# (`open_document()`, R/decode.R) and reads each member's document; the tar
# stream is parsed ENTIRELY IN MEMORY here. We never call `untar()` and never
# write any member to disk, so the "nothing is written outside the extraction
# boundary" guarantee (architecture.md §9) holds by construction — there is no
# boundary to escape.
# Pure and offline; failures surface as classed conditions, never findings
# (architecture.md §3).
#
# Per-member handling (architecture.md §9):
#   - directories and special entries (symlink/hardlink/device/...) are skipped;
#   - a name in a GNU or PAX extended header replaces the cut one in the plain
#     header, before any check below;
#   - an entry whose name contains a path-traversal (`..`) component, is
#     absolute, or carries a drive letter is REJECTED (recorded as a warning
#     problem, never parsed);
#   - a sparse file is put back together first (R/tar-sparse.R);
#   - a regular file is sniffed and parsed: an inner `.gz` member is
#     decompressed first; a urlset (XML) or text sitemap contributes rows;
#     anything else is SKIPPED with an info problem;
#   - a sitemap that cannot be read, such as one in a corrupt inner `.gz` or one
#     that does not parse, is recorded as a warning problem, and the others are
#     still read;
#   - rows carry a stable `<archive>#archive-member:<path>` provenance ref, so
#     the contributing member is identifiable.
#
# Bounds (configurable; archive_limits()): archive bytes on disk, member (file)
# count, and total decompressed bytes. Exceeding any raises
# `sitemapr_archive_limit`. An archive with no regular-file members raises
# `sitemapr_empty_archive`; a truncated/garbage tar raises
# `sitemapr_malformed_archive`. An inner gzip stream that inflates past the
# ceiling raises `sitemapr_body_ceiling` (from `gzip_decompress()`): it may be a
# bomb, so it ends the read of the whole archive, corrupt or not.

#' Default bounds for local `.tar.gz` extraction
#'
#' Resolves each bound from its argument, then a matching
#' `getOption("sitemapr.archive.*")` value, then the architecture.md §9 default.
#' Callers may raise any bound.
#'
#' @param max_archive_bytes Max compressed archive size on disk. Default 50 MB.
#' @param max_file_count Max number of regular-file members. Default 100.
#' @param max_decompressed_bytes Max total decompressed (tar) bytes. Default
#'   200 MB.
#' @return A named list of bounds with coerced types.
#' @keywords internal
#' @noRd
archive_limits <- function(
  max_archive_bytes = getOption("sitemapr.archive.max_bytes", 50 * 1024^2),
  max_file_count = getOption("sitemapr.archive.max_files", 100L),
  max_decompressed_bytes = getOption(
    "sitemapr.archive.max_decompressed",
    200 * 1024^2
  )
) {
  list(
    max_archive_bytes = option_limit(max_archive_bytes, "archive.max_bytes"),
    max_file_count = option_count(max_file_count, "archive.max_files"),
    max_decompressed_bytes = option_limit(
      max_decompressed_bytes,
      "archive.max_decompressed"
    )
  )
}

# ---- tar (ustar) reader ------------------------------------------------------

tar_block_size <- 512L

# Only local gzip payloads can be archives (is_local_archive(), R/decode.R). A
# tar with no entries has no ustar header, just two zero blocks and optional
# zero record padding.
local_archive_payload <- function(bytes, format = sniff_format(bytes)) {
  if (identical(format, "tar")) {
    return(TRUE)
  }
  n <- length(bytes)
  identical(format, "binary") &&
    n >= 2L * tar_block_size &&
    n %% tar_block_size == 0L &&
    bytes[[1L]] == as.raw(0L) &&
    identical(bytes, raw(n))
}

# Extract bytes [offset, offset+len) (0-based offset) from a 512-byte header,
# truncate at the first NUL, and return the trimmed ASCII string.
tar_field_string <- function(header, offset, len) {
  field <- header[(offset + 1L):(offset + len)]
  nul <- which(field == as.raw(0L))
  if (length(nul) > 0L) {
    field <- field[seq_len(nul[[1L]] - 1L)]
  }
  # Trimmed as bytes, not with trimws(): a name that is not valid UTF-8 would
  # make its regex raise and abort the whole archive.
  space <- field %in% as.raw(c(0x20L, 0x09L, 0x0dL, 0x0aL))
  keep <- which(!space)
  if (length(keep) == 0L) {
    return("")
  }
  rawToChar(field[keep[[1L]]:keep[[length(keep)]]])
}

# Parse a space/NUL-padded octal numeric tar field to a numeric value.
tar_field_octal <- function(header, offset, len) {
  # Only spaces may precede the digits. Check the entire field as bytes so
  # neither a NUL nor an invalid encoding can hide a corrupt member size.
  field <- header[(offset + 1L):(offset + len)]
  non_space <- which(field != as.raw(0x20))
  non_padding <- which(!field %in% as.raw(c(0x20, 0x00)))
  if (length(non_padding) == 0L) {
    return(0)
  }
  digits <- field[non_space[[1L]]:max(non_padding)]
  if (!all(digits %in% charToRaw("01234567"))) {
    archive_abort_malformed("an octal header field contains invalid bytes")
  }
  val <- strtoi(rawToChar(digits), base = 8L)
  if (is.na(val)) {
    archive_abort_malformed("an octal header field could not be parsed")
  }
  val
}

archive_abort_malformed <- function(detail) {
  abort(
    sprintf("The tar archive is malformed: %s.", detail),
    class = "sitemapr_malformed_archive"
  )
}

# The bytes of one body starting at 0-based `pos`, or NULL when it is empty.
tar_body <- function(tar_bytes, pos, size) {
  if (size == 0) {
    return(NULL)
  }
  if (pos + size > length(tar_bytes)) {
    archive_abort_malformed("a member body is truncated")
  }
  tar_bytes[(pos + 1L):(pos + size)]
}

# ---- extended headers --------------------------------------------------------

# A plain header holds at most 100 bytes of name, or 255 with the ustar prefix.
# A longer name comes in an extended header, an entry of its own ahead of the
# member it describes: GNU 'L' (0x4c) holds the bare name, PAX 'x' (0x78, 'X' on
# old Solaris) holds `<length> <key>=<value>\n` records. A PAX 'g' (0x67) holds
# the same records for every later member. Only `path`, `size` and the
# `GNU.sparse.` keys (R/tar-sparse.R) matter here.

tar_is_pax <- function(typeflag) typeflag %in% c(0x78L, 0x58L)
tar_is_pax_global <- function(typeflag) typeflag == 0x67L
tar_is_gnu_name <- function(typeflag) typeflag == 0x4cL

# GNU 'K' (0x4b), a long link target, is not read, but like the others it
# stands between a long name and its member.
tar_is_extended <- function(typeflag) {
  typeflag == 0x4bL ||
    tar_is_gnu_name(typeflag) ||
    tar_is_pax(typeflag) ||
    tar_is_pax_global(typeflag)
}

# Ceiling on the extended headers of one archive together. They are not
# members, so the file count does not bound the work of parsing them. Real ones
# take well under a kilobyte each.
tar_max_extended_bytes <- 4 * 1024^2

# Longest path taken from an extended header: Linux's PATH_MAX. A path is copied
# into every row, ref and message of its member, and a global one into those of
# every member, so an unbounded one could stall a read.
tar_max_path_bytes <- 4096L

# An unsigned decimal as a double, so no value overflows. NA if not all digits.
tar_decimal <- function(bytes) {
  if (length(bytes) == 0L || !all(bytes %in% charToRaw("0123456789"))) {
    return(NA_real_)
  }
  as.numeric(rawToChar(bytes))
}

# A PAX `size` value as a double, or numeric(0) when it is empty.
tar_pax_size <- function(value) {
  if (length(value) == 0L) {
    return(numeric(0))
  }
  size <- tar_decimal(value)
  if (is.na(size)) {
    archive_abort_malformed("a PAX size is not a decimal number")
  }
  size
}

# The length of the PAX record after 0-based `pos`, whose digits end at its
# `space`-th byte (NA when none is near).
tar_pax_length <- function(body, pos, space) {
  len <- if (!is.na(space)) tar_decimal(body[pos + seq_len(space - 1L)]) else NA
  # The shortest record after the space is a key byte, "=" and the newline.
  if (
    is.na(len) ||
      len < space + 3 ||
      pos + len > length(body) ||
      body[pos + len] != as.raw(0x0aL)
  ) {
    archive_abort_malformed("a PAX header record is invalid")
  }
  len
}

# The record of a PAX header after 0-based `pos`: list(key, value, len), with
# `key` and `value` raw. NULL when only NUL padding is left. A record that does
# not fit its own length makes the archive malformed: guessing would read the
# member under a wrong name.
tar_pax_record <- function(body, pos) {
  n <- length(body)
  if (body[pos + 1] == as.raw(0L) && all(body[(pos + 1):n] == as.raw(0L))) {
    return(NULL)
  }
  space <- which(body[(pos + 1):min(n, pos + 20)] == as.raw(0x20L))[1L]
  len <- tar_pax_length(body, pos, space)
  record <- body[(pos + space + 1):(pos + len - 1)]
  equals <- which(record == as.raw(0x3dL))[1L]
  if (is.na(equals) || equals == 1L) {
    archive_abort_malformed("a PAX header record is invalid")
  }
  list(
    key = record[seq_len(equals - 1L)],
    value = record[-seq_len(equals)],
    len = len
  )
}

# The last `path` (raw) and `size` (a double) of a PAX header, and `sparse`
# (tar_pax_sparse()) when it describes a sparse file. The size is parsed here,
# once per header: a global one is used by every later entry, however many
# digits it has.
tar_pax_records <- function(body) {
  records <- list()
  sparse <- list()
  pos <- 0
  while (pos < length(body)) {
    record <- tar_pax_record(body, pos)
    if (is.null(record)) {
      break
    }
    if (identical(record$key, charToRaw("path"))) {
      records$path <- record$value
    } else if (identical(record$key, charToRaw("size"))) {
      records$size <- tar_pax_size(record$value)
    } else if (sniff_starts_with(record$key, charToRaw("GNU.sparse."))) {
      sparse[[length(sparse) + 1L]] <- record
    }
    pos <- pos + record$len
  }
  if (length(sparse) > 0L) {
    records$sparse <- tar_pax_sparse(sparse)
  }
  records
}

# What the extended headers read so far say about the members to come: `long`
# and `pax` about the next one only, `global` about all of them.
tar_extend <- function(pending, typeflag, body) {
  if (tar_is_gnu_name(typeflag)) {
    end <- c(which(body == as.raw(0L)), length(body) + 1L)[[1L]]
    pending$long <- body[seq_len(end - 1L)]
  } else if (tar_is_pax(typeflag)) {
    pending$pax <- utils::modifyList(pending$pax, tar_pax_records(body))
  } else if (tar_is_pax_global(typeflag)) {
    pending$global <- utils::modifyList(pending$global, tar_pax_records(body))
  }
  pending
}

# Whether a header is in the old GNU format: magic and version read "ustar", two
# spaces and a NUL. POSIX ustar has "ustar", a NUL and "00".
tar_is_old_gnu <- function(header) {
  identical(header[258:265], c(charToRaw("ustar  "), as.raw(0L)))
}

# The name in the plain header. Only outside the old GNU format is offset 345 a
# prefix: there it holds the access time, which `tar --incremental` writes.
tar_header_name <- function(header) {
  name <- tar_field_string(header, 0L, 100L)
  if (tar_is_old_gnu(header)) {
    return(name)
  }
  prefix <- tar_field_string(header, 345L, 155L)
  if (nzchar(prefix)) file.path(prefix, name) else name
}

# The name of a regular file: from its own PAX header first (the real name of a
# sparse file before its placeholder path), then its GNU long name, a global PAX
# header and the plain header. An empty PAX path cancels a global one.
tar_member_name <- function(header, pending) {
  path <- pending$pax$sparse$name
  if (length(path) == 0L) {
    path <- pending$pax$path
  }
  if (length(path) == 0L && length(pending$long) > 0L) {
    path <- pending$long
  } else if (is.null(path)) {
    path <- pending$global$path
  }
  if (length(path) == 0L) {
    return(tar_header_name(header))
  }
  if (length(path) > tar_max_path_bytes) {
    archive_abort_malformed("a member path is too long")
  }
  if (any(path == as.raw(0L))) {
    archive_abort_malformed("a PAX path contains a NUL byte")
  }
  rawToChar(path)
}

# The size of an entry's body, from the same headers.
tar_member_size <- function(header, pending) {
  size <- pending$pax$size
  if (is.null(size)) {
    size <- pending$global$size
  }
  if (length(size) == 0L) tar_field_octal(header, 124L, 12L) else size
}

# Read all entries of an (already decompressed) tar stream into a list of
# records: list(name, typeflag, content, sparse). Only a regular file has a
# name, as nothing else is read; others have NA. `sparse` describes the map of a
# sparse file, whose `content` is still as stored. Extended headers are applied
# to the entries they describe and are not entries themselves; one with no
# member after it is ignored. Stops at the end-of-archive marker (a zero block).
# Structural inconsistencies raise sitemapr_malformed_archive.
tar_read_entries <- function(tar_bytes) {
  n <- length(tar_bytes)
  block <- tar_block_size
  entries <- list()
  pending <- list(long = NULL, pax = list(), global = list())
  extended_bytes <- 0
  pos <- 0 # Adding a declared member size can overflow a 32-bit offset.

  repeat {
    if (pos >= n) {
      break
    }
    if (pos + block > n) {
      archive_abort_malformed("a header block is truncated")
    }
    header <- tar_bytes[(pos + 1L):(pos + block)]
    pos <- pos + block

    # End-of-archive: an all-zero header block.
    if (all(header == as.raw(0L))) {
      break
    }

    typeflag <- as.integer(header[157L]) # offset 156 (0-based)
    if (tar_is_extended(typeflag)) {
      # Its own size is always the plain one, whatever a PAX header says.
      size <- tar_field_octal(header, 124L, 12L)
      extended_bytes <- extended_bytes + size
      if (extended_bytes > tar_max_extended_bytes) {
        archive_abort_malformed("its extended headers are too large")
      }
      body <- tar_body(tar_bytes, pos, size)
      pending <- tar_extend(pending, typeflag, body)
    } else {
      size <- tar_member_size(header, pending)
      map <- tar_sparse_map(tar_bytes, header, pos, pending)
      pos <- map$pos
      regular <- tar_is_regular_file(typeflag)
      entries[[length(entries) + 1L]] <- list(
        name = if (regular) tar_member_name(header, pending) else NA,
        typeflag = typeflag,
        content = tar_body(tar_bytes, pos, size),
        sparse = map$sparse
      )
      pending$long <- NULL
      pending$pax <- list()
    }
    # Advance past the body, padded up to the next 512-byte boundary.
    pos <- pos + ceiling(size / block) * block
  }

  entries
}

# typeflag classification. '0' (0x30) and the historic NUL (0x00) are regular
# files, and so is 'S' (0x53), a sparse one; '5' (0x35) is a directory;
# everything else (links/devices) is a special entry we skip.
tar_is_regular_file <- function(typeflag) {
  typeflag == 0x30L || typeflag == 0x00L || tar_is_gnu_sparse(typeflag)
}
tar_is_directory <- function(typeflag) {
  typeflag == 0x35L
}

# An archive member name is unsafe if it is empty, absolute, carries a Windows
# drive letter, or contains a `..` path component.
tar_is_unsafe_name <- function(name) {
  if (!nzchar(name)) {
    return(TRUE)
  }
  if (grepl("^[/\\\\]", name) || grepl("^[A-Za-z]:", name)) {
    return(TRUE)
  }
  parts <- strsplit(name, "[/\\\\]", perl = TRUE)[[1L]]
  any(parts == "..")
}

# ---- per-member content dispatch ---------------------------------------------

archive_candidate_exts <- c("xml", "txt")

# Decide whether a member with the given (peeled) extension and sniffed format
# is a parseable sitemap. Returns NULL when the member should be parsed, else a
# human-readable skip reason. Eligibility is decided by FILE EXTENSION first:
# inside an archive a text sitemap and an arbitrary text file (a README) are
# indistinguishable by content, so only `.xml`/`.txt` members are sitemap
# candidates; anything else is skipped. The sniffed format then catches a
# mismatch (e.g. an `.xml` member that is actually HTML or a sitemap index).
member_skip_reason <- function(ext, fmt) {
  if (!ext %in% archive_candidate_exts) {
    label <- if (nzchar(ext)) sprintf(".%s file", ext) else "extensionless file"
    return(sprintf("non-sitemap %s", label))
  }
  if (identical(ext, "xml")) {
    if (identical(fmt, "xml-urlset")) {
      return(NULL)
    }
    if (identical(fmt, "xml-sitemapindex")) {
      return("sitemap index inside archive is not expanded")
    }
    return("non-sitemap XML content")
  }
  # The remaining candidate extension is "txt".
  if (!identical(fmt, "text")) {
    return("non-text content in .txt member")
  }
  NULL
}

# A member's extension in lower case, the one before `.gz` if it has that.
archive_name_ext <- function(name) {
  ascii_lower(tools::file_ext(sub("\\.gz$", "", name, ignore.case = TRUE)))
}

# Open one regular-file member with the shared decoder: what open_document()
# returns, and `ext`, its extension. That is peeled of `.gz` if its content is
# gzip, and also if a sitemap's extension is left: a file that is named so and
# is not compressed is read all the same, as it is outside an archive. An
# archive in the archive is a skipped member, never extracted.
archive_open_member <- function(content, name, limits = archive_limits()) {
  # A member may itself be a bomb, so it carries the same inflated-size
  # ceiling as the outer archive stream.
  doc <- open_document(content, limits$max_decompressed_bytes)
  doc$ext <- archive_name_ext(name)
  if (!doc$gzip && !doc$ext %in% archive_candidate_exts) {
    doc$ext <- ascii_lower(tools::file_ext(name))
  }
  doc
}

# The encoding facts of a sitemap member, or NULL for a member that is not a
# sitemap. Decided apart from `member_skip_reason()`, because a sitemap the
# extractor does not read still has an encoding to report: an index, a feed, or
# a sitemap under the other extension. A UTF-16 text sitemap sniffs as binary
# for its NULs, and there the byte-order mark is what says it is text.
archive_member_encoding <- function(doc) {
  if (!doc$ext %in% c("xml", "txt")) {
    return(NULL)
  }
  sitemap <- c("xml-urlset", "xml-sitemapindex", "feed", "text")
  marked <- doc$format %in%
    c("binary", "empty") &&
    !is.null(text_detect_bom(doc$bytes))
  if (marked || doc$format %in% sitemap) encoding_meta(doc$bytes)
}

# Whether a member holds an XML sitemap, or may: UTF-16 sniffs as binary, and
# only its byte-order mark tells it from other files. Unlike the rule above, the
# name does not matter, because a skipped sitemap is still one not read.
archive_member_is_xml_sitemap <- function(doc) {
  doc$format %in%
    c("xml-urlset", "xml-sitemapindex") ||
    (identical(doc$format, "binary") && !is.null(text_detect_bom(doc$bytes)))
}

# Why an opened member is not read, or NULL for one to parse.
archive_doc_skip_reason <- function(doc) {
  if (identical(doc$format, "empty")) {
    return("empty member")
  }
  member_skip_reason(doc$ext, doc$format)
}

# ---- one record per member ---------------------------------------------------

# What can happen to a member. The record says what happened; which finding that
# is, is for archive_outcome_rules (R/decompression-validate.R) to say, and a
# test holds the two to the same outcomes.
archive_outcomes <- c(
  "read",
  "skipped", # not a sitemap this reader takes, by its name or content
  "malformed-gzip", # a gzip stream that is corrupt or cut
  "not-well-formed", # XML that does not parse
  "undecodable-text", # text that does not decode
  "sparse-unreadable", # a sparse file that cannot be put back together
  "unsafe-name", # a path that leaves the archive
  "undecodable-name" # a name that is not valid UTF-8
)

# The record of one member. Every one has
#   outcome  one of archive_outcomes
#   path     its name, marked as UTF-8 (percent-encoded if it is not UTF-8)
#   ref      the same, percent-encoded for a ref
# and, unless it was read, `message`, what a reader of the problems is told.
# `...` is what else is known of it:
#   detail   the parser's own words
#   size     the bytes of the document, an inner `.gz` inflated
#   format   what the document sniffs as
#   gzip     whether the member itself is compressed
#   encoding its encoding facts (archive_member_encoding())
#   maybe_xml_sitemap  whether it is, or may be, an XML sitemap
#   sized    whether the size limit holds for it (archive_member_is_sized())
#   schema   the findings of its schema check, NULL without one
#   kind, has_entries, n_rows, lines, missing_locs, problems  of a member that
#            was read: "urlset" or "text", whether it lists any entry, how many
#            rows it gave, the lines of a text file for its checks, the entries
#            without a usable <loc> (NULL for text), and its non-fatal problems
# A member that was not looked into has no `size`, `format`, `gzip` or
# `encoding`.
archive_member <- function(outcome, path, ref, ...) {
  stopifnot(outcome %in% archive_outcomes)
  list(outcome = outcome, path = path, ref = ref, ...)
}

archive_member_ref <- function(source_ref, member) {
  sprintf("%s#archive-member:%s", source_ref, member)
}

# ---- entry point -------------------------------------------------------------

# Hold an opened local archive to its own limits: the bytes on disk, then the
# bytes of the tar, headers and padding included. open_document() has inflated
# it under the general ceiling and checked its trailer, and those errors come
# first, as only a sound stream is known to be too large an archive.
archive_check_size <- function(opened, limits) {
  if (opened$stored > limits$max_archive_bytes) {
    abort(
      sprintf(
        paste(
          "The archive has %s bytes, more than the limit of %s. To read it,",
          "raise the option sitemapr.archive.max_bytes."
        ),
        limit_text(opened$stored),
        limit_text(limits$max_archive_bytes)
      ),
      class = "sitemapr_archive_limit",
      limit = "archive_bytes"
    )
  }
  if (opened$size > limits$max_decompressed_bytes) {
    archive_abort_decompressed(limits$max_decompressed_bytes)
  }
  invisible(NULL)
}

archive_abort_decompressed <- function(limit) {
  abort(
    sprintf(
      paste(
        "The archive has more than %s bytes when unpacked, which is the limit.",
        "To read it, raise the option sitemapr.archive.max_decompressed."
      ),
      limit_text(limit)
    ),
    class = "sitemapr_archive_limit",
    limit = "decompressed_bytes"
  )
}

# Only for messages. Tar names have passed validUTF8() but rawToChar() leaves
# them unmarked. Keep the original name for parsing and member identity.
archive_display_name <- function(name) {
  Encoding(name) <- "UTF-8"
  encodeString(name)
}

# A member name that is not valid UTF-8, with every byte outside the ref's
# unreserved set percent-encoded, as `ref_encode_payload()` writes a valid one:
# the raw bytes never reach a ref or a message.
archive_escape_name <- function(name) {
  bytes <- charToRaw(name)
  keep <- bytes %in% charToRaw(paste(ref_unreserved_chars, collapse = ""))
  chars <- character(length(bytes))
  chars[keep] <- rawToChar(bytes[keep], multiple = TRUE)
  chars[!keep] <- sprintf("%%%02X", as.integer(bytes[!keep]))
  paste(chars, collapse = "")
}

# The record of a member that is passed over for its name, before its content is
# looked at, or NULL for the name of a sitemap. It may be an XML sitemap all the
# same.
archive_skipped_name <- function(path) {
  ext <- archive_name_ext(path)
  if (ext %in% archive_candidate_exts) {
    return(NULL)
  }
  archive_member(
    "skipped",
    path,
    ref_encode_payload(path),
    message = archive_skip_message(path, member_skip_reason(ext, NA)),
    maybe_xml_sitemap = TRUE
  )
}

# The record of a member that could not be read. `template` takes its name and
# the `detail`, what the reader of it said.
archive_unread_member <- function(outcome, path, template, detail) {
  archive_member(
    outcome,
    path,
    ref_encode_payload(path),
    message = sprintf(template, archive_display_name(path), detail),
    detail = detail
  )
}

# A sparse member as list(content), or as list(member = <its record>) when it is
# not put back together. One skipped for its name, as a plain one of that name
# would be, is not looked at.
archive_sparse_content <- function(entry, path, budget) {
  skipped <- archive_skipped_name(path)
  if (!is.null(skipped)) {
    return(list(member = skipped))
  }
  tryCatch(
    list(content = tar_sparse_expand(entry$sparse, entry$content, budget)),
    sitemapr_sparse_error = function(cnd) {
      list(
        member = archive_unread_member(
          "sparse-unreadable",
          path,
          "Sparse member %s could not be read: %s; skipped.",
          rlang::cnd_message(cnd)
        )
      )
    }
  )
}

# The record of a member whose gzip stream is corrupt or cut. What it is can
# only be told by its name.
archive_damaged_member <- function(doc, path) {
  skipped <- archive_skipped_name(path)
  if (!is.null(skipped)) {
    return(skipped)
  }
  archive_unread_member(
    "malformed-gzip",
    path,
    "Member %s could not be decompressed: %s; skipped.",
    sub("[.]$", "", rlang::cnd_message(doc$cause, inherit = FALSE))
  )
}

archive_skip_message <- function(path, reason) {
  sprintf("Skipped %s: %s.", archive_display_name(path), reason)
}

# The record of a member rejected for its name, which is not looked into, or
# NULL. The bytes of a name that is not valid UTF-8 never reach a ref or a
# message.
archive_rejected_name <- function(name) {
  if (!validUTF8(name)) {
    escaped <- archive_escape_name(name)
    return(archive_member(
      "undecodable-name",
      escaped,
      escaped,
      message = sprintf(
        "Rejected archive member %s: its name is not valid UTF-8.",
        escaped
      )
    ))
  }
  if (tar_is_unsafe_name(name)) {
    return(archive_member(
      "unsafe-name",
      name,
      archive_escape_name(name),
      message = sprintf(
        "Rejected unsafe archive member path '%s' (path traversal).",
        archive_display_name(name)
      )
    ))
  }
  NULL
}

# Read one regular file: list(member = <its record>, rows = <NULL unless read>).
# A member that fails is recorded, and the others are still read.
archive_read_entry <- function(entry, source_ref, limits, budget, checks) {
  rejected <- archive_rejected_name(entry$name)
  if (!is.null(rejected)) {
    return(list(member = rejected))
  }
  path <- entry$name
  Encoding(path) <- "UTF-8"
  if (!is.null(entry$sparse)) {
    whole <- archive_sparse_content(entry, path, budget)
    if (!is.null(whole$member)) {
      return(whole)
    }
    entry$content <- whole$content
  }
  doc <- archive_open_member(entry$content, entry$name, limits)
  if (!is.null(doc$failure)) {
    return(list(member = archive_damaged_member(doc, path)))
  }
  read <- archive_read_document(doc, entry$name, path, source_ref, checks)
  # Read off the bytes, so it holds whether or not the member parsed.
  read$member$size <- doc$size
  read$member$format <- doc$format
  read$member$gzip <- doc$gzip
  read$member$encoding <- archive_member_encoding(doc)
  read$member$maybe_xml_sitemap <- archive_member_is_xml_sitemap(doc)
  read$member$sized <- archive_member_is_sized(doc, read$member)
  read
}

# Whether the size limit holds for a member: for a sitemap, by name or content,
# read or passed over. One passed over was not parsed, so one over the limit is
# parsed here, as a file that does not parse is not a sitemap.
archive_member_is_sized <- function(doc, member) {
  if (member$outcome != "skipped") {
    return(member$outcome == "read")
  }
  by_content <- c("xml-urlset", "xml-sitemapindex", "feed")
  if (is.null(member$encoding) && !doc$format %in% by_content) {
    return(FALSE)
  }
  doc$size <= protocol_limits()$max_uncompressed_bytes ||
    is.null(suppressWarnings(decode_opened(doc, "", lines_only = TRUE))$failure)
}

# Parse one opened member. Its rows keep `name`, the path as written; refs and
# messages take the percent-encoded one.
archive_read_document <- function(doc, name, path, source_ref, checks) {
  ref <- ref_encode_payload(path)
  reason <- archive_doc_skip_reason(doc)
  if (!is.null(reason)) {
    message <- archive_skip_message(path, reason)
    return(list(
      member = archive_member("skipped", path, ref, message = message)
    ))
  }
  problem_ref <- archive_member_ref(source_ref, ref)
  decoded <- decode_opened(
    doc,
    archive_member_ref(source_ref, name),
    problem_ref
  )
  failed <- archive_failed_member(decoded, path)
  if (!is.null(failed)) {
    return(list(member = failed))
  }
  parsed <- parse_dispatch(decoded)
  list(
    member = archive_member(
      "read",
      path,
      ref,
      kind = parsed$kind,
      has_entries = NROW(parsed$rows) + NROW(parsed$missing_locs) > 0L,
      n_rows = NROW(parsed$rows),
      lines = if (checks) decoded$lines,
      missing_locs = parsed$missing_locs,
      # Now, as the tree is not kept.
      schema = if (checks) child_schema_findings(decoded, problem_ref),
      problems = document_problems(parsed, problem_ref)
    ),
    rows = parsed$rows
  )
}

# The record of a member that did not parse, or NULL.
archive_failed_member <- function(decoded, path) {
  if (identical(decoded$failure, "not-well-formed")) {
    detail <- xml_parse_detail(decoded$cause)
    template <- "Member %s could not be parsed as XML: %s; skipped."
  } else if (identical(decoded$failure, "undecodable-text")) {
    # The parent rawToChar() error can quote the member's entire body.
    detail <- rlang::cnd_message(decoded$cause, inherit = FALSE)
    template <- "Member %s could not be decoded as text: %s; skipped."
  } else {
    return(NULL)
  }
  archive_unread_member(decoded$failure, path, template, detail)
}

# The problems of one member. One skipped is no fault of the archive, so it is
# `info`. An unsafe path is shown as written.
archive_member_problems <- function(member, source_ref) {
  if (identical(member$outcome, "read")) {
    return(member$problems)
  }
  unsafe <- identical(member$outcome, "unsafe-name")
  parse_problems(
    severity = if (identical(member$outcome, "skipped")) "info" else "warning",
    category = "classification",
    subject_ref = archive_member_ref(
      source_ref,
      if (unsafe) member$path else member$ref
    ),
    message = member$message
  )
}

archive_check_file_count <- function(file_count, limits) {
  if (file_count <= limits$max_file_count) {
    return(invisible(NULL))
  }
  abort(
    sprintf(
      paste(
        "The archive has more files than the limit of %s. To read more, raise",
        "the option sitemapr.archive.max_files."
      ),
      limit_text(limits$max_file_count)
    ),
    class = "sitemapr_archive_limit",
    limit = "file_count"
  )
}

archive_rows <- function(rows_parts) {
  if (length(rows_parts) > 0L) {
    do.call(rbind, rows_parts)
  } else {
    empty_sitemap_rows()
  }
}

# An archive read once, for every projection of it: what parse_sitemap_archive()
# returns, or the `failure` that ended it. The tar itself is not kept.
extract_archive <- function(opened, source_ref, checks = FALSE) {
  read <- catch_source_failure(
    parse_sitemap_archive(opened, source_ref, checks = checks)
  )
  if (inherits(read, "condition")) list(failure = read) else read
}

#' Extract and parse a local `.tar.gz` sitemap archive into rows
#'
#' Parses the inflated tar in memory under the configured bounds, and parses
#' each safe sitemap member into the tidy row schema.
#'
#' @param opened The archive, as `open_document()` returns it for a file that
#'   `is_local_archive()`.
#' @param source_ref Stable provenance prefix for member refs, such as the
#'   path. Each row's `source_sitemap` is `"<source_ref>#archive-member:<m>"`.
#' @param limits Extraction bounds, as from `archive_limits()`.
#' @param checks Whether to hold each member against its schema.
#' @return A list with `rows` (combined tidy row tibble; empty when no member
#'   contributed rows), `members` (one `archive_member()` record per regular
#'   file, in archive order) and `problems` (the `parse_problems()` table
#'   derived from them).
#' @keywords internal
#' @noRd
parse_sitemap_archive <- function(
  opened,
  source_ref,
  limits = archive_limits(),
  checks = FALSE
) {
  archive_check_size(opened, limits)
  entries <- tar_read_entries(opened$bytes)

  members <- list()
  rows_parts <- list()
  budget <- archive_sparse_budget(opened$bytes, limits)
  for (i in seq_along(entries)) {
    e <- entries[[i]]
    entries[i] <- list(NULL) # its bytes are not held past its turn
    if (!tar_is_regular_file(e$typeflag)) {
      next # directories and special entries are skipped silently
    }
    archive_check_file_count(length(members) + 1L, limits)
    read <- archive_read_entry(e, source_ref, limits, budget, checks)
    members[[length(members) + 1L]] <- read$member
    # Assigning NULL adds nothing.
    rows_parts[[length(rows_parts) + 1L]] <- read$rows
  }

  if (length(members) == 0L) {
    abort(
      "The tar archive contains no regular-file members.",
      class = "sitemapr_empty_archive"
    )
  }

  list(
    rows = archive_rows(rows_parts),
    members = members,
    problems = combine_problems(
      lapply(members, archive_member_problems, source_ref)
    )
  )
}
