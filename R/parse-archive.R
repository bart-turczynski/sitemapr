# Bounded, safe local `.tar.gz` archive extraction (architecture.md §9).
#
# Internal only. v1 supports `.tar.gz` from LOCAL files only (never fetched over
# the network; PRD §1). The outer gzip layer is inflated with the shared
# `gzip_decompress()` (R/decompress.R); the resulting tar stream is then parsed
# ENTIRELY IN MEMORY here. We never call `untar()` and never write any member to
# disk, so the "nothing is written outside the extraction boundary" guarantee
# (architecture.md §9) holds by construction — there is no boundary to escape.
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
#   - rows carry a stable `<archive>#archive-member:<path>` provenance ref, so
#     the contributing member is identifiable.
#
# Bounds (configurable; archive_limits()): archive bytes on disk, member (file)
# count, and total decompressed bytes. Exceeding any raises
# `sitemapr_archive_limit`. An archive with no regular-file members raises
# `sitemapr_empty_archive`; a truncated/garbage tar raises
# `sitemapr_malformed_archive`; a corrupt outer gzip raises
# `sitemapr_decompression_error` (from `gzip_decompress()`).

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
    max_archive_bytes = as.numeric(max_archive_bytes),
    max_file_count = as.integer(max_file_count),
    max_decompressed_bytes = as.numeric(max_decompressed_bytes)
  )
}

# ---- tar (ustar) reader ------------------------------------------------------

tar_block_size <- 512L

# Only local gzip payloads can be archives. A tar with no entries has no
# ustar header, just two zero blocks and optional zero record padding.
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
  rlang::abort(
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

# Classify one regular-file member. An inner `.gz` member is decompressed once
# first, so `content` is always the document itself. Returns
# list(content, ext, format), with the extension peeled of `.gz`.
archive_open_member <- function(content, name, limits = archive_limits()) {
  display_name <- name
  if (identical(sniff_format(content), "gzip")) {
    # A member may itself be a bomb, so it carries the same inflated-size
    # ceiling as the outer archive stream.
    content <- gzip_decompress(
      content,
      max_bytes = limits$max_decompressed_bytes
    )
    display_name <- sub("\\.gz$", "", name, ignore.case = TRUE)
  }

  list(
    content = content,
    ext = ascii_lower(tools::file_ext(display_name)),
    format = sniff_format(content)
  )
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
    !is.null(text_detect_bom(doc$content))
  if (marked || doc$format %in% sitemap) encoding_meta(doc$content)
}

# Whether a member holds an XML sitemap, or may: UTF-16 sniffs as binary, and
# only its byte-order mark tells it from other files. Unlike the rule above, the
# name does not matter, because a skipped sitemap is still one not read.
archive_member_is_xml_sitemap <- function(doc) {
  doc$format %in%
    c("xml-urlset", "xml-sitemapindex") ||
    (identical(doc$format, "binary") && !is.null(text_detect_bom(doc$content)))
}

# Parse one opened member into rows. Returns
# list(rows = <tibble or NULL>, reason = <NULL when parsed, else why it was
# skipped>, problem = <text lines and entries with no loc inside a parsed
# member>, missing_locs = <those entries of an XML member, or NULL>).
archive_parse_member <- function(doc, source_ref, problem_ref = source_ref) {
  if (identical(doc$format, "empty")) {
    return(list(rows = NULL, reason = "empty member"))
  }
  reason <- member_skip_reason(doc$ext, doc$format)
  if (!is.null(reason)) {
    return(list(rows = NULL, reason = reason))
  }

  parsed <- if (identical(doc$ext, "xml")) {
    parse_sitemap_xml(doc$content, source_sitemap = source_ref)
  } else {
    parse_text_document(doc$content, source_ref, problem_ref)
  }
  list(
    rows = parsed$rows,
    reason = NULL,
    problem = document_problems(parsed, problem_ref),
    missing_locs = parsed$missing_locs
  )
}

# ---- entry point -------------------------------------------------------------

#' Extract and parse a local `.tar.gz` sitemap archive into rows
#'
#' Inflates the outer gzip layer, parses the tar in memory under the configured
#' bounds, and parses each safe sitemap member into the tidy row schema. Skipped
#' and rejected members are recorded in the returned `problems` table.
#'
#' @param path Path to a local `.tar.gz` file.
#' @param source_ref Stable provenance prefix for member refs; defaults to
#'   `path`. Each row's `source_sitemap` is `"<source_ref>#archive-member:<m>"`.
#' @param limits Extraction bounds, as from `archive_limits()`.
#' @return A list with `rows` (combined tidy row tibble; empty when no member
#'   contributed rows), `problems` (the `parse_problems()` table of
#'   skipped/rejected members), `not_well_formed` (the
#'   `archive_not_well_formed()` table of XML and text parse failures),
#'   `encodings` (one `list(member, meta)` of encoding facts per sitemap
#'   member, readable or not), `undecodable_names` and `unsafe_names`
#'   (escaped names rejected for invalid UTF-8 or unsafe paths, respectively),
#'   `missing_locs` (one `list(member, entries)` of entries with no usable
#'   `<loc>` per XML member read), `unread_sitemap` (whether a member is, or
#'   may be, an XML sitemap the extractor does not read), `sparse` (whether a
#'   sitemap candidate is a sparse file that could not be put back together),
#'   `members_read` (how many `urlset` and `text` members were parsed),
#'   `entries_read` (how many entries they have),
#'   `members_skipped` (whether any member was not), `unread_feed` and
#'   `unread_index` (whether a feed or a sitemap index is among those),
#'   `encoding_unread` (whether the encoding of one of these sitemaps was not
#'   looked at) and `lines_lost` (whether a text member has lines that
#'   could not be decoded).
#' @keywords internal
#' @noRd
# Read a local `.tar.gz` from disk and return the inflated tar bytes, enforcing
# the on-disk archive-byte and total-decompressed-byte bounds. A missing file
# raises `sitemapr_archive_not_found`; either bound raises
# `sitemapr_archive_limit`; a corrupt outer gzip raises (via gzip_decompress)
# `sitemapr_decompression_error`.
read_archive_bytes <- function(path, limits) {
  size_on_disk <- file.info(path)$size
  if (is.na(size_on_disk)) {
    rlang::abort(
      sprintf("The archive file does not exist: %s.", path),
      class = "sitemapr_archive_not_found",
      path = path
    )
  }
  if (size_on_disk > limits$max_archive_bytes) {
    rlang::abort(
      sprintf(
        "Archive size %.0f bytes exceeds the limit of %.0f bytes.",
        size_on_disk,
        limits$max_archive_bytes
      ),
      class = "sitemapr_archive_limit",
      limit = "archive_bytes"
    )
  }

  gz <- readBin(path, what = "raw", n = size_on_disk)

  # The bound is enforced DURING inflation (R/decompress.R) rather than on the
  # inflated result, so an archive bomb is rejected before its tar stream is
  # materialized. The generic ceiling condition is re-raised as the archive's
  # own so this slice's contract is unchanged.
  tryCatch(
    gzip_decompress(gz, max_bytes = limits$max_decompressed_bytes),
    sitemapr_body_ceiling = function(cnd) {
      archive_abort_decompressed(limits$max_decompressed_bytes)
    }
  )
}

archive_abort_decompressed <- function(limit) {
  rlang::abort(
    sprintf("Decompressed size exceeds the limit of %.0f bytes.", limit),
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

archive_unsafe_problem <- function(member_ref, name) {
  parse_problems(
    severity = "warning",
    category = "classification",
    subject_ref = member_ref,
    message = sprintf(
      "Rejected unsafe archive member path '%s' (path traversal).",
      archive_display_name(name)
    )
  )
}

# Skip a failed member on its own. Validation maps the structured failure
# to UNSUPPORTED_FORMAT without interpreting attacker-controlled messages.
# A warning avoids a second finding as DECOMPRESS_NOT_SITEMAP.
archive_parse_error_result <- function(member_ref, name, detail, message) {
  list(
    problem = parse_problems(
      severity = "warning",
      category = "classification",
      subject_ref = member_ref,
      message = message
    ),
    not_well_formed = archive_not_well_formed(name, detail, message)
  )
}

# Keep the parser's diagnostic separate from the member-specific message.
archive_not_well_formed <- function(
  member = character(0),
  detail = character(0),
  message = character(0)
) {
  tibble::tibble(
    member = as.character(member),
    detail = as.character(detail),
    message = as.character(message)
  )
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

# A member whose name is not valid UTF-8: rejected on its own, so the other
# members still parse. `undecodable_name` (the escaped name) is carried as data
# for `validate_archive_parts()`, which reports it as
# UNSUPPORTED_MALFORMED_ARCHIVE on the member. `warning`, so that
# `decompression_findings_from_problems()` does not also map it.
archive_undecodable_result <- function(source_ref, name) {
  escaped <- archive_escape_name(name)
  list(
    problem = parse_problems(
      severity = "warning",
      category = "classification",
      subject_ref = sprintf("%s#archive-member:%s", source_ref, escaped),
      message = sprintf(
        "Rejected archive member %s: its name is not valid UTF-8.",
        escaped
      )
    ),
    undecodable_name = escaped
  )
}

# A sparse candidate that cannot be put back together.
archive_sparse_failure <- function(source_ref, name, detail) {
  message <- sprintf(
    "Sparse member %s could not be read: %s; skipped.",
    archive_display_name(name),
    detail
  )
  ref <- sprintf(
    "%s#archive-member:%s",
    source_ref,
    ref_encode_payload(name)
  )
  c(archive_parse_error_result(ref, name, detail, message), sparse = TRUE)
}

# A sparse member skipped for its name, as a plain one of that name would be.
# Its content is not looked at, so it may be an XML sitemap all the same.
archive_sparse_skip <- function(source_ref, name, ext) {
  ref <- sprintf(
    "%s#archive-member:%s",
    source_ref,
    ref_encode_payload(name)
  )
  list(
    problem = archive_skip_problem(ref, name, member_skip_reason(ext, NA)),
    unread_sitemap = TRUE
  )
}

archive_skip_problem <- function(ref, name, reason) {
  parse_problems(
    severity = "info",
    category = "classification",
    subject_ref = ref,
    message = sprintf("Skipped %s: %s.", archive_display_name(name), reason)
  )
}

# The content of a sparse member, or list(result = <what to report>) when it is
# not put back together.
archive_sparse_content <- function(entry, name, source_ref, budget) {
  ext <- archive_name_ext(name)
  if (!ext %in% archive_candidate_exts) {
    return(list(result = archive_sparse_skip(source_ref, name, ext)))
  }
  tryCatch(
    list(content = tar_sparse_expand(entry$sparse, entry$content, budget)),
    sitemapr_sparse_error = function(cnd) {
      detail <- rlang::cnd_message(cnd)
      list(result = archive_sparse_failure(source_ref, name, detail))
    }
  )
}

archive_member_result <- function(entry, source_ref, limits, budget) {
  if (!validUTF8(entry$name)) {
    return(archive_undecodable_result(source_ref, entry$name))
  }
  member_ref <- sprintf("%s#archive-member:%s", source_ref, entry$name)
  if (tar_is_unsafe_name(entry$name)) {
    return(list(
      problem = archive_unsafe_problem(member_ref, entry$name),
      unsafe_name = archive_escape_name(entry$name)
    ))
  }

  name <- entry$name
  Encoding(name) <- "UTF-8"
  if (!is.null(entry$sparse)) {
    whole <- archive_sparse_content(entry, name, source_ref, budget)
    if (!is.null(whole$result)) {
      return(whole$result)
    }
    entry$content <- whole$content
  }
  doc <- archive_open_member(entry$content, entry$name, limits)
  result <- archive_read_member(doc, entry, name, member_ref, source_ref)
  # Read off the bytes, so it holds whether or not the member parsed.
  meta <- archive_member_encoding(doc)
  if (!is.null(meta)) {
    result$encoding <- list(member = name, meta = meta)
  }
  result$unread_sitemap <- is.null(result$rows) &&
    archive_member_is_xml_sitemap(doc)
  result$unread_index <- identical(doc$format, "xml-sitemapindex")
  result$unread_feed <- is.null(result$rows) && identical(doc$format, "feed")
  result
}

# Keep row provenance unchanged. Skips and parse failures share the
# percent-encoded path used by their findings. `name` is `entry$name` marked as
# UTF-8.
archive_read_member <- function(doc, entry, name, member_ref, source_ref) {
  escaped <- ref_encode_payload(name)
  problem_ref <- sprintf("%s#archive-member:%s", source_ref, escaped)
  member <- tryCatch(
    archive_parse_member(doc, member_ref, problem_ref),
    sitemapr_xml_parse_error = function(cnd) {
      detail <- xml_parse_detail(cnd)
      message <- sprintf(
        "Member %s could not be parsed as XML: %s; skipped.",
        archive_display_name(entry$name),
        detail
      )
      archive_parse_error_result(problem_ref, name, detail, message)
    },
    sitemapr_text_parse_error = function(cnd) {
      # The parent rawToChar() error can quote the member's entire body.
      detail <- rlang::cnd_message(cnd, inherit = FALSE)
      message <- sprintf(
        "Member %s could not be decoded as text: %s; skipped.",
        archive_display_name(name),
        detail
      )
      archive_parse_error_result(problem_ref, name, detail, message)
    }
  )
  if (!is.null(member$not_well_formed)) {
    return(member)
  }
  if (is.null(member$rows)) {
    return(list(
      problem = archive_skip_problem(problem_ref, entry$name, member$reason)
    ))
  }

  # `missing_locs` is a table for every XML member read, empty for a clean one.
  list(
    rows = member$rows,
    problem = member$problem,
    missing_locs = if (!is.null(member$missing_locs)) {
      list(member = name, entries = member$missing_locs)
    }
  )
}

archive_check_file_count <- function(file_count, limits) {
  if (file_count <= limits$max_file_count) {
    return(invisible(NULL))
  }
  rlang::abort(
    sprintf(
      "Archive member count exceeds the limit of %d files.",
      limits$max_file_count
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

# Add one member's result to the count of members parsed, skipped (a feed among
# them), and read with lines that could not be decoded.
archive_count_member <- function(seen, result) {
  if (is.null(result$rows)) {
    seen$skipped <- TRUE
    seen$feed <- seen$feed || isTRUE(result$unread_feed)
    seen$index <- seen$index || isTRUE(result$unread_index)
    # The encoding is looked at only in members named .xml or .txt.
    sitemap <- isTRUE(result$unread_sitemap) || isTRUE(result$unread_feed)
    seen$encoding_unread <- seen$encoding_unread ||
      (sitemap && is.null(result$encoding))
    return(seen)
  }
  kind <- if (is.null(result$missing_locs)) "text" else "urlset"
  seen$read[[kind]] <- seen$read[[kind]] + 1L
  entries <- NROW(result$rows) + NROW(result$missing_locs$entries)
  seen$entries[[kind]] <- seen$entries[[kind]] + entries
  if (kind == "text" && NROW(result$problem) > 0L) {
    seen$lines_lost <- TRUE
  }
  seen
}

parse_sitemap_archive <- function(
  path,
  source_ref = path,
  limits = archive_limits()
) {
  tar_bytes <- read_archive_bytes(path, limits)
  entries <- tar_read_entries(tar_bytes)

  rows_parts <- list()
  problem_parts <- list()
  nwf_parts <- list(archive_not_well_formed())
  encodings <- list()
  undecodable <- character(0)
  unsafe <- character(0)
  no_loc <- list()
  unread <- FALSE
  sparse <- FALSE
  seen <- list(
    read = c(urlset = 0L, text = 0L),
    entries = c(urlset = 0L, text = 0L),
    skipped = FALSE,
    feed = FALSE,
    index = FALSE,
    encoding_unread = FALSE,
    lines_lost = FALSE
  )
  file_count <- 0L
  budget <- archive_sparse_budget(tar_bytes, limits)

  for (e in entries) {
    if (tar_is_directory(e$typeflag) || !tar_is_regular_file(e$typeflag)) {
      next # directories and special entries are skipped silently
    }

    file_count <- file_count + 1L
    archive_check_file_count(file_count, limits)

    result <- archive_member_result(e, source_ref, limits, budget)
    # A member can add both rows and problems. Assigning NULL adds nothing.
    rows_parts[[length(rows_parts) + 1L]] <- result$rows
    problem_parts[[length(problem_parts) + 1L]] <- result$problem
    nwf_parts[[length(nwf_parts) + 1L]] <- result$not_well_formed
    encodings[[length(encodings) + 1L]] <- result$encoding
    undecodable <- c(undecodable, result$undecodable_name)
    unsafe <- c(unsafe, result$unsafe_name)
    no_loc[[length(no_loc) + 1L]] <- result$missing_locs
    unread <- unread || isTRUE(result$unread_sitemap)
    sparse <- sparse || isTRUE(result$sparse)
    seen <- archive_count_member(seen, result)
  }

  if (file_count == 0L) {
    rlang::abort(
      "The tar archive contains no regular-file members.",
      class = "sitemapr_empty_archive"
    )
  }

  list(
    rows = archive_rows(rows_parts),
    problems = combine_problems(problem_parts),
    not_well_formed = do.call(rbind, nwf_parts),
    encodings = encodings,
    undecodable_names = undecodable,
    unsafe_names = unsafe,
    missing_locs = no_loc,
    unread_sitemap = unread,
    sparse = sparse,
    members_read = seen$read,
    entries_read = seen$entries,
    members_skipped = seen$skipped,
    unread_feed = seen$feed,
    unread_index = seen$index,
    encoding_unread = seen$encoding_unread,
    lines_lost = seen$lines_lost
  )
}
