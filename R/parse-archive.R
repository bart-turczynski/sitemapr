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
#   - an entry whose name contains a path-traversal (`..`) component, is
#     absolute, or carries a drive letter is REJECTED (recorded as a warning
#     problem, never parsed);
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

# Read all entries of an (already decompressed) tar stream into a list of
# records: list(name, typeflag, content). Stops at the end-of-archive marker
# (a zero block). Structural inconsistencies raise sitemapr_malformed_archive.
tar_read_entries <- function(tar_bytes) {
  n <- length(tar_bytes)
  block <- tar_block_size
  entries <- list()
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

    name <- tar_field_string(header, 0L, 100L)
    prefix <- tar_field_string(header, 345L, 155L)
    if (nzchar(prefix)) {
      name <- file.path(prefix, name)
    }
    typeflag <- as.integer(header[157L]) # offset 156 (0-based)
    size <- tar_field_octal(header, 124L, 12L)

    content <- NULL
    if (size > 0) {
      if (pos + size > n) {
        archive_abort_malformed("a member body is truncated")
      }
      content <- tar_bytes[(pos + 1L):(pos + size)]
      # Advance past the body, padded up to the next 512-byte boundary.
      pos <- pos + as.integer(ceiling(size / block)) * block
    }

    entries[[length(entries) + 1L]] <- list(
      name = name,
      typeflag = typeflag,
      content = content
    )
  }

  entries
}

# typeflag classification. '0' (0x30) and the historic NUL (0x00) are regular
# files; '5' (0x35) is a directory; everything else (links/devices/GNU-PAX
# extensions) is a special entry we skip.
tar_is_regular_file <- function(typeflag) {
  typeflag == 0x30L || typeflag == 0x00L
}
tar_is_directory <- function(typeflag) {
  typeflag == 0x35L
}

# Whether a special entry carries the real path of the member after it: a GNU
# long name, or a PAX header with a `path` record. The reader skips it, so that
# member keeps a cut or mangled name and may be passed over as no sitemap.
tar_is_long_name <- function(entry) {
  entry$typeflag == 0x4cL ||
    (entry$typeflag == 0x78L &&
      !is.null(entry$content) &&
      length(grepRaw("[0-9]+ path=", entry$content)) > 0L)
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

# Decide whether a member with the given (peeled) extension and sniffed format
# is a parseable sitemap. Returns NULL when the member should be parsed, else a
# human-readable skip reason. Eligibility is decided by FILE EXTENSION first:
# inside an archive a text sitemap and an arbitrary text file (a README) are
# indistinguishable by content, so only `.xml`/`.txt` members are sitemap
# candidates; anything else is skipped. The sniffed format then catches a
# mismatch (e.g. an `.xml` member that is actually HTML or a sitemap index).
member_skip_reason <- function(ext, fmt) {
  if (!ext %in% c("xml", "txt")) {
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
  marked <- identical(doc$format, "binary") &&
    !is.null(text_detect_bom(doc$content))
  if (marked || doc$format %in% sitemap) encoding_meta(doc$content)
}

# Parse one opened member into rows. Returns
# list(rows = <tibble or NULL>, reason = <NULL when parsed, else why it was
# skipped>, problem = <text lines skipped inside a parsed member, or NULL>).
archive_parse_member <- function(doc, source_ref, problem_ref = source_ref) {
  if (length(doc$content) == 0L) {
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
  list(rows = parsed$rows, reason = NULL, problem = parsed$problems)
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
#'   member, readable or not), `undecodable_names` and `unsafe_names` (escaped
#'   names rejected for invalid UTF-8 or unsafe paths, respectively), and
#'   `long_names` (whether a member's real path was in a header not read here).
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

archive_member_result <- function(entry, source_ref, limits) {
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
  doc <- archive_open_member(entry$content, entry$name, limits)
  result <- archive_read_member(doc, entry, name, member_ref, source_ref)
  # Read off the bytes, so it holds whether or not the member parsed.
  meta <- archive_member_encoding(doc)
  if (!is.null(meta)) {
    result$encoding <- list(member = name, meta = meta)
  }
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
      problem = parse_problems(
        severity = "info",
        category = "classification",
        subject_ref = problem_ref,
        message = sprintf(
          "Skipped %s: %s.",
          archive_display_name(entry$name),
          member$reason
        )
      )
    ))
  }

  # Only a text member reports problems beside its rows: its undecodable lines.
  list(rows = member$rows, problem = member$problem)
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
  file_count <- 0L
  long_names <- any(vapply(entries, tar_is_long_name, NA))

  for (e in entries) {
    if (tar_is_directory(e$typeflag) || !tar_is_regular_file(e$typeflag)) {
      next # directories and special entries are skipped silently
    }

    file_count <- file_count + 1L
    archive_check_file_count(file_count, limits)

    result <- archive_member_result(e, source_ref, limits)
    # A member can add both rows and problems. Assigning NULL adds nothing.
    rows_parts[[length(rows_parts) + 1L]] <- result$rows
    problem_parts[[length(problem_parts) + 1L]] <- result$problem
    nwf_parts[[length(nwf_parts) + 1L]] <- result$not_well_formed
    encodings[[length(encodings) + 1L]] <- result$encoding
    undecodable <- c(undecodable, result$undecodable_name)
    unsafe <- c(unsafe, result$unsafe_name)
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
    long_names = long_names
  )
}
