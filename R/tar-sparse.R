# Sparse members of a tar archive (architecture.md §9; #58).
#
# Internal only. `tar --sparse` leaves the holes of a file out of the archive
# and records where the kept segments belong. Such a file need not have a real
# hole: GNU tar goes by the blocks the file system reports, so a compressed file
# can be stored this way too. Four encodings exist, and all are read:
#   - old GNU, type `S`: the map is in the header and the blocks after it;
#   - PAX 0.0: one pair of records per segment in the PAX header;
#   - PAX 0.1: the whole map in one PAX record;
#   - PAX 1.0: the map as decimal lines at the start of the content.
# Both later PAX versions keep the real name in a record of its own, beside a
# placeholder path.
#
# The map is untrusted. A member is expanded only when its name makes it a
# sitemap candidate. Its real size counts toward the archive's decompressed
# limit before anything of that size is allocated, and the maps stored outside
# a PAX header together get the same ceiling as the extended headers. A member
# past either bound, or whose map contradicts itself or the stored content,
# fails alone, not with the archive.

# A problem with one sparse member. `archive_sparse_failure()` reports it.
tar_abort_sparse <- function(detail) {
  rlang::abort(detail, class = "sitemapr_sparse_error")
}

tar_is_gnu_sparse <- function(typeflag) typeflag == 0x53L

# ---- what the headers say ----------------------------------------------------

# The PAX records that matter, without their "GNU.sparse." prefix. `offset` and
# `numbytes` repeat, once per segment, so they are kept apart.
tar_sparse_keys <- c("name", "size", "realsize", "map", "major", "minor")
tar_sparse_pair_keys <- c("offset", "numbytes")

# `records` (a list of key/value pairs of raw vectors) as one description:
# list(<key> = <raw>, pairs = <the repeated ones in order, as numbers>,
# pair_keys = <which each is>).
tar_pax_sparse <- function(records) {
  keys <- vapply(
    records,
    function(r) {
      key <- r$key[-seq_len(nchar("GNU.sparse."))]
      if (any(key == as.raw(0L))) "" else rawToChar(key)
    },
    ""
  )
  known <- keys %in% tar_sparse_keys
  out <- lapply(records[known], `[[`, "value")
  names(out) <- keys[known]
  # As for `path`, the last of several counts.
  out <- out[!duplicated(names(out), fromLast = TRUE)]
  paired <- keys %in% tar_sparse_pair_keys
  if (any(paired)) {
    out$pairs <- vapply(records[paired], function(r) tar_decimal(r$value), 0)
    out$pair_keys <- keys[paired]
  }
  out
}

# The 12-byte octal fields in `bytes` as doubles, NA for an invalid one. As in
# tar_field_octal(), spaces may precede the digits, and a space or NUL ends
# them. Worked out for all fields at once: there can be 300,000.
tar_octal_fields <- function(bytes) {
  bytes <- matrix(as.integer(bytes), nrow = 12L)
  value <- numeric(ncol(bytes))
  started <- ended <- bad <- logical(ncol(bytes))
  for (i in seq_len(12L)) {
    byte <- bytes[i, ]
    digit <- byte >= 0x30L & byte <= 0x37L
    bad <- bad | (digit & ended) | !(digit | byte %in% c(0x00L, 0x20L))
    ended <- ended | (started & !digit) | byte == 0x00L
    started <- started | digit
    value <- ifelse(digit, value * 8 + byte - 0x30L, value)
  }
  value[bad | !started] <- NA
  value
}

# The end of the map blocks after an old GNU header. Each holds 21 segments and
# a flag that says whether another one follows.
tar_gnu_map_end <- function(tar_bytes, header, pos) {
  more <- header[[483L]] != as.raw(0L)
  while (more) {
    if (pos + tar_block_size > length(tar_bytes)) {
      archive_abort_malformed("a sparse map is truncated")
    }
    more <- tar_bytes[[pos + 505]] != as.raw(0L)
    pos <- pos + tar_block_size
  }
  pos
}

# An old GNU sparse header as list(gnu = <the 24-byte segments>, realsize).
# `blocks` are the map blocks after it.
tar_gnu_sparse <- function(header, blocks) {
  if (length(blocks) > 0L) {
    blocks <- matrix(blocks, nrow = tar_block_size)[seq_len(504L), ]
  }
  list(
    gnu = c(header[387:482], as.vector(blocks)),
    gnu_realsize = header[484:495]
  )
}

# The sparse description of the member whose header ends at `pos`, and where its
# content starts: list(sparse = <NULL for a plain member>, pos). An `S` header
# from another tar than GNU has its own layout, so nothing is read from it.
tar_sparse_map <- function(tar_bytes, header, pos, pending) {
  typeflag <- as.integer(header[157L])
  if (!tar_is_gnu_sparse(typeflag)) {
    return(list(sparse = pending$pax$sparse, pos = pos))
  }
  if (!tar_is_old_gnu(header)) {
    return(list(sparse = list(), pos = pos))
  }
  end <- tar_gnu_map_end(tar_bytes, header, pos)
  # Twice the ceiling is enough for tar_sparse_read_gnu() to refuse the map.
  kept <- min(end - pos, 2 * tar_max_extended_bytes)
  blocks <- tar_bytes[seq_len(kept) + pos]
  list(sparse = tar_gnu_sparse(header, blocks), pos = end)
}

# ---- maps --------------------------------------------------------------------

# Numbers separated by `sep`, as doubles; NA for anything else.
tar_sparse_numbers <- function(bytes, sep) {
  if (length(bytes) == 0L) {
    return(numeric(0))
  }
  if (!all(bytes %in% charToRaw(paste0("0123456789", sep)))) {
    return(NA_real_)
  }
  as.numeric(strsplit(rawToChar(bytes), sep, fixed = TRUE)[[1L]])
}

# Each reader below returns list(numbers = <offset, size, offset, ...>,
# data = <the stored segments>).

tar_sparse_read_gnu <- function(sparse, content, budget) {
  if (length(sparse$gnu) > budget$map_bytes) {
    tar_abort_sparse("its sparse map is too large")
  }
  budget$map_bytes <- budget$map_bytes - length(sparse$gnu)
  # A size field that starts with a NUL ends the map.
  used <- sparse$gnu[seq.int(13L, length(sparse$gnu), by = 24L)] != as.raw(0L)
  count <- c(which(!used), length(used) + 1L)[[1L]] - 1L
  list(
    numbers = tar_octal_fields(sparse$gnu[seq_len(count * 24L)]),
    data = content
  )
}

# The map of PAX 1.0: the number of segments, then an offset and a size for
# each, one number per line, padded to a full block.
tar_sparse_read_lines <- function(content, budget) {
  window <- content[seq_len(min(length(content), budget$map_bytes))]
  lines <- which(window == as.raw(0x0aL))
  count <- NA
  if (length(lines) > 0L) {
    count <- tar_decimal(window[seq_len(lines[[1L]] - 1L)])
  }
  if (is.na(count) || 2 * count + 1 > length(lines)) {
    tar_abort_sparse("its sparse map is invalid or too large")
  }
  end <- lines[[2 * count + 1]]
  budget$map_bytes <- budget$map_bytes - end
  stored <- ceiling(end / tar_block_size) * tar_block_size
  if (stored > length(content)) {
    tar_abort_sparse("its sparse map is truncated")
  }
  numbers <- window[seq_len(end)][-seq_len(lines[[1L]])]
  list(
    numbers = tar_sparse_numbers(numbers, "\n"),
    data = tar_body(content, stored, length(content) - stored)
  )
}

tar_sparse_read_pairs <- function(sparse, content) {
  keys <- rep_len(tar_sparse_pair_keys, length(sparse$pair_keys))
  if (!identical(sparse$pair_keys, keys)) {
    tar_abort_sparse("its sparse map is invalid")
  }
  list(numbers = sparse$pairs, data = content)
}

tar_sparse_read_map <- function(sparse, content, budget) {
  if (!is.null(sparse$gnu)) {
    return(tar_sparse_read_gnu(sparse, content, budget))
  }
  version <- lapply(sparse[c("major", "minor")], function(x) {
    if (is.null(x)) 0 else tar_decimal(x)
  })
  if (identical(unname(version), list(1, 0))) {
    return(tar_sparse_read_lines(content, budget))
  }
  if (identical(version[[1L]], 0) && !is.null(sparse$map)) {
    return(list(
      numbers = tar_sparse_numbers(sparse$map, ","),
      data = content
    ))
  }
  if (identical(version[[1L]], 0) && !is.null(sparse$pairs)) {
    return(tar_sparse_read_pairs(sparse, content))
  }
  tar_abort_sparse("its sparse format is not supported")
}

# ---- expansion ---------------------------------------------------------------

tar_sparse_real_size <- function(sparse) {
  size <- if (!is.null(sparse$gnu_realsize)) {
    tar_octal_fields(sparse$gnu_realsize)
  } else if (!is.null(sparse$realsize)) {
    tar_decimal(sparse$realsize)
  } else {
    tar_decimal(sparse[["size"]])
  }
  if (!is.finite(size)) {
    tar_abort_sparse("its real size is missing or invalid")
  }
  size
}

# The segments in order, without overlap, inside the file, and together exactly
# as long as the stored data. This runs before anything is allocated.
tar_sparse_check <- function(offset, size, real_size, data_size) {
  end <- offset + size
  n <- length(end)
  if (
    anyNA(end) ||
      any(end > real_size) ||
      any(offset[-1L] < end[-n]) ||
      sum(size) != data_size
  ) {
    tar_abort_sparse("its sparse map does not match its content")
  }
}

# Bytes copied at a time: R spells out the index of every byte it copies.
tar_sparse_chunk <- 1024^2

# The full content of a sparse member. `budget` is an environment shared by the
# members of one archive: `bytes` the decompressed bytes and `map_bytes` the map
# bytes still allowed.
tar_sparse_expand <- function(sparse, content, budget) {
  real_size <- tar_sparse_real_size(sparse)
  holes <- max(0, real_size - length(content))
  if (holes > budget$bytes) {
    tar_abort_sparse("its real size exceeds the decompressed limit")
  }
  stored <- tar_sparse_read_map(sparse, content, budget)
  if (length(stored$numbers) %% 2L != 0L) {
    tar_abort_sparse("its sparse map is invalid")
  }
  numbers <- matrix(stored$numbers, nrow = 2L)
  tar_sparse_check(numbers[1L, ], numbers[2L, ], real_size, length(stored$data))
  budget$bytes <- budget$bytes - holes

  if (length(stored$data) == real_size) {
    return(stored$data) # no holes
  }
  out <- raw(real_size)
  from <- 0
  for (i in seq_len(ncol(numbers))) {
    at <- numbers[1L, i]
    left <- numbers[2L, i]
    while (left > 0) {
      n <- min(left, tar_sparse_chunk)
      out[(at + 1):(at + n)] <- stored$data[(from + 1):(from + n)]
      at <- at + n
      from <- from + n
      left <- left - n
    }
  }
  out
}

# ---- one member --------------------------------------------------------------

# What the members of one archive may still use. The tar stream itself is
# already decompressed, so it counts first.
archive_sparse_budget <- function(tar_bytes, limits) {
  budget <- new.env(parent = emptyenv())
  budget$bytes <- limits$max_decompressed_bytes - length(tar_bytes)
  budget$map_bytes <- tar_max_extended_bytes
  budget
}
