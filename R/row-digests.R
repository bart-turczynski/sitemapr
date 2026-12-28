# A short record of table rows that an audit does not keep (#155).
#
# The cap leaves 100 findings of a code (findings_cap_per_code()), and a
# streamed audit hands its URLs on and keeps none. compare_sitemap_audits()
# still has to tell "changed" from "not changed", so the run records how many
# rows there were and a digest of them, before it lets go of them.
#
# The digest of some rows is the sum of the hashes of each. So it does not
# depend on their order, those of two parts can be added, and what a comparison
# lists can be taken away again: if the two digests are equal after that, there
# is no other change. A hash is of the UTF-8 bytes of a row's text
# (audit_diff_row_keys()), which is the same in every session and on every
# platform.

# Another layout of the text or of the hash needs a new number, or a saved audit
# would look as if its site had changed.
row_digest_format <- 1L

# A hash is four numbers of 28 bits. R's integers hold one, and a double holds
# the sum over a hundred million rows.
row_digest_modulus <- 2^28

row_hashes <- function(text) {
  hex <- vapply(text, function(x) rlang::hash(charToRaw(x)), "")
  digest_numbers(unname(hex))
}

# The numbers of digests or hashes, one row for each.
digest_numbers <- function(hex) {
  at <- c(1L, 8L, 15L, 22L)
  numbers <- vapply(
    at,
    function(from) as.numeric(strtoi(substr(hex, from, from + 6L), 16L)),
    numeric(length(hex))
  )
  matrix(numbers, ncol = length(at))
}

digest_text <- function(numbers) {
  numbers <- numbers %% row_digest_modulus
  storage.mode(numbers) <- "integer"
  numbers[] <- sprintf("%07x", numbers)
  do.call(paste0, lapply(seq_len(ncol(numbers)), function(i) numbers[, i]))
}

# Of the rows with the texts `text`, how many each `key` has and their digest: a
# data frame with a row per key, in the order they come.
digest_rows <- function(text, key) {
  keys <- unique(key)
  if (length(keys) == 0L) {
    return(data.frame(
      key = character(0),
      rows = integer(0),
      digest = character(0)
    ))
  }
  group <- match(key, keys)
  sums <- rowsum(row_hashes(text), group, reorder = FALSE)
  data.frame(
    key = keys,
    rows = tabulate(group, length(keys)),
    digest = digest_text(sums)
  )
}

# The digest of `rows` more, or with `sign = -1` of so many less.
digest_add <- function(digest, rows, sign = 1) {
  digest_text(digest_numbers(digest) + sign * digest_numbers(rows))
}

digest_none <- strrep("0", 28L)

# ---- the rows of a streamed audit --------------------------------------------

# Record `rows`, typed as in the `urls` of an audit, in `delivery`
# (stream_delivery()). One document can have the rows of several sitemaps, as an
# archive has.
record_streamed <- function(delivery, rows) {
  if (nrow(rows) > 0L) {
    add_entry(delivery$sitemaps, digest_urls(rows))
  }
  invisible(NULL)
}

# The number and the digest of the URLs of each sitemap in a `urls` table,
# whatever the order of its columns.
digest_urls <- function(urls) {
  cols <- names(urls)[byte_order(names(urls))]
  digest_rows(audit_diff_row_keys(urls, cols), urls$source_sitemap)
}

# What was recorded, with one row per sitemap in an order that does not depend
# on that of the requests: the attribute `streamed_sitemaps` of `urls`.
streamed_sitemaps <- function(delivery) {
  # An index can have 50,000 sitemaps, too many tables for rbind().
  parts <- entry_list(delivery$sitemaps)
  pick <- function(name) unlist(lapply(parts, `[[`, name))
  out <- digest_rows(character(0), character(0))
  if (length(parts) > 0L) {
    key <- pick("key")
    keys <- unique(key)
    keys <- keys[byte_order(keys)]
    group <- match(key, keys)
    out <- data.frame(
      key = keys,
      rows = as.integer(rowsum(pick("rows"), group)),
      digest = digest_text(rowsum(digest_numbers(pick("digest")), group))
    )
  }
  attr(out, "format") <- row_digest_format
  out
}

# The record of the URLs of `urls`: the one its audit made when it streamed
# them, else one made from the rows. NULL if they were streamed without one, or
# by a version that made another.
urls_record <- function(urls) {
  if (!urls_streamed(urls)) {
    return(digest_urls(urls))
  }
  record <- attr(urls, "streamed_sitemaps", exact = TRUE)
  if (identical(attr(record, "format"), row_digest_format)) record
}

# Whether a `urls` table is empty because its audit handed the rows on.
urls_streamed <- function(urls) {
  nrow(urls) == 0L &&
    !is.null(attr(urls, "streamed_row_count", exact = TRUE))
}
