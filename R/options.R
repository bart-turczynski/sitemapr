# The limits that only an option sets, and the help page of all options.

#' Options of sitemapr
#'
#' Set these with [options()], for example
#' `options(sitemapr.max_sources = 100)`. Each counts for the calls that come
#' after it. A bad value is an error of class `sitemapr_invalid_limits`, before
#' anything is read. `Inf` lifts a limit, except where this page says otherwise.
#'
#' @section Limits of a call:
#' - `sitemapr.max_sources` (25): the sources that one call takes.
#' - `sitemapr.max_findings_per_code` (100): the findings of one code that a
#'   result lists. One more row counts the rest. At least 1.
#'
#' @section Limits with an argument:
#' These are the defaults of arguments, which have the details:
#'
#' - [fetch_limits()]: `sitemapr.timeout` (30 seconds),
#'   `sitemapr.max_redirects` (20) and `sitemapr.max_bytes` (500 MB). None can
#'   be `Inf`.
#' - [index_limits()]: `sitemapr.max_index_depth` (3) and
#'   `sitemapr.max_index_children` (50,000), which can't be `Inf`, and
#'   `sitemapr.max_total_sitemaps` (50,000) and `sitemapr.max_total_urls`
#'   (25,000,000).
#'
#' @section Limits on compressed files:
#' More than this is not unpacked, so that a small file can't fill the memory.
#' All but the last are in bytes.
#'
#' - `sitemapr.max_decompressed` (200 MB): the unpacked size of a `.gz` file.
#' - `sitemapr.archive.max_bytes` (50 MB): the size of a `.tar.gz` archive as it
#'   is.
#' - `sitemapr.archive.max_decompressed` (200 MB): its unpacked size.
#' - `sitemapr.archive.max_files` (100): the files in it.
#'
#' @section Limits of the standards:
#' A sitemap over one of these is read, and gets a finding. The defaults are the
#' limits of sitemaps.org or Google, so any other value is a rule of your own:
#'
#' | option | default | finding |
#' |---|---|---|
#' | `sitemapr.max_url_count` | 50,000 entries | `PROTOCOL_URL_COUNT_EXCEEDED` |
#' | `sitemapr.max_uncompressed_bytes` | 50 MB | `PROTOCOL_SIZE_EXCEEDED` |
#' | `sitemapr.max_images_per_url` | 1,000 | `PROTOCOL_IMAGE_COUNT_EXCEEDED` |
#' | `sitemapr.max_news_per_file` | 1,000 | `PROTOCOL_NEWS_COUNT_EXCEEDED` |
#' | `sitemapr.max_video_tags` | 32 | `PROTOCOL_VIDEO_FIELD_INVALID` |
#' | `sitemapr.lastmod_identical_ratio` | 1 | `PROTOCOL_LASTMOD_ALL_IDENTICAL` |
#'
#' The last one is a share: at 1, the finding is for a sitemap whose dates are
#' all the same, and at 0.9 for one where nine of ten are.
#'
#' @name sitemapr-options
#' @aliases sitemapr_options
#' @seealso [compare_sitemap_audits()], which shows which of these settings
#'   differ between two audits.
#' @examples
#' # List at most 10 findings of each code.
#' old <- options(sitemapr.max_findings_per_code = 10)
#' options(old)
NULL

# A limit that an option sets, and that can be Inf.
option_limit <- function(value, option) {
  as.numeric(check_limit(value, paste0("sitemapr.", option), allow_inf = TRUE))
}

# The same for a number of things: an integer where it can be one.
option_count <- function(value, option) {
  value <- option_limit(value, option)
  if (value <= .Machine$integer.max) as.integer(value) else value
}

# Every option that no argument stands for. The exported functions call this
# first: a bad one would otherwise look like a fault of the sitemap (#89, #158).
check_options <- function() {
  findings_per_code_cap()
  option_limits()
  invisible(NULL)
}

# The limits that only an option sets.
option_limits <- function() {
  c(
    protocol_limits = protocol_limits(),
    archive_limits = archive_limits(),
    max_decompressed = default_max_decompressed()
  )
}

# A limit in a message, such as 25,000,000.
limit_text <- function(x) {
  format(x, big.mark = ",", scientific = FALSE, trim = TRUE)
}
