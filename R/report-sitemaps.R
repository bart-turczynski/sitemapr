# Report section: the sitemaps of the run, and their numbers in the heading.
#
# One row per source record, and one for each sitemap that has none because no
# server answered (sitemaps_unread(), R/run-known.R). An index can have 50,000
# sitemaps, so the rows are built as text and not as a tag for each cell.

report_format_labels <- c(
  "xml-sitemapindex" = "Index",
  "xml-urlset" = "XML",
  "xml" = "XML",
  "text" = "Text",
  "feed" = "RSS/Atom",
  "gzip" = "gzip",
  "tar" = "tar"
)

# Human label for a sniffed/source format string.
report_format_label <- function(format) {
  format <- as.character(format)
  label <- unname(report_format_labels[format])
  label[is.na(label)] <- format[is.na(label)]
  label[is.na(label)] <- "-"
  label
}

# The address each source record was read from: the final one, else the one
# asked for.
report_source_keys <- function(sources) {
  key <- as.character(sources$final_url)
  none <- is.na(key) | !nzchar(key)
  key[none] <- as.character(sources$requested_url)[none]
  key
}

# The source of `keys` that each URL row is from. A row of an archive names the
# member, and the source is the archive.
report_url_sources <- function(urls, keys) {
  source <- as.character(urls$source_sitemap)
  at <- match(source, keys, incomparables = NA)
  lost <- which(is.na(at))
  at[lost] <- match(
    sub("#archive-member:.*$", "", source[lost]),
    keys,
    incomparables = NA
  )
  at
}

# How many URLs each source has. A streamed audit has no rows, but a record of
# each sitemap (R/row-digests.R). NA where that is missing too.
report_url_counts <- function(urls, keys) {
  # Two records can have one address.
  first <- unique(keys)
  if (!urls_streamed(urls)) {
    n <- tabulate(report_url_sources(urls, first), length(first))
    return(n[match(keys, first)])
  }
  record <- attr(urls, "streamed_sitemaps", exact = TRUE)
  if (is.null(record)) {
    return(rep(NA_integer_, length(keys)))
  }
  at <- report_url_sources(data.frame(source_sitemap = record$key), first)
  n <- vapply(split(record$rows, factor(at, seq_along(first))), sum, 0)
  unname(n[match(keys, first)])
}

# The same for each sitemap, and so for each member of an archive: its address
# as `key`, and the number of its `rows`.
report_sitemap_counts <- function(urls) {
  if (urls_streamed(urls)) {
    return(attr(urls, "streamed_sitemaps", exact = TRUE))
  }
  key <- as.character(urls$source_sitemap)
  keys <- unique(key[!is.na(key)])
  data.frame(key = keys, rows = tabulate(match(key, keys), length(keys)))
}

# Which sources are an index. A compressed one has the format of the
# compression, so the evidence of its checks tells.
report_is_index <- function(sources, findings) {
  checks <- findings_source_checks(findings, findings_first_ruleset(findings))
  index <- checks$source[checks$reason %in% source_check_index_reason]
  listed <- sources$final_url %in% index | sources$requested_url %in% index
  format <- report_source_formats(sources)
  format == "xml-sitemapindex" | (listed & format == "gzip")
}

# The format of each source, empty where it is not known.
report_source_formats <- function(sources) {
  format <- as.character(sources$format)
  format[is.na(format)] <- ""
  format
}

# Why each source was not read, NA for one that was.
report_unread_reason <- function(sources, unread) {
  at <- match(sources$final_url, unread$source, incomparables = NA)
  asked <- match(sources$requested_url, unread$source, incomparables = NA)
  unread$reason[ifelse(is.na(at), asked, at)]
}

# ---- numbers in the heading --------------------------------------------------

# The sitemaps that were read, by kind, and those that were not. Without source
# records, the rows name the sitemaps.
report_source_counts <- function(urls, sources, findings, unread) {
  if (NROW(sources) == 0L) {
    named <- unique(stats::na.omit(urls$source_sitemap))
    return(list(index = 0L, sitemap = length(named), unread = nrow(unread)))
  }
  read <- is.na(report_unread_reason(sources, unread))
  index <- report_is_index(sources, findings)
  kinds <- setdiff(names(report_format_labels), "xml-sitemapindex")
  list(
    index = sum(read & index),
    sitemap = sum(read & !index & sources$format %in% kinds),
    unread = nrow(unread)
  )
}

report_count_parts <- function(counts) {
  part <- function(n, one, many) {
    if (n > 0L) paste(report_count(n), if (n == 1L) one else many)
  }
  c(
    part(counts$index, "index", "indexes"),
    part(counts$sitemap, "sitemap", "sitemaps"),
    part(counts$unread, "sitemap not read", "sitemaps not read")
  )
}

# ---- table -------------------------------------------------------------------

report_html_cell <- function(text, class = NULL) {
  open <- if (is.null(class)) "<td>" else sprintf("<td class=\"%s\">", class)
  paste0(open, text, "</td>")
}

# A record for each sitemap in `unread` that has none.
report_unread_sources <- function(sources, unread) {
  known <- c(sources$final_url, sources$requested_url)
  rest <- unread$source[!unread$source %in% known]
  out <- empty_source_metadata()[rep(NA_integer_, length(rest)), ]
  out$requested_url <- rest
  out
}

# The three cells that say whether any URL of a source has the field.
report_meta_cells <- function(urls, keys, none) {
  at <- report_url_sources(urls, keys)
  # Two records can have one address.
  first <- match(keys, keys)
  cells <- lapply(c("lastmod", "priority", "changefreq"), function(name) {
    has <- tabulate(at[!is.na(urls[[name]])], length(keys))[first] > 0L
    ifelse(
      has,
      report_html_cell("\u2713", "smr-c smr-yes"),
      report_html_cell("\u2717", "smr-c smr-no")
    )
  })
  out <- do.call(paste0, cells)
  out[none] <- "<td class=\"smr-c smr-dim\" colspan=\"3\">-</td>"
  out
}

# The rows of `sources` as one string. `unread` is sitemaps_unread().
report_source_rows <- function(urls, sources, findings, unread) {
  number <- function(x, text) ifelse(is.na(x), "-", text)
  escape <- function(x) htmltools::htmlEscape(enc2utf8(x))
  key <- report_source_keys(sources)
  reason <- report_unread_reason(sources, unread)
  lost <- !is.na(reason)
  index <- report_is_index(sources, findings)
  type <- report_format_label(sources$format)
  type[index & report_source_formats(sources) == "gzip"] <- "gzip index"
  status <- as.character(sources$status)
  status[is.na(status)] <- "local"
  status[is.na(sources$status) & lost] <- "-"
  n <- report_url_counts(urls, key)
  n[index | lost] <- NA
  badge <- sprintf(
    "<span class=\"smr-badge smr-unread\">not read: %s</span>",
    escape(reason)
  )
  rows <- paste0(
    "<tr>",
    report_html_cell(paste0(
      "<span class=\"smr-dot smr-dot-",
      ifelse(lost, "bad", "ok"),
      "\"></span><span class=\"smr-url\">",
      escape(key),
      "</span>",
      ifelse(lost, badge, "")
    )),
    report_html_cell(escape(type), "smr-dim"),
    report_html_cell(status, "smr-num"),
    report_html_cell(number(n, report_count(n)), "smr-num"),
    report_html_cell(
      number(sources$bytes, sprintf("%.1f", sources$bytes / 1024)),
      "smr-num"
    ),
    report_html_cell(
      number(sources$timing, sprintf("%.0f", sources$timing * 1000)),
      "smr-num"
    ),
    report_meta_cells(urls, key, index | lost | urls_streamed(urls)),
    "</tr>",
    recycle0 = TRUE
  )
  htmltools::HTML(paste(rows, collapse = "\n"))
}

report_sitemap_table <- function(urls, sources, findings, unread) {
  sources <- rbind(sources, report_unread_sources(sources, unread))
  if (nrow(sources) == 0L) {
    return(NULL)
  }
  head <- function(..., class = NULL) htmltools::tags$th(class = class, ...)
  htmltools::tags$section(
    class = "smr-section",
    htmltools::tags$h2("Sitemaps"),
    htmltools::tags$div(
      class = "smr-tablewrap",
      htmltools::tags$table(
        class = "smr-table",
        htmltools::tags$thead(htmltools::tags$tr(
          head("Source"),
          head("Type"),
          head("Status", class = "smr-num"),
          head("URLs", class = "smr-num"),
          head("Size (KB)", class = "smr-num"),
          head("Time (ms)", class = "smr-num"),
          head("LM", class = "smr-c", title = "Last modified"),
          head("Pri", class = "smr-c", title = "Priority"),
          head("CF", class = "smr-c", title = "Change frequency")
        )),
        htmltools::tags$tbody(
          report_source_rows(urls, sources, findings, unread)
        )
      )
    )
  )
}
