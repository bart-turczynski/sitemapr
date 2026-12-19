#!/usr/bin/env Rscript

# Large-urlset replay measurement (SITE-qjjrtwbx), run by hand, never by the
# test suite: Rscript tools/xml-replay-bench.R [n] [repo]
#
# It writes a generated urlset of `n` entries (default 50,000, the protocol's
# per-file cap) to tempdir(), then runs read_sitemap(), validate_sitemap() and
# audit_sitemap() over it once each and reports, per path:
#   - XML reads: calls to sitemapr's read_sitemap_xml() and to xml2's
#     read_xml(), the repeated parsing a consolidation should remove (the
#     xml2 count also includes the XSD read that validation makes, so on
#     validate and audit it is one more than the sitemap parses);
#   - elapsed seconds;
#   - peak R heap (gc() "max used", Mb) since the path started. libxml2's
#     C-side document memory is not on the R heap and is not counted.
# Nothing is fetched and nothing in the repository is written. Record the
# output in the merge request, not in tests. With `repo` (default: the current
# directory) a sitemapr source tree, it measures that tree (pkgload);
# otherwise it uses the installed package.

args <- commandArgs(trailingOnly = TRUE)
n <- if (length(args)) as.integer(args[[1L]]) else 50000L
repo <- if (length(args) > 1L) args[[2L]] else "."
stopifnot(!is.na(n), n > 0L)

desc <- file.path(repo, "DESCRIPTION")
in_repo <- file.exists(desc) &&
  identical(unname(read.dcf(desc)[1L, "Package"]), "sitemapr")
if (in_repo && requireNamespace("pkgload", quietly = TRUE)) {
  pkgload::load_all(repo, quiet = TRUE)
} else {
  library(sitemapr)
}

# Every 1,000th entry repeats its predecessor's loc, so the duplicate check
# has work to do.
ids <- seq_len(n)
ids[ids %% 1000L == 0L] <- ids[ids %% 1000L == 0L] - 1L
entries <- sprintf(
  paste0(
    "<url><loc>https://example.org/page/%d</loc>",
    "<lastmod>2024-01-%02dT10:00:00Z</lastmod>",
    "<priority>0.5</priority></url>"
  ),
  ids,
  (ids %% 28L) + 1L
)
path <- file.path(tempdir(), "xml-replay-bench.xml")
writeLines(
  c(
    "<?xml version=\"1.0\" encoding=\"UTF-8\"?>",
    "<urlset xmlns=\"http://www.sitemaps.org/schemas/sitemap/0.9\">",
    entries,
    "</urlset>"
  ),
  path
)

counts <- new.env(parent = emptyenv())
counts$sitemapr <- 0L
counts$xml2 <- 0L
bump <- function(key) assign(key, counts[[key]] + 1L, envir = counts)
traced <- suppressMessages(utils::capture.output(
  trace(
    "read_sitemap_xml",
    tracer = bquote(.(bump)("sitemapr")),
    where = asNamespace("sitemapr"),
    print = FALSE
  ),
  trace(
    "read_xml",
    tracer = bquote(.(bump)("xml2")),
    where = asNamespace("xml2"),
    print = FALSE
  )
))

measure <- function(label, f) {
  counts$sitemapr <- 0L
  counts$xml2 <- 0L
  invisible(gc(reset = TRUE))
  elapsed <- system.time(out <- suppressWarnings(f(path)))[["elapsed"]]
  g <- gc()
  peak <- sum(g[, which(colnames(g) == "max used") + 1L]) # its "(Mb)" column
  # `result_rows`: URL rows for read and audit, findings for validate.
  data.frame(
    path = label,
    result_rows = if (inherits(out, "sitemap_audit")) {
      nrow(audit_urls(out))
    } else {
      nrow(out)
    },
    read_sitemap_xml = counts$sitemapr,
    xml2_read_xml = counts$xml2,
    seconds = round(elapsed, 2L),
    peak_mb = round(peak, 1L)
  )
}

results <- rbind(
  measure("read_sitemap", read_sitemap),
  measure("validate_sitemap", validate_sitemap),
  measure("audit_sitemap", audit_sitemap)
)
cat(sprintf(
  "%d entries, %.1f MB on disk, R %s\n",
  n,
  file.size(path) / 1e6,
  getRversion()
))
print(results, row.names = FALSE)
