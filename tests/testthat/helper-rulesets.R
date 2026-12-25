# Sitemaps on which the rulesets disagree (#83), for op_serve():
#   a page out of scope for all, and one that a Search Console submission allows
#   an index child out of scope for all, and one for Google alone
#   a priority out of range, which is a `warning` for Yandex alone
#   an address too long for Yandex once decoded, and a tag over its limit
#   feeds, which Yandex does not take, listed in an index and submitted
#   two children that redirect to one address
#   a source that cannot be fetched

rs_other <- "https://other.example/"

rs_urls <- function(..., extra = "") {
  sprintf(
    "<urlset %s>%s</urlset>",
    op_ns,
    paste0("<url><loc>", c(...), "</loc>", extra, "</url>", collapse = "")
  )
}

rs_feed <- sprintf(
  "<rss version=\"2.0\"><channel><item><link>%s</link></item></channel></rss>",
  op_url("deep/item")
)

rs_pages <- function() {
  long <- op_url("deep/", strrep("a", 1600L))
  bad <- "<priority>2</priority><lastmod>nope</lastmod>"
  kids <- c(
    op_url(c("deep/clean.xml", "up.xml")),
    paste0(rs_other, "far.xml"),
    op_url(c("deep/feed.xml", "deep/one", "deep/two", "deep/gone.xml"))
  )
  index <- sprintf(
    "<sitemapindex %s>%s</sitemapindex>",
    op_ns,
    paste0("<sitemap><loc>", kids, "</loc></sitemap>", collapse = "")
  )
  to <- function(path) {
    list(status = 301L, headers = list(Location = op_url(path)))
  }
  stats::setNames(
    list(
      rs_urls(op_url(c("deep/p", "up", "deep/q")), rs_other, extra = bad),
      rs_urls(long, op_url("deep/p"), extra = "<changefreq>never</changefreq>"),
      index,
      rs_urls(op_url("deep/a"), op_url("deep/private/b")),
      rs_urls(op_url("up"), extra = bad),
      rs_urls(paste0(rs_other, "p"), op_url("up")),
      rs_feed,
      to("deep/both.xml"),
      to("deep/both.xml"),
      rs_urls(op_url("deep/a"), op_url("up"), extra = bad),
      paste(c(long, op_url("deep/t")), collapse = "\n"),
      "User-agent: *\nDisallow: /deep/private/"
    ),
    c(
      "deep/bad.xml",
      "deep/long.xml",
      "deep/index.xml",
      "deep/clean.xml",
      "up.xml",
      paste0(rs_other, "far.xml"),
      "deep/feed.xml",
      "deep/one",
      "deep/two",
      "deep/both.xml",
      "deep/s.txt",
      "robots.txt"
    )
  )
}

# The addresses to submit, and all of them.
rs_sources <- function() {
  names <- c("bad.xml", "long.xml", "index.xml", "clean.xml", "feed.xml")
  op_url("deep/", c(names, "s.txt"))
}
