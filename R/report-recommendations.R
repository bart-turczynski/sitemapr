# Report section: recommendations (SITE-babrgssv).
#
# Prescriptive guidance, as distinct from the findings section's diagnostics: a
# finding says what is wrong with the document, a recommendation says what to do
# next and cites the source that says so. Every input is already computed for
# some other section (lastmod coverage, per-source byte size and format,
# per-source URL counts, the advisory-field columns), so nothing here re-parses
# or re-fetches anything.
#
# CITATION DISCIPLINE. Each recommendation names its source and carries exactly
# ONE provenance tag (ADR-009 §0, sitemap-spec.md §12.0) for the fact it rests
# on: `documented` (quoted from an engine's CURRENT primary source),
# `inherited_protocol` (a sitemaps.org baseline bound). Where sitemapr picked
# the TRIGGER POINT — the 50% staleness share, the 80%-of-a-bound
# "approaching" band — that choice is stated in the recommendation's own prose,
# never smuggled in as a second competing tag (§12.0 atomicity).
#
# Two of the sibling port's thresholds are deliberately NOT reproduced as it
# states them, because §12.6 classifies them otherwise:
#   * 1,000 child sitemaps per index is not a current bound in any source — the
#     documented figure is 50,000 for baseline, Google, Bing and Yandex alike.
#   * 500 sitemap-index files is a Google Search Console SUBMISSION/property
#     cap, not a file-format rule, and is rendered here scoped as one.
# Bing's 2008 10 MB and 2009 XML-only statements are historical (§12.6) and the
# anonymous sitemap ping is deprecated (§12.4); neither is cited.

# Document-format bounds the recommendations measure against.
report_rec_url_limit <- 50000L
# 50 MB verbatim from sitemaps.org: 52,428,800 bytes (binary MiB), NOT the round
# 50,000,000 — the same figure R/protocol-validate.R enforces.
report_rec_size_limit <- 52428800
report_rec_index_child_limit <- 50000L
# Google Search Console's cap on sitemap-index FILES per property (submission
# scope, not file conformance).
report_rec_index_files_limit <- 500L

# sitemapr's own trigger points (stated in the rendered prose, never as
# provenance): flag a bound at 80% of it, and call a lastmod corpus stale when
# more than half of the dated URLs are over a year old.
report_rec_near_fraction <- 0.8
report_rec_stale_fraction <- 0.5
report_rec_stale_days <- 365

# The cited sources, keyed for reuse. Each is the CURRENT primary document for
# the fact it backs (docs/references.md); the URLs are content links, and the
# report inlines every asset, so nothing here is loaded at render time.
report_rec_source <- function(key) {
  switch(
    key,
    sitemaps_org = list(
      label = "sitemaps.org \u2014 protocol",
      url = "https://www.sitemaps.org/protocol.html"
    ),
    google_build = list(
      label = "Google \u2014 Build and submit a sitemap",
      url = paste0(
        "https://developers.google.com/search/docs/crawling-indexing/",
        "sitemaps/build-sitemap"
      )
    ),
    google_large = list(
      label = "Google \u2014 Large sitemaps and sitemap indexes",
      url = paste0(
        "https://developers.google.com/search/docs/crawling-indexing/",
        "sitemaps/large-sitemaps"
      )
    ),
    bing_lastmod = list(
      label = "Bing \u2014 The importance of the lastmod tag (Feb 2023)",
      url = paste0(
        "https://blogs.bing.com/webmaster/february-2023/",
        "The-Importance-of-Setting-the-lastmod-Tag-in-Your-Sitemap"
      )
    ),
    bing_2025 = list(
      label = "Bing \u2014 Sitemaps in AI-powered search (Jul 2025)",
      url = paste0(
        "https://blogs.bing.com/webmaster/July-2025/",
        "Keeping-Content-Discoverable-with-Sitemaps-in-AI-Powered-Search"
      )
    )
  )
}

# One recommendation: a title, the prescriptive detail, its single provenance
# tag, and the source keys backing it.
report_rec <- function(title, detail, provenance, sources) {
  list(
    title = title,
    detail = detail,
    provenance = provenance,
    sources = sources
  )
}

# No `lastmod` anywhere. The strongest freshness signal a sitemap can carry is
# simply absent, which no finding covers (an absent optional element is legal).
report_rec_lastmod_absent <- function(urls) {
  n_total <- nrow(urls)
  if (n_total == 0L || !all(is.na(urls$lastmod))) {
    return(NULL)
  }
  report_rec(
    "Add <lastmod> to your URLs",
    sprintf(
      paste(
        "None of the %s URLs carries a <lastmod>. Google uses it when it is",
        "consistently accurate, and Bing treats it as a key recrawl signal,",
        "so leaving it out discards the strongest freshness hint a sitemap",
        "has. Emit the real last-modification time, with a time component,",
        "in ISO 8601. In an RSS feed, use <pubDate> with an RFC 822 date."
      ),
      report_count(n_total)
    ),
    "documented",
    c("google_build", "bing_2025")
  )
}

# A majority-stale `lastmod` corpus. Distinct from
# PROTOCOL_LASTMOD_ALL_IDENTICAL, which looks for dishonest dates; this looks at
# whether the dates are being MAINTAINED.
report_rec_lastmod_stale <- function(urls, now = Sys.time()) {
  dated <- urls$lastmod[!is.na(urls$lastmod)]
  if (length(dated) == 0L) {
    return(NULL)
  }
  age_days <- as.numeric(difftime(now, dated, units = "days"))
  n_stale <- sum(age_days > report_rec_stale_days)
  share <- n_stale / length(dated)
  if (share <= report_rec_stale_fraction) {
    return(NULL)
  }
  report_rec(
    "Most dated URLs have not been touched in over a year",
    sprintf(
      paste(
        "%s of %s dated URLs (%.0f%%) carry a <lastmod> older than %s days;",
        "sitemapr flags a corpus once more than half of them are. If the",
        "content really is that old, nothing is wrong. If it is not, the",
        "dates are stale rather than accurate \u2014 and Bing disregards",
        "<lastmod> entirely once it judges a sitemap's dates dishonest."
      ),
      report_count(n_stale),
      report_count(length(dated)),
      100 * share,
      report_count(report_rec_stale_days)
    ),
    "documented",
    "bing_lastmod"
  )
}

# `priority` / `changefreq` present. Both are advisory, and the two largest
# engines document that they ignore them, so the maintenance cost buys nothing —
# but the fields are legal, so this can only ever be advice, never a finding.
report_rec_advisory_fields <- function(urls) {
  n_priority <- sum(!is.na(urls$priority))
  n_changefreq <- sum(!is.na(urls$changefreq))
  if (n_priority + n_changefreq == 0L) {
    return(NULL)
  }
  report_rec(
    "Consider dropping <priority> and <changefreq>",
    sprintf(
      paste(
        "%s URLs carry <priority> and %s carry <changefreq>. Google and Bing",
        "both state they ignore these fields, so keeping them accurate costs",
        "effort and bytes without affecting crawling. Yandex documents",
        "<priority> as affecting crawl load order, so keep them if Yandex is",
        "a target; otherwise they can go."
      ),
      report_count(n_priority),
      report_count(n_changefreq)
    ),
    "documented",
    c("google_build", "bing_2025")
  )
}

# The worst per-source count against the 50,000-URL bound. Exceeding it is
# already PROTOCOL_URL_COUNT_EXCEEDED; this covers the approach, which no
# finding reports and which is where splitting is still cheap.
report_rec_url_count <- function(urls, sources) {
  if (is.null(sources) || nrow(sources) == 0L) {
    return(NULL)
  }
  keys <- report_source_keys(sources)
  counts <- report_url_counts(urls, keys)
  counts[is.na(counts)] <- 0L
  worst <- max(counts)
  if (worst < report_rec_near_fraction * report_rec_url_limit) {
    return(NULL)
  }
  report_rec(
    "A sitemap is at or near the 50,000-URL limit",
    sprintf(
      paste(
        "%s lists %s URLs \u2014 %.0f%% of the 50,000-URL limit a single",
        "sitemap may carry (sitemapr flags from 80%% of the bound). Split it",
        "into several sitemaps behind a sitemap index; an index may itself",
        "reference up to 50,000 children."
      ),
      keys[which.max(counts)],
      report_count(worst),
      100 * worst / report_rec_url_limit
    ),
    "inherited_protocol",
    "sitemaps_org"
  )
}

# The worst source size against the 50 MB uncompressed bound. Only a source
# whose recorded bytes ARE the uncompressed document counts: for a gzip or tar
# payload the record holds the compressed transfer size, which the bound does
# not apply to.
report_rec_size <- function(sources) {
  if (is.null(sources) || nrow(sources) == 0L) {
    return(NULL)
  }
  measurable <- !(as.character(sources$format) %in% c("gzip", "tar"))
  bytes <- sources$bytes
  bytes[is.na(bytes) | !measurable] <- 0L
  worst <- max(bytes)
  if (worst < report_rec_near_fraction * report_rec_size_limit) {
    return(NULL)
  }
  report_rec(
    "A sitemap is at or near the 50 MB uncompressed limit",
    sprintf(
      paste(
        "%s is %.1f MB uncompressed \u2014 %.0f%% of the 50 MB",
        "(52,428,800-byte) limit for a single sitemap (sitemapr flags from",
        "80%% of the bound). Split it, and serve it gzip-compressed: the",
        "limit applies to the uncompressed document either way."
      ),
      report_source_keys(sources)[which.max(bytes)],
      worst / 1024^2,
      100 * worst / report_rec_size_limit
    ),
    "inherited_protocol",
    "sitemaps_org"
  )
}

# Child sitemaps against the 50,000-per-index bound. NOTE the figure: the
# sibling port's 1,000 has no current source behind it (§12.6).
report_rec_index_children <- function(sources) {
  if (is.null(sources) || nrow(sources) == 0L) {
    return(NULL)
  }
  fmt <- as.character(sources$format)
  n_children <- sum(fmt != "xml-sitemapindex", na.rm = TRUE)
  if (
    !any(fmt == "xml-sitemapindex", na.rm = TRUE) ||
      n_children < report_rec_near_fraction * report_rec_index_child_limit
  ) {
    return(NULL)
  }
  report_rec(
    "This index is at or near the 50,000-child limit",
    sprintf(
      paste(
        "The run expanded %s child sitemaps \u2014 %.0f%% of the 50,000",
        "children a sitemap index may reference (sitemapr flags from 80%% of",
        "the bound). Split the index into several and submit each of them: an",
        "index may not list another index."
      ),
      report_count(n_children),
      100 * n_children / report_rec_index_child_limit
    ),
    "inherited_protocol",
    "sitemaps_org"
  )
}

# Search Console's cap on index FILES per property. Submission scope: it does
# not make a document invalid, so it is rendered only when the run itself is
# past it, and its title says whose cap it is.
report_rec_index_files <- function(sources) {
  if (is.null(sources) || nrow(sources) == 0L) {
    return(NULL)
  }
  n_index <- sum(
    as.character(sources$format) == "xml-sitemapindex",
    na.rm = TRUE
  )
  if (n_index <= report_rec_index_files_limit) {
    return(NULL)
  }
  report_rec(
    "More index files than Search Console accepts per property",
    sprintf(
      paste(
        "This run covers %s sitemap-index files. Google Search Console",
        "accepts at most %s per property \u2014 an operational submission",
        "cap, not a format rule, so the documents stay valid; consolidate",
        "them into fewer indexes before submitting."
      ),
      report_count(n_index),
      report_count(report_rec_index_files_limit)
    ),
    "documented",
    "google_large"
  )
}

# XSD identifies the field within a document, not the ordinal. Pair only
# that document's lastmod field with each retained bad date. Keep the raw
# layer examples, counts and severities in Findings.
report_rec_invalid_dates <- function(findings) {
  invalid <- which(findings$code == "PROTOCOL_LASTMOD_INVALID")
  fields <- findings$subject_ref[findings$code == "SCHEMA_INVALID"]
  # A protocol date alone may come from RSS or Atom. Only prescribe the
  # sitemap format when the matching XSD field establishes that context.
  refs <- findings$subject_ref[invalid]
  bases <- sub("#(entry|index-child):[0-9]+(:[^#]*)?$", "", refs)
  paired <- paste0(bases, "#field:lastmod") %in% fields
  lapply(invalid[paired], function(i) {
    ref <- findings$subject_ref[i]
    value <- findings$evidence[[i]]$excerpt
    report_rec(
      "Correct the lastmod date",
      sprintf(
        paste(
          "%s reports an invalid lastmod value '%s' (%s).",
          "Use the actual modification date in YYYY-MM-DD format or a",
          "W3C date and time with a time zone. Check the day of the month."
        ),
        ref,
        value,
        "SCHEMA_INVALID and PROTOCOL_LASTMOD_INVALID"
      ),
      "documented",
      "sitemaps_org"
    )
  })
}

# Whether validation saw an invalid date on some page entry. The `urls` table
# can't tell, for `read_sitemap()` leaves such a date empty. An index dates its
# child sitemaps, not pages.
report_rec_pages_misdated <- function(findings) {
  if (
    any(
      findings$code == "PROTOCOL_LASTMOD_INVALID" &
        grepl("#entry:[0-9]+$", findings$subject_ref)
    )
  ) {
    return(TRUE)
  }
  checks <- findings_source_checks(findings, findings_first_ruleset(findings))
  index <- checks$source[checks$reason %in% source_check_index_reason]
  any(
    checks$code == "PROTOCOL_LASTMOD_INVALID" &
      checks$state == "fired" &
      !checks$source %in% index
  )
}

# Whether an XML entity kept dates from being read, so that they may be there.
report_rec_dates_hidden <- function(findings) {
  checks <- findings_source_checks(findings, findings_first_ruleset(findings))
  any(
    checks$code == "PROTOCOL_LASTMOD_INVALID" &
      checks$reason %in% evidence_hidden
  )
}

# Every recommendation this run triggers, in a fixed order (freshness first,
# then advisory fields, then the size/count bounds).
report_recommendations <- function(urls, sources, findings = NULL) {
  dates <- report_rec_invalid_dates(findings)
  dated <- report_rec_pages_misdated(findings) ||
    report_rec_dates_hidden(findings)
  recs <- list(
    if (!dated) report_rec_lastmod_absent(urls),
    report_rec_lastmod_stale(urls),
    report_rec_advisory_fields(urls),
    report_rec_url_count(urls, sources),
    report_rec_size(sources),
    report_rec_index_children(sources),
    report_rec_index_files(sources)
  )
  c(dates, recs[!vapply(recs, is.null, logical(1))])
}

# The provenance tag on a recommendation. It reuses the findings section's
# executable/diagnostic split so one vocabulary reads the same way everywhere,
# but never claims a recommendation is a verdict: the tag says how well sourced
# the advice is, and the title attribute spells that out.
report_rec_badge <- function(provenance) {
  htmltools::tags$span(
    class = "smr-badge smr-prov smr-prov-exec",
    title = "The engine or protocol source backing this recommendation.",
    provenance
  )
}

report_rec_sources_block <- function(keys) {
  links <- lapply(keys, function(key) {
    src <- report_rec_source(key)
    htmltools::tags$a(
      href = src$url,
      target = "_blank",
      rel = "noopener noreferrer",
      src$label
    )
  })
  htmltools::tags$div(
    class = "smr-rec-src smr-dim smr-small",
    "Source: ",
    links
  )
}

report_rec_block <- function(rec) {
  htmltools::tags$div(
    class = "smr-rec",
    htmltools::tags$div(
      class = "smr-rec-head",
      htmltools::tags$span(class = "smr-rec-title", rec$title),
      report_rec_badge(rec$provenance)
    ),
    htmltools::tags$p(class = "smr-rec-detail", rec$detail),
    report_rec_sources_block(rec$sources)
  )
}

# `known` says whether the rows of all URLs are at hand. Without them most of
# the advice cannot be given, and none is no praise.
report_recommendations_section <- function(
  urls,
  sources,
  findings = NULL,
  known = TRUE
) {
  recs <- report_recommendations(urls, sources, findings)
  htmltools::tags$section(
    class = "smr-section",
    htmltools::tags$h2("Recommendations"),
    lapply(recs, report_rec_block),
    if (!known) {
      htmltools::tags$p(
        class = "smr-note",
        paste(
          "Advice on dates, on optional fields and on the number of URLs needs",
          "all URLs, which this report does not have."
        )
      )
    } else if (length(recs) == 0L) {
      htmltools::tags$p(
        class = "smr-ok-note",
        "Nothing to recommend: no threshold or advisory field applies."
      )
    }
  )
}
