# Scope policy for page URLs, including engine and submission context.

# The active engine name for the (a) page-scope evaluator: the baseline
# `sitemaps.org` when no engine overlay is active (`ruleset` NULL).
loc_scope_engine <- function(ruleset) {
  if (is.null(ruleset)) "sitemaps.org" else ruleset$ruleset
}

# (c) authority-evidence evaluator (sitemap-spec §12.2c): does the source's
# structured authority_evidence establish cross-site page authority under this
# ruleset? Per-source. google accepts a Search-Console-verified property or an
# exact target-host robots.txt reference; bing NEVER establishes a current
# cross-site exception (the 2008 robots.txt cross-domain workflow is a
# documentation_gap - not restated, so not invented); yandex documents none.
# The sitemaps.org cross-submit branch is documented but dormant: the baseline
# entry point resolves to a NULL spec that threads no context.
loc_authority_established <- function(ruleset) {
  if (is.null(ruleset)) {
    return(FALSE)
  }
  ev <- ruleset$context$authority_evidence
  switch(
    ruleset$ruleset,
    google = (identical(
      ruleset$context$submission_channel,
      "search_console_api"
    ) &&
      identical(ev, "verified_property_set")) ||
      identical(ev, "target_host_robots_reference"),
    sitemaps.org = ev %in%
      c("target_host_robots_reference", "same_location_default"),
    FALSE
  )
}

# Does established (c) authority cover each page (the §12.2c combining rule)?
# verified_property_set covers only pages in one of the bound properties
# (context$property_scope, property_covers()). A target-host robots.txt
# reference covers pages on another site than `own`, that of the sitemap: it is
# how Google and sitemaps.org let a sitemap be on another host than its pages,
# and neither says that it lifts the directory rule on the sitemap's own site
# (#121). The context does not say which robots.txt it is, so every other site
# counts; robots_cross_submission() tells the caller. A same-location default
# proves nothing about another site. Returns a logical vector with one value for
# each row of `parsed`, the pages.
loc_authority_covers <- function(ruleset, parsed, own) {
  n <- nrow(parsed)
  if (!loc_authority_established(ruleset)) {
    return(rep(FALSE, n))
  }
  ev <- ruleset$context$authority_evidence
  if (identical(ev, "verified_property_set")) {
    return(property_covers(ruleset$context$property_scope, parsed))
  }
  if (identical(ev, "target_host_robots_reference")) {
    return(url_origin(parsed) != own)
  }
  rep(FALSE, n)
}

# Per-ruleset (a) sitemap -> listed-page scope evaluator (sitemap-spec §12.2a)
# with the (a)+(c) combining rule (§12.2c). Baseline / bing / yandex enforce the
# same mechanics: same authority (scheme+host+port) AND same-or-lower directory.
# google waives the directory dimension under the Search Console API. The (c)
# authority result then GOVERNS: a hard out-of-scope is suppressed to
# engine-accepted for any page that is covered by established authority
# (verified cross-submission, or for another site than the sitemap's a
# target-host robots.txt reference); absent authority evidence, the
# out-of-scope finding stands.
loc_out_of_scope <- function(parsed, path, applies, self, ruleset) {
  out <- rep(FALSE, length(path))
  if (is.na(self$authority)) {
    return(out)
  }
  auth <- url_origin(parsed)
  host_ok <- auth == self$authority
  dir_ok <- startsWith(path, self$directory)
  waive_dir <- identical(loc_scope_engine(ruleset), "google") &&
    identical(ruleset$context$submission_channel, "search_console_api")
  in_scope <- if (waive_dir) host_ok else host_ok & dir_ok
  oos <- applies & !(!is.na(in_scope) & in_scope)
  oos & !loc_authority_covers(ruleset, parsed, self$authority)
}

# How `parsed`, the pages out of the scope of the sitemap at `sitemap_url`,
# differ from it (#154): a flag for each of scheme, host, port and folder, with
# the values behind it. The default ports of two schemes are no difference of
# their own. These are facts and not verdicts, so they are the same for each
# ruleset: one that is checked alone has the text of a run of them all.
loc_scope_differs <- function(parsed, sitemap_url) {
  own <- parse_url_adapter(sitemap_url)
  folder <- loc_directory_prefix(own$path)
  port <- function(x) {
    ifelse(is.na(x$port), url_default_ports[x$scheme], x$port)
  }
  values <- function(x) list(scheme = x$scheme, host = x$host, port = port(x))
  list(
    sitemap_url = sitemap_url,
    page = values(parsed),
    own = values(own),
    own_folder = folder,
    scheme = parsed$scheme != own$scheme,
    host = parsed$host != own$host,
    port = port(parsed) != port(own) & !(is.na(parsed$port) & is.na(own$port)),
    folder = is.na(parsed$path) | !startsWith(parsed$path, folder)
  )
}

# What of a page is not that of its sitemap, all in one text. Takes what
# loc_scope_differs() gives.
loc_scope_reason <- function(scope) {
  parts <- lapply(c("scheme", "host", "port"), function(part) {
    said <- sprintf(
      "its %s is %s, not %s",
      part,
      scope$page[[part]],
      scope$own[[part]]
    )
    ifelse(scope[[part]], said, "")
  })
  folder <- sprintf(
    "it is not in the sitemap's folder, %s, or below it",
    scope$own_folder
  )
  join_texts(c(parts, list(ifelse(scope$folder, folder, ""))), "; ")
}

# Several vectors of texts as one, `sep` between those that are not empty.
join_texts <- function(parts, sep) {
  Reduce(
    function(x, y) paste0(x, ifelse(nzchar(x) & nzchar(y), sep, ""), y),
    parts
  )
}

# What helps each page, by what differs. For a page of another host the scheme,
# the port and the folder depend on where it gets listed. Google's exceptions
# are those of loc_authority_covers() and loc_out_of_scope().
loc_scope_hint <- function(scope) {
  when <- function(at, ...) ifelse(at, paste(...), "")
  other <- scope$host
  site <- scope$scheme | scope$host | scope$port
  join_texts(
    list(
      when(
        other,
        "If the sitemap's host has this page as well, list its address there.",
        "If not, list the page in a sitemap on its own host."
      ),
      when(
        other & scope$folder,
        "Put that sitemap in the page's folder or in one above it."
      ),
      when(
        scope$scheme & !other,
        "Use https for the sitemap and for its pages."
      ),
      when(
        scope$port & !other,
        "Use the same port for the sitemap and for its pages."
      ),
      when(
        scope$folder & !other,
        "Move the sitemap to the page's folder or to one above it, such as the",
        "site's root folder."
      ),
      ifelse(
        site,
        paste(
          "Google may take the page as it is if you submit the sitemap in",
          "Search Console and the page's site is verified there, or if the",
          "robots.txt of the page's site names the sitemap."
        ),
        paste(
          "Google may take the page as it is if you submit the sitemap in",
          "Search Console."
        )
      ),
      when(
        site & scope$folder,
        "The folder doesn't matter to Google for a sitemap submitted in Search",
        "Console."
      )
    ),
    " "
  )
}
