# The request policy's headers that a call kept from a site (#115).
#
# What a caller adds with `headers` goes to the site they named, or to every
# site in a file they supplied. Any other site a call reaches, through a
# redirect, an index, a robots.txt or a listed page, gets the headers named in
# `carry` alone (fetch_request_plan(), and ssrfr on a redirect). A server that
# misses one may answer with an error, so the result says what was held back:
# the NAME of each header and the site, once per call. No value of a header may
# get into a result, a message or a log. Credentials are not mentioned, as
# `carry` cannot send them.
#
# source_run() and the tree functions give their policy a log, `held_back`.
# fetch_chain() notes there the site of each hop that answered, also when a
# later hop fails. A child fetched ahead has a log of its own until it is used,
# since one that is never used is not part of the result (ADR-008).

held_back_log <- function(policy) {
  policy$held_back <- list2env(
    list(sites = character()),
    parent = emptyenv()
  )
  policy
}

# The names of the headers that only the caller's own site gets. The User-Agent
# goes everywhere, and an empty header nowhere.
held_back_headers <- function(policy) {
  names <- names(policy$headers)[lengths(policy$headers) > 0L]
  lower <- ascii_lower(names)
  sent <- c(credential_headers, "user-agent", ascii_lower(policy$carry))
  names[!lower %in% sent & !duplicated(lower)]
}

# The headers that `url`, a hop that answered, was not sent, as it is not on
# the site the policy is for: its pinned origin, or `home` without one. Notes
# the site in the call's log.
note_held_back <- function(policy, url, home) {
  headers <- held_back_headers(policy)
  if (!is.null(policy$origin_url)) {
    home <- policy$origin_url
  }
  if (length(headers) == 0L || fetch_same_origin(url, home)) {
    return(character())
  }
  parsed <- parse_url_adapter(url)
  if (!is.na(parsed$host)) {
    add_held_back_sites(policy, ascii_lower(url_origin(parsed)))
  }
  headers
}

add_held_back_sites <- function(policy, sites) {
  log <- policy$held_back
  if (!is.null(log)) {
    log$sites <- union(log$sites, sites)
  }
}

# One row for each header and site, in an order that does not depend on when
# they were fetched.
held_back_rows <- function(policy) {
  sites <- sort(policy$held_back$sites, method = "radix")
  headers <- held_back_headers(policy)
  rows <- data.frame(
    header = rep(headers, times = length(sites)),
    site = rep(sites, each = length(headers))
  )
  rows$message <- sprintf(
    paste(
      "The header '%s' of the request policy was held back where another site",
      "led to %s. To send it there as well, name it in `carry` of",
      "request_policy()."
    ),
    rows$header,
    rows$site
  )
  rows
}

held_back_problems <- function(policy) {
  rows <- held_back_rows(policy)
  parse_problems("info", "fetch", rows$site, rows$message)
}

# `findings` with those of a run. It is about the run, like a budget, and no
# fault of a sitemap.
add_held_back_findings <- function(findings, run) {
  rows <- held_back_rows(run$policy)
  if (nrow(rows) == 0L) {
    return(findings)
  }
  held <- build_findings(
    layer = "fetch",
    code = "FETCH_HEADER_HELD_BACK",
    severity = "info",
    subject_type = "report",
    subject_ref = paste0(rows$site, "#report:held-back-headers"),
    message = rows$message,
    excerpt = rows$header
  )
  ruleset <- run$checks$ruleset
  held <- assemble_findings(list(held), run$checks$mode, ruleset)
  combine_findings_contracts(list(findings, held), ruleset)
}

# `tree` with the problems of its call, for problems(). A tree has no column
# for what is not about one of its sitemaps.
tree_with_problems <- function(tree, policy) {
  problems <- held_back_problems(policy)
  if (nrow(problems) > 0L) {
    attr(tree, "problems") <- problems
  }
  tree
}
