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
# A chain keeps the site of each hop that answered, also when a later hop fails,
# and fetch_chain_outcome() notes them there. So a child that was fetched ahead
# and never used is not part of the result (ADR-008).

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

# The `headers` that `url`, a hop that answered, was not sent: those of the
# policy that its request `carried` not. That is another site than the policy is
# for, or the same one after its chain was on another, as ssrfr then drops them
# for good (#123). With the `site` for the call's log.
held_back_at <- function(policy, url, carried) {
  headers <- held_back_headers(policy)
  headers <- headers[!ascii_lower(headers) %in% ascii_lower(carried)]
  if (length(headers) == 0L) {
    return(NULL)
  }
  parsed <- parse_url_adapter(url)
  list(
    headers = headers,
    site = if (!is.na(parsed$host)) ascii_lower(url_origin(parsed))
  )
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
      "led to %s. If it is no secret, you can name it in `carry` of",
      "request_policy(), which sends it to every site a call reaches."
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

# `findings` under `ruleset` with those of a run. It is about the run, like a
# budget, and no fault of a sitemap.
add_held_back_findings <- function(findings, run, ruleset = NULL) {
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
