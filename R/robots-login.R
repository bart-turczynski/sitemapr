# What the robots check leaves out of its requests (seor ADR 0016 §3).
#
# The check asks as a crawler does: robotstxtr sends the caller's User-Agent,
# and no login or other header of the request policy. That answer is the result,
# whatever it is. A login page and a site that shows crawlers something else
# look the same from here, and a guess could hide a site that blocks every
# crawler. There is one exception. Where the site itself answers 401 or 403, and
# root discovery has read that robots.txt with the caller's login or headers,
# the check uses the text it has.
#
# So the result says what was left out: one finding for each site to which
# sitemapr's own requests carry a login or a header, by name and never by value.
#
# The robots context (resolve_robots_context()) keeps `notes` for that, an
# environment with:
#   asked  an entry for each robots.txt that robotstxtr requested, by its
#          address (robots_note_asked())
#   read   what root discovery got from the robots.txt of its site
#          (discovery_robots_read()), if it asked
# What sitemapr's own requests carried to a site is on the call's log
# (log_chain_headers()), which has the inspected pages too.

# Note what each robots.txt in `evidence` answered.
robots_note_asked <- function(context, evidence) {
  if (is.null(context$notes)) {
    return(invisible(NULL))
  }
  for (i in seq_len(nrow(evidence))) {
    context$notes$asked[[evidence$source_id[[i]]]] <- list(
      status = evidence$final_http_status[[i]],
      outcome = evidence$legacy_fetch_outcome[[i]],
      redirects = evidence$redirect_count[[i]],
      body = as.raw(evidence$body[[i]]),
      whole = identical(evidence$evidence_status[[i]], "usable_body"),
      own_copy = FALSE
    )
  }
  invisible(NULL)
}

# `fetched`, the decisions robots_decide_fetched() made, as a list of parts:
# those on a robots.txt that answered 401 or 403 itself are made again on the
# text that discovery read with the caller's login or headers, if it did.
robots_own_copy <- function(fetched, context) {
  read <- context$notes$read
  evidence <- fetched$evidence
  at <- evidence$source_id %in%
    read$id &
    evidence$final_http_status %in% c(401L, 403L) &
    is.element(evidence$redirect_count, 0L)
  if (is.null(read$text) || !any(at)) {
    return(list(fetched))
  }
  robots_rules_supply(context, read$origin, read$text)
  context$notes$asked[[read$id]]$own_copy <- TRUE
  theirs <- fetched$results$source_id %in% read$id
  own <- robots_decide_known(
    fetched$results$url[theirs],
    context$rules[[read$id]],
    context
  )
  if (all(theirs)) {
    return(list(own))
  }
  others <- list(
    results = fetched$results[!theirs, , drop = FALSE],
    evidence = evidence[!at, , drop = FALSE]
  )
  list(others, own)
}

# What root discovery got from `url`, the robots.txt of `origin`: the fetch
# record or condition `answer`, and the decoded `text` of a file it read. `text`
# stays only where it stands for what the caller's login gives: the request
# carried something of theirs, no redirect led to another site, and the answer
# is a whole file that is no web page.
discovery_robots_read <- function(answer, url, origin, policy, text = NULL) {
  failed <- inherits(answer, "condition")
  at_home <- answer_at_home(answer, url)
  sent <- policy_headers_for(policy, url)
  whole <- !failed &&
    is.na(answer$error_class) &&
    !isTRUE(answer$status == 206L)
  usable <- whole &&
    at_home &&
    length(sent) > 0L &&
    answer$format %in% c("text", "empty")
  list(
    id = url,
    origin = origin,
    status = if (failed) NA_integer_ else as.integer(answer$status),
    cnd = if (failed) answer,
    at_home = at_home,
    sent = sent,
    whole = whole,
    body = if (!failed) attr(answer, "body"),
    text = if (usable) text
  )
}

# Did the chain of `answer`, a fetch record or a condition, stay on the site of
# `url`, where it started? Another site gets no login (ADR-013 §6).
answer_at_home <- function(answer, url) {
  urls <- if (inherits(answer, "condition")) {
    unlist(lapply(answer$hops, function(hop) c(hop$url, hop$location)))
  } else {
    unlist(answer$redirect_chain)
  }
  all(vapply(urls[!is.na(urls)], fetch_same_origin, NA, url))
}

# The names of what `policy` adds to a request that starts at `url`: its login
# and its headers, without the User-Agent, which the robots check sends too.
policy_headers_for <- function(policy, url) {
  sent <- names(fetch_request_plan(policy, url)$headers)
  if (is.null(sent)) character() else sent
}

# ---- the finding -------------------------------------------------------------

# One row for each site whose robots.txt was requested without what sitemapr's
# own requests there carried.
robots_held_back_rows <- function(run) {
  notes <- run$checks$robots_ctx$notes
  log <- run$policy$held_back
  asked <- notes$asked
  read <- notes$read
  ids <- sort(as.character(names(asked)), method = "radix")
  sites <- vapply(ids, url_site, "", USE.NAMES = FALSE)
  headers <- lapply(sites, function(site) log$sent[[site]])
  at <- which(lengths(headers) > 0L)
  data.frame(
    site = sites[at],
    headers = vapply(headers[at], toString, ""),
    message = vapply(
      at,
      function(i) {
        id <- ids[[i]]
        robots_held_back_message(
          sites[[i]],
          headers[[i]],
          asked[[id]],
          if (identical(read$id, id)) read,
          own = sites[[i]] %in% log$own
        )
      },
      ""
    )
  )
}

# `own` is whether the caller named the site, so that it gets their login. The
# advice would send it there, and any other site is the choice of whoever wrote
# the sitemap or the redirect.
robots_held_back_message <- function(site, headers, asked, read, own) {
  parts <- c(
    sprintf(
      paste(
        "The robots check asked for robots.txt of %s as a crawler does,",
        "without %s of the request policy, which sitemapr sent with its own",
        "requests to that site."
      ),
      site,
      paste0("'", headers, "'", collapse = ", ")
    ),
    if (asked$own_copy) {
      sprintf(
        paste(
          "It got HTTP %d, so it used the file that the search for sitemaps",
          "had read with them."
        ),
        asked$status
      )
    } else if (is.null(read)) {
      if (own) {
        sprintf(
          paste(
            "To read the file with them too, call audit_sitemap(\"%s\",",
            "from = \"root\", checks = \"robots\", policy = <the policy>)."
          ),
          site
        )
      }
    } else {
      robots_compare_reads(asked, read)
    }
  )
  paste(parts, collapse = " ")
}

# What the search for sitemaps got from the same robots.txt with the login. The
# check goes by its own answer, so where the two differ this says how to check
# by the other.
robots_compare_reads <- function(asked, read) {
  # A redirect that was not followed, such as one that was refused, is no
  # answer.
  asked$status[asked$status %in% 300:399] <- NA
  read$status[read$status %in% 300:399] <- NA
  got <- function(status) {
    if (is.na(status)) "no answer" else sprintf("HTTP %d", status)
  }
  same_status <- identical(read$status, asked$status)
  if (same_status && !(asked$whole && read$whole)) {
    return(sprintf(
      "It got %s, as did the search for sitemaps with them.",
      got(asked$status)
    ))
  }
  if (same_status && identical(asked$body, read$body)) {
    return("The search for sitemaps got the same file with them.")
  }
  parts <- c(
    if (same_status) {
      "The search for sitemaps got a different file with them."
    } else {
      sprintf(
        "It got %s, and the search for sitemaps got %s with them.",
        got(asked$status),
        got(read$status)
      )
    },
    "The check goes by what it got itself.",
    # Any other answer has a verdict of its own, such as undetermined.
    if (asked$whole) {
      "If that is a login page, it has no rules, and every URL is allowed."
    },
    if (read$whole) "To check by the other, pass its text as `robots_txt`."
  )
  paste(parts, collapse = " ")
}

robots_held_back_findings <- function(run) {
  rows <- robots_held_back_rows(run)
  build_findings(
    layer = "robots",
    code = "ROBOTS_HEADER_HELD_BACK",
    severity = "info",
    subject_type = "report",
    subject_ref = paste0(rows$site, "#report:robots-headers", recycle0 = TRUE),
    message = rows$message,
    excerpt = rows$headers
  )
}
