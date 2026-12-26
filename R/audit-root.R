# audit_sitemap(from = "root"): discovery findings (ADR-012; SITE-utjicjfu,
# SITE-zczpxmow).
#
# sitemap_tree(from = "root") explains discovery as a tree but returns no
# findings, so a consumer that reads only findings never saw a robots-declared
# sitemap that fails. Root mode runs the same discovery, then audits each
# qualifying candidate through the single-pass audit path, reusing the fetch
# record discovery already made (no second request for the root document).
#
#   robots-declared candidate  always audited when accepted; a rejected one
#                              (non-2xx, unreachable, blocked) is FETCH_FAILED.
#                              Its source-level findings name the robots.txt.
#   guessed-only candidate     audited only when its body is a recognized
#                              sitemap format (audit_guess_qualifies()); a soft
#                              404 HTML page, a wrong root or a non-2xx stays a
#                              tree row with no finding (spec §9).
#   cross-host declaration     DISCOVERY_ROBOTS_SITEMAP_CROSS_HOST (info),
#                              whether or not the declared sitemap works.
#
# Reused internals (do NOT reimplement here):
#   discover_candidates()  R/discovery.R       candidate fetch + classification
#   open_source()          R/resolve-source.R  the document of a candidate
#   audit_one_source()     R/audit-pipeline.R  its rows and findings
#   sitemap_tree_rows()    R/sitemap-tree.R    the tree column contract

# Does a guessed-only candidate's body look like a sitemap? Recognition, not
# validity: a corrupt gzip stream or a malformed urlset still qualifies, so a
# broken sitemap at a guessed path is reported rather than silently dropped. A
# text body qualifies only when one of its `lines` is an absolute http(s) URL,
# so a plain "Not found" page does not become a text sitemap. `format` is what
# the body sniffs as.
audit_guess_qualifies <- function(format, lines) {
  if (format %in% c("gzip", "xml-urlset", "xml-sitemapindex", "feed")) {
    return(TRUE)
  }
  identical(format, "text") &&
    any(grepl("^\\s*https?://\\S+\\s*$", lines, perl = TRUE))
}

# Where a declaration came from, as findings name it: the robots.txt it was
# read from, after any redirect, or the caller's supplied text.
audit_robots_source <- function(robots_url, origin, robots_txt) {
  if (!is.null(robots_txt)) {
    return("supplied robots_txt")
  }
  if (is.na(robots_url)) robots_txt_url(origin) else robots_url
}

# The host of an absolute URL in the site-entrypoint normal form (IDNA, then
# lower-cased, as create_source_records() spells an origin), so two spellings
# of one host compare equal; NA when it does not parse.
audit_url_host <- function(url) {
  origin <- tryCatch(
    create_source_records(url, as = "site")$normalized_url[[1L]],
    sitemapr_input_parse_error = function(e) NA_character_
  )
  if (is.na(origin)) {
    return(NA_character_)
  }
  host <- parse_url_adapter(origin)$host[[1L]]
  if (is.na(host)) NA_character_ else host
}

# DISCOVERY_ROBOTS_SITEMAP_CROSS_HOST for one declared sitemap, or NULL when it
# is on the robots.txt's own host. sitemaps.org accepts a cross-host sitemap
# with proof of ownership, and a robots.txt reference is that proof, so this is
# evidence for the reader, not a defect.
audit_cross_host_finding <- function(url, site_host, declared_in) {
  host <- audit_url_host(url)
  if (is.na(host) || is.na(site_host) || identical(host, site_host)) {
    return(NULL)
  }
  build_findings(
    code = "DISCOVERY_ROBOTS_SITEMAP_CROSS_HOST",
    severity = "info",
    layer = "discovery",
    subject_type = "source",
    subject_ref = sitemap_subject_ref(url),
    message = sprintf(
      paste0(
        "Sitemap %s is on host %s, but it is declared in %s for host %s. ",
        "sitemaps.org accepts a cross-host sitemap when the robots.txt ",
        "declares it."
      ),
      url,
      host,
      declared_in,
      site_host
    ),
    excerpt = sprintf(
      "%s declares %s (sitemap host %s, robots.txt host %s)",
      declared_in,
      url,
      host,
      site_host
    )
  )
}

# The fetch finding for a robots-declared sitemap discovery rejected: the code a
# submitted sitemap would get for the same outcome (fetch_failure_code()), so a
# timeout is FETCH_TIMEOUT, too many redirects FETCH_REDIRECT_LIMIT, an SSRF
# refusal FETCH_SSRF_BLOCKED, and a non-2xx status or an unreachable host
# FETCH_FAILED, all in the fetch layer. The robots provenance rides in the
# message and the evidence excerpt.
audit_declared_fetch_finding <- function(
  url,
  reason,
  http_status,
  declared,
  cnd = NULL
) {
  why <- failed_fetch_reason(reason, http_status, cnd)
  code <- fetch_failure_code(cnd)
  build_findings(
    code = code,
    severity = fetch_failure_severity(code),
    layer = "fetch",
    subject_type = "source",
    subject_ref = sitemap_subject_ref(url),
    message = sprintf(
      "Sitemap %s, declared in %s, could not be fetched: %s.",
      url,
      declared,
      why
    ),
    excerpt = sprintf("%s declares %s (%s)", declared, url, why),
    reason_code = fetch_reason_code(cnd)
  )
}

# Why discovery got nothing from an address, for a message: a refusal with its
# code, a status, or how the request failed.
failed_fetch_reason <- function(reason, http_status, cnd) {
  if (fetch_policy_refusal(cnd)) {
    return(sprintf("refused (%s)", fetch_refusal_text(cnd)))
  }
  if (!is.na(http_status)) {
    return(sprintf("HTTP %d", http_status))
  }
  if (is.null(cnd)) {
    reason
  } else {
    sprintf("%s (%s)", reason, conditionMessage(cnd))
  }
}

# Name the robots.txt in the source-level findings on a declared sitemap
# (fetch, classification, decompression), so a failure read from the findings
# alone says where the sitemap was declared. Per-entry and protocol findings
# keep their messages: they are about the document, not about how it was found.
# `declared` maps each subject ref robots.txt declares to the robots.txt that
# declares it (audit_declared_refs()). Every row on a declared subject is
# attributed, whichever audited source produced it: a declared sitemap that a
# declared index also lists gets the same row from both, so findings_dedup()
# keeps one, with its robots.txt named (SITE-eycxhdkj).
audit_attribute_robots <- function(findings, declared) {
  hit <- findings$subject_type == "source" &
    findings$layer %in% c("fetch", "classification", "decompression") &
    findings$subject_ref %in% names(declared)
  if (any(hit)) {
    findings$message[hit] <- paste0(
      findings$message[hit],
      sprintf(" (Declared in %s.)", declared[findings$subject_ref[hit]])
    )
  }
  findings
}

# A declared sitemap's subject refs (ref -> robots.txt). `urls` holds every
# spelling the audit may have used for the sitemap: the declared URL, its
# normalized form and the post-redirect URL. A ref that two candidates declare
# is looked up by name, so its first robots.txt is the one named.
audit_declared_refs <- function(urls, declared_in) {
  # A transport failure leaves discovery without a final URL.
  urls <- urls[!is.na(urls)]
  refs <- vapply(urls, sitemap_subject_ref, character(1L), USE.NAMES = FALSE)
  stats::setNames(rep(declared_in, length(refs)), refs)
}

# How many pages a resolved source lists, NA for one that cannot be read
# (as sitemap_tree_expansions() counts them).
source_page_count <- function(src) {
  decoded <- src$decoded
  if (is.null(decoded$kind) || !is.null(decoded$failure)) {
    return(NA_integer_)
  }
  as.integer(count_pages(decoded))
}

audit_sitemap_root <- function(
  x,
  run,
  use_robots,
  use_known_paths,
  robots_txt
) {
  record <- audit_root_record(x)
  origin <- record$normalized_url[[1L]]
  site <- list(
    origin = origin,
    host = audit_url_host(origin),
    robots_txt = robots_txt
  )
  # Every source of this call is pinned to the site, not to its own origin.
  run$policy <- request_policy_pin(run$policy, record)
  # A supplied robots.txt stands for the one of the site in the "robots" check.
  if (!is.null(robots_txt) && !is.null(run$checks$robots_ctx)) {
    robots_rules_supply(run$checks$robots_ctx, origin, robots_txt)
  }

  found <- with_phase(
    "discover",
    origin,
    discover_site(x, run, use_robots, use_known_paths, robots_txt)
  )
  notes <- run$checks$robots_ctx$notes
  if (!is.null(notes)) {
    notes$read <- found$read
  }
  disc <- found$disc
  # Keep the advertised URLs in the tree. Use the same safe references
  # as index expansion for findings, attribution and source evidence.
  refs <- disc$candidate_url
  for (i in which(!is.na(disc$reason_code))) {
    refs[i] <- refused_source_ref(refs[i])
  }
  audited <- lapply(seq_len(nrow(disc)), function(i) {
    audit_candidate(discovered_candidate(disc, refs, i), run, site)
  })
  joined <- join_candidates(audited)
  unread <- if (
    length(joined$outs) == 0L && !any(disc$provenance == "robots")
  ) {
    unread_site_finding(found, origin, run$policy)
  }
  if (!is.null(unread)) {
    joined$own <- c(joined$own, list(unread))
  }
  rulesets <- run$checks$rulesets
  combined <- audit_combine_outputs(joined$outs, rulesets)
  manifest <- audit_discovery_manifest(
    disc,
    refs,
    origin,
    robots = found$robots,
    supplied = !is.null(robots_txt),
    full = found$full,
    read = length(joined$outs),
    unread = unread$code
  )
  # Discovery's own part is the same under every ruleset.
  own <- each_ruleset(rulesets, function(ruleset, name) {
    findings <- assemble_findings(joined$own, run$checks$mode, ruleset)
    names(manifest$rulesets) <- name
    run_manifest_stamp(findings, manifest)
  })
  combined$findings <- combine_views(list(combined$findings, own), rulesets)
  base <- sitemap_tree_rows(
    depth = 0L,
    parent_sitemap = NA_character_,
    sitemap_url = disc$candidate_url,
    page_count = vapply(audited, `[[`, NA_integer_, "page_count"),
    gzip = vapply(audited, `[[`, NA, "gzip"),
    status = disc$status,
    reason = disc$reason,
    reason_code = disc$reason_code,
    provenance = disc$provenance
  )
  combined$tree <- audit_combine_trees(list(base, combined$tree))
  combined
}

# Why an audit from the root of a site read no sitemap at all, as a finding on
# the site. NULL where the site answered and has none: robots.txt was read, or
# is not there, and so is some usual address (spec §9).
unread_site_finding <- function(found, origin, policy) {
  failed <- unread_site_request(found)
  if (is.null(failed)) {
    return(NULL)
  }
  code <- fetch_failure_code(failed$cnd)
  reason <- unread_reason(failed$cnd)
  why <- failed_fetch_reason(reason, failed$status, failed$cnd)
  build_findings(
    code = code,
    severity = fetch_failure_severity(code),
    layer = "fetch",
    subject_type = "source",
    subject_ref = sitemap_subject_ref(origin),
    message = paste(
      c(
        sprintf(
          "No sitemap of %s could be read. The request for %s: %s.",
          origin,
          failed$url,
          why
        ),
        login_sent_message(failed, policy)
      ),
      collapse = " "
    ),
    excerpt = sprintf("%s (%s)", failed$url, why),
    reason_code = fetch_reason_code(failed$cnd)
  )
}

# The request that kept discovery from a site: the one for robots.txt, which
# may name sitemaps anywhere, or else the first one for a usual address when
# none of these was answered. NULL without either.
unread_site_request <- function(found) {
  answered <- function(status) {
    !is.na(status) & (status %in% c(404L, 410L) | status %/% 100L == 2L)
  }
  read <- found$read
  if (!is.null(read) && !answered(read$status)) {
    return(list(
      url = read$id,
      status = read$status,
      cnd = read$cnd,
      at_home = read$at_home
    ))
  }
  disc <- found$disc
  if (nrow(disc) == 0L || any(answered(disc$http_status))) {
    return(NULL)
  }
  url <- disc$candidate_url[[1L]]
  cnd <- attr(disc, "conditions")[[1L]]
  answer <- if (is.null(cnd)) attr(disc, "records")[[1L]] else cnd
  list(
    url = url,
    status = disc$http_status[[1L]],
    cnd = cnd,
    at_home = answer_at_home(answer, url)
  )
}

# Whether the failed request to the site had the caller's login and headers, or
# NULL where that does not matter: a refused address and a dead one got nothing.
login_sent_message <- function(failed, policy) {
  if (fetch_policy_refusal(failed$cnd)) {
    return(NULL)
  }
  names <- policy_headers_for(policy, failed$url)
  if (!failed$at_home) {
    # The other site got those in `carry`.
    names <- names[!ascii_lower(names) %in% ascii_lower(policy$carry)]
  }
  if (length(names) == 0L) {
    asks <- failed$at_home && failed$status %in% c(401L, 403L)
    return(if (asks) "It carried no login.")
  }
  if (is.na(failed$status) && length(failed$cnd$hops) == 0L) {
    # Nothing answered, so nobody knows whether anything was sent.
    return(NULL)
  }
  names <- paste0("'", names, "'", collapse = ", ")
  if (failed$at_home) {
    return(sprintf("It carried %s of the request policy.", names))
  }
  sprintf(
    "A redirect led to another site, which does not get %s of the %s.",
    names,
    "request policy"
  )
}

audit_root_record <- function(x) {
  if (!is.character(x) || length(x) != 1L || is.na(x) || !nzchar(x)) {
    abort(
      "With `from = \"root\"`, `x` must be a single site-root URL.",
      class = "sitemapr_bad_input",
      call = rlang::caller_env()
    )
  }
  create_source_records(x, as = "site")
}

# Discovery for one site:
#   disc    the candidates, from discover_candidates()
#   robots  what became of robots.txt, "off" when it was not asked for
#   read    what its request got (discovery_robots_read()), NULL without one
#   full    did discovery stop at its candidate ceiling?
discover_site <- function(x, run, use_robots, use_known_paths, robots_txt) {
  bound <- discovery_limits()
  noted <- run$evidence
  if (is.null(noted)) {
    noted <- new.env(parent = emptyenv())
  }
  disc <- discover_candidates(
    x,
    limits = bound,
    user_agent = run$user_agent,
    net_limits = run$limits,
    policy = run$policy,
    use_known_paths = use_known_paths,
    use_robots = use_robots,
    throttle_state = run$throttle_state,
    robots_txt = robots_txt,
    evidence = noted
  )
  full <- nrow(disc) >= bound$max_candidates
  fetched_robots <- use_robots && is.null(robots_txt)
  note_discovery_coverage(run$evidence, disc, full, fetched_robots)
  list(
    disc = disc,
    robots = if (use_robots) noted$robots else "off",
    read = noted$robots_read,
    full = full
  )
}

# How complete discovery was, for audit_sitemap(coverage = TRUE). At the
# candidate ceiling we cannot rule out a dropped declaration or guess. A failed
# robots read can also look like no declarations.
note_discovery_coverage <- function(evidence, disc, full, fetched_robots) {
  if (is.null(evidence) || identical(evidence$discovery, "partial")) {
    return(invisible(NULL))
  }
  evidence$discovery <- if (full) {
    "at-limit"
  } else if (fetched_robots && !"robots" %in% disc$provenance) {
    "unknown"
  } else {
    "complete"
  }
  invisible(NULL)
}

# Candidate `i`, with its fetch record or the condition that ended the fetch,
# and `ref`, the safe reference to it.
discovered_candidate <- function(disc, refs, i) {
  c(
    as.list(disc[i, ]),
    list(
      ref = refs[[i]],
      rec = attr(disc, "records")[[i]],
      cnd = attr(disc, "conditions")[[i]]
    )
  )
}

# What an audit makes of one candidate:
#   gzip, page_count  its row of the tree
#   refs              the subject refs that its declaration covers
#   own               discovery's findings on it
#   out               its audit, where it has one
# A function of its own, so that its document is let go of before the next
# candidate is read.
audit_candidate <- function(candidate, run, site) {
  rec <- candidate$rec
  accepted <- identical(candidate$status, "accepted")
  done <- list(
    page_count = NA_integer_,
    gzip = if (is.null(rec)) NA else identical(rec$format, "gzip")
  )
  source <- create_source_records(candidate$candidate_url, as = "sitemap")
  declared <- identical(candidate$provenance, "robots")
  if (declared) {
    done <- c(done, audit_declaration(candidate, source, site))
  }
  if (!accepted) {
    return(done)
  }
  src <- open_source(source, run, rec)
  done$page_count <- source_page_count(src)
  if (declared || audit_guess_qualifies(rec$format, src$decoded$lines)) {
    out <- among_several(audit_one_source(source, run, src))
    out$tree <- reparent_tree(
      out$tree,
      candidate$final_url,
      candidate$ref
    )
    done$out <- out
  }
  done
}

# What a robots.txt declaration of a candidate gives: the refs it covers, and
# discovery's own findings on it.
audit_declaration <- function(candidate, source, site) {
  robots_url <- candidate$robots_url
  declared_in <- audit_robots_source(robots_url, site$origin, site$robots_txt)
  # The robots.txt's own host, after any redirect (apex to www): the
  # declaration is cross-host only against the file that made it.
  robots_host <- site$host
  if (!is.na(robots_url)) {
    robots_host <- audit_url_host(robots_url)
  }
  list(
    # Even a rejected declaration can be reported through an index. Dedup
    # keeps that child's fetch finding, so it needs the declaration too.
    refs = audit_declared_refs(
      c(candidate$ref, source$normalized_url[[1L]], candidate$final_url),
      declared_in
    ),
    own = list(
      audit_cross_host_finding(candidate$ref, robots_host, declared_in),
      if (!identical(candidate$status, "accepted")) {
        audit_declared_fetch_finding(
          candidate$ref,
          candidate$reason,
          candidate$http_status,
          declared_in,
          cnd = candidate$cnd
        )
      }
    )
  )
}

# The audits of the candidates that have one (`outs`), and discovery's `own`
# findings on all of them.
join_candidates <- function(audited) {
  field <- function(name) {
    Filter(Negate(is.null), lapply(audited, `[[`, name))
  }
  declared <- do.call(c, field("refs"))
  # Attribute once every source is audited, before the outputs are combined
  # and deduplicated: an index audited first lists a child declared later.
  outs <- lapply(field("out"), function(out) {
    out$findings <- lapply(out$findings, audit_attribute_robots, declared)
    out
  })
  list(outs = outs, own = Filter(Negate(is.null), do.call(c, field("own"))))
}

# What discovery itself checked. `robots` is what became of robots.txt
# (discovery_evidence()). The `discovery` layer keeps its documented meaning
# (ADR-012 §7): robots.txt was `supplied`, or fetched and declares a sitemap.
# A declared sitemap discovery rejected was never read, so its page checks
# are blocked. `unread` is the code of unread_site_finding(), if there is one.
audit_discovery_manifest <- function(
  disc,
  refs,
  origin,
  robots,
  supplied,
  full,
  read,
  unread = NULL
) {
  declared <- any(disc$provenance == "robots")
  rejected <- which(disc$provenance == "robots" & disc$status != "accepted")
  # An answer such as 403 or 404 is one, and says that no sitemap is served.
  unanswered <- disc$provenance != "robots" &
    (disc$reason %in%
      c("unreachable", "undecodable") |
      disc$http_status %in% c(408L, 429L, 500:599))
  conditions <- attr(disc, "conditions")
  checks <- lapply(rejected, function(i) {
    source_check_rows(refs[i], "blocked", disc$reason[i], FALSE)
  })
  run_manifest(
    checks = do.call(rbind, checks),
    evidence = discovery_evidence(
      origin,
      robots = robots,
      declared = declared,
      full = full,
      empty = read == 0L && !declared,
      rejected = refs[rejected],
      codes = vapply(conditions[rejected], fetch_failure_code, ""),
      unanswered = refs[unanswered],
      unread = unread
    ),
    layers = if (supplied || declared) "discovery" else character(0)
  )
}
