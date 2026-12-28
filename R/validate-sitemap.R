# validate_sitemap() entry point (Layer F; architecture.md §3, PRD §1).
#
# The public validation entry point and the Layer F integration site. It reads a
# single source (a sitemap URL or a local file), runs every finding-producer
# over it (Layer C schema, Layer D protocol, classification, index-expansion),
# and hands the producer parts to the F.1 assembler core
# `assemble_findings(parts, mode)`, which row-binds them, stamps `mode`, applies
# the strict/non-strict severity model, de-duplicates, and sorts into the
# stable contract order.
#
# The source itself comes from R/resolve-source.R, the same as for
# read_sitemap() and audit_sitemap(): the document with its bytes and tree, the
# FAITHFUL rows (the protocol layer reads the raw <lastmod>/<priority>, ADR-004)
# and the children of an index. source_findings() below checks that. An audit
# calls it too.
#
# Errors-vs-findings (architecture.md §3). Conditions the parse API would RAISE
# become FINDINGS here where the contract says so: an unsupported XML root, a
# non-XML/non-text source (HTML masquerade), and UNSUPPORTED (non-Atom-dialect)
# RSS/Atom feed children of an index are classification findings, not thrown
# errors. Supported feeds (RSS 2.0 / Atom 0.3/1.0) parse into rows and are
# protocol-validated like a urlset. A genuine transport /
# SSRF / timeout / non-2xx failure still propagates as the existing classed
# condition from `fetch_source()` (v1 minimal; no activated feature requires
# otherwise).

# ---- the findings of a resolved source ---------------------------------------

# What the checks of `run$checks` find on a resolved source
# (R/resolve-source.R), as its views (R/ruleset-views.R): under each ruleset its
# findings contract, with the run manifest that says what was checked. A source
# that cannot be read raises its condition, unless the condition is a finding of
# its own.
source_findings <- function(src, run) {
  if (!is.null(src$failure)) {
    rlang::cnd_signal(src$failure)
  }
  with_phase("validate", src$base, checked_findings(src, run))
}

checked_findings <- function(src, run) {
  checks <- run$checks
  # They ride on this copy of the source, so that every branch below can record
  # what it checks, and check robots and pages, without more arguments.
  src$layer_sink <- layer_sink_new()
  src$robots_ctx <- checks$robots_ctx
  src$page_sink <- checks$page_sink

  parts <- source_parts(src, run)
  record_opening(src)
  # Neither depends on how the document parsed: the encoding signals come from
  # its bytes, and a sitemap at a path its robots.txt disallows is a defect
  # whatever it holds (§0.6).
  # An archive has no document here: its encoding is a property of each member,
  # reported by `archive_member_encoding_findings()`.
  encoding <- if (is.null(src$checked)) {
    encoding_findings(src$decoded, src$meta, src$base)
  } else {
    src$checked$encoding
  }
  parts[[length(parts) + 1L]] <- encoding
  parts[[length(parts) + 1L]] <- redirect_chain_findings(src$meta)
  parts <- append_robots_sitemap_part(
    parts,
    src$source$normalized_url[[1L]],
    src$robots_ctx,
    src$base,
    src$layer_sink
  )
  # A clean robots run, with every advertised URL allowed, leaves no finding.
  if (!is.null(src$robots_ctx)) {
    layer_sink_record(src$layer_sink, "robots")
  }
  source_views(parts, src, checks)
}

# The findings that depend on what the source is.
source_parts <- function(src, run) {
  if (!is.null(src$archive)) {
    return(validate_archive_parts(src, run$checks$rulesets))
  }
  decoded <- src$decoded
  if (identical(decoded$failure, "malformed-gzip")) {
    record_end(src$layer_sink, "UNSUPPORTED_MALFORMED_GZIP")
    return(list(decompression_source_finding(
      "UNSUPPORTED_MALFORMED_GZIP",
      src$base,
      conditionMessage(decoded$cause)
    )))
  }
  if (identical(decoded$format, "html")) {
    record_end(src$layer_sink, "UNSUPPORTED_HTML_MASQUERADE")
    meta <- source_meta(html_masquerade = TRUE)
    return(list(validate_classification(meta, src$base)))
  }
  if (identical(decoded$format, "text")) {
    return(validate_text_parts(src, run$checks$rulesets))
  }
  xml_parts_or_format_finding(
    if (identical(decoded$format, "feed")) {
      validate_feed_parts(src, run)
    } else if (decoded$format %in% xml_sitemap_formats) {
      validate_xml_parts(src, run)
    } else {
      refuse_format(decoded)
    },
    src$base,
    src$layer_sink
  )
}

validate_text_parts <- function(src, rulesets) {
  lines <- decoded_or_abort(src$decoded)$lines
  append_robots_part(
    list(
      check_doc_size(src),
      validate_text_lines(
        lines,
        src$base,
        sitemap_url = src$final_url,
        rulesets = rulesets,
        layer_sink = src$layer_sink
      )
    ),
    text_sitemap_locs(lines),
    src$robots_ctx,
    src$base,
    src$page_sink,
    layer_sink = src$layer_sink
  )
}

# A feed of a supported dialect (rss2.0, atom0.3, atom1.0) has rows, which are
# checked like those of a `urlset`. Another gets the UNSUPPORTED_ROOT finding.
validate_feed_parts <- function(src, run) {
  rulesets <- run$checks$rulesets
  parsed <- decoded_or_abort(src$decoded)
  if (identical(parsed$failure, "unsupported-feed")) {
    return(unsupported_root_parts(parsed, src))
  }
  record_evidence(
    src$layer_sink,
    src$base,
    document_evidence(
      "feed",
      entries = NROW(parsed$rows) + NROW(parsed$missing_locs) > 0L
    )
  )
  record_lost_entries(src$layer_sink, src$base, parsed$missing_locs)
  append_robots_part(
    list(
      missing_loc_findings(parsed$missing_locs, src$base),
      check_doc_size(src),
      under_each_ruleset(rulesets, function(ruleset) {
        validate_engine_format(parsed$variant, src$base, ruleset)
      }),
      validate_protocol(
        parsed$rows,
        sitemap_url = src$final_url,
        feed = parsed$variant,
        unread = unread_parts(parsed$missing_locs),
        layer_sink = src$layer_sink,
        subject_ref = src$base,
        source_meta = NULL,
        rulesets = rulesets
      )
    ),
    parsed$rows$loc,
    src$robots_ctx,
    src$base,
    src$page_sink,
    parsed$rows$alternates,
    src$layer_sink
  )
}

unsupported_root_parts <- function(xml, src) {
  record_end(src$layer_sink, "UNSUPPORTED_ROOT")
  meta <- source_meta(unsupported_root = xml$root)
  list(validate_classification(meta, src$base))
}

# Record schema at execution time, since the outer source format may just say
# "gzip".
validate_xml_document <- function(xml, src, rulesets) {
  if (is.na(schema_root_kind(xml$root))) {
    return(unsupported_root_parts(xml, src))
  }

  layer_sink_record(src$layer_sink, "schema")
  schema <- if (is.null(src$checked)) {
    validate_schema(xml$doc, src$base)
  } else {
    src$checked$schema
  }
  entries <- NROW(xml$rows) + NROW(xml$children) + NROW(xml$missing_locs)
  record_evidence(
    src$layer_sink,
    src$base,
    schema_evidence(schema_outcome(schema)),
    checked_or_excluded("missing-loc", entries > 0L, evidence_no_entries)
  )
  record_lost_entries(src$layer_sink, src$base, xml$missing_locs)
  no_loc <- missing_loc_findings(xml$missing_locs, src$base)
  size <- check_doc_size(src)
  if (identical(xml$kind, "sitemapindex")) {
    return(list(schema, no_loc, size))
  }

  record_evidence(
    src$layer_sink,
    src$base,
    stage_evidence(check_stage_groups$text, "excluded", "Not a text sitemap"),
    stage_evidence(check_stage_groups$index, "excluded", evidence_index)
  )
  list(
    schema,
    no_loc,
    size,
    validate_protocol(
      xml$rows,
      sitemap_url = src$final_url,
      unread = unread_parts(xml$missing_locs),
      layer_sink = src$layer_sink,
      subject_ref = src$base,
      source_meta = NULL,
      rulesets = rulesets
    )
  )
}

# An XML document, by its root.
validate_xml_parts <- function(src, run) {
  xml <- decoded_or_abort(src$decoded)
  parts <- validate_xml_document(xml, src, run$checks$rulesets)
  if (identical(xml$kind, "urlset")) {
    return(append_robots_part(
      parts,
      xml$rows$loc,
      src$robots_ctx,
      src$base,
      src$page_sink,
      whole_alternates(xml$rows, unread_parts(xml$missing_locs)),
      src$layer_sink
    ))
  }
  if (identical(xml$kind, "sitemapindex")) {
    return(c(parts, validate_index_parts(src, run)))
  }
  parts
}

# The findings on what an index lists, and on the children that were read.
validate_index_parts <- function(src, run) {
  rulesets <- run$checks$rulesets
  children <- src$decoded$children
  # Every entry's <lastmod> and <loc>, before a child listed twice is read once.
  # They need no child, so an index read offline has them too.
  parts <- list(
    checked_index_lastmod(children, src),
    validate_index_locs(children, src$base, rulesets, src$layer_sink)
  )
  ex <- src$ex
  if (is.null(ex)) {
    record_index_evidence(src$layer_sink, src$base, children)
    return(c(
      parts,
      list(
        offline_child_cap_findings(src$decoded, src$base, run$index_limits),
        offline_index_finding(children, src$base)
      )
    ))
  }
  parts <- c(
    parts,
    list(
      index_outcome_findings(ex$outcomes, src$base),
      index_missing_loc_findings(ex$missing_locs),
      bind_findings(ex$findings),
      redirect_chain_findings(rbind(ex$sources, ex$moved)),
      index_child_size_findings(ex$outcomes)
    )
  )
  record_index_evidence(
    src$layer_sink,
    src$base,
    children,
    ex,
    is_local = src$is_local
  )
  parts <- c(
    parts,
    list(under_each_ruleset(rulesets, function(ruleset) {
      index_child_scope_findings(
        src$final_url,
        children$loc,
        src$base,
        ruleset
      )
    })),
    index_feed_format_parts(ex$feeds, rulesets),
    index_rows_parts(src, run)
  )
  record_index_checks(src$layer_sink, ex, src$base)
  parts
}

# Whether the engine takes the dialect of each feed an index lists, once per
# feed and independently of its rows.
index_feed_format_parts <- function(feeds, rulesets) {
  parts <- lapply(feeds, function(feed) {
    base <- sitemap_subject_ref(feed$url)
    found <- under_each_ruleset(rulesets, function(ruleset) {
      validate_engine_format(feed$variant, base, ruleset)
    })
    if (nrow(found) > 0L) {
      # Only Google documents that an index submits what it lists, and no feed
      # is unsupported there (ADR-009 §1). So this child has its own context.
      context <- unclass(ruleset_context_child())
      found$context <- rep(list(context), nrow(found))
      found
    }
  })
  Filter(Negate(is.null), parts)
}

# The findings on the URL rows of an index, one child after the other. A
# streamed audit has let go of the rows: leaf_consumer() has checked them.
index_rows_parts <- function(src, run) {
  if (!is.null(src$leaves)) {
    layer_sink_join(src$layer_sink, src$leaves$layer_sink)
    return(unlist(entry_list(src$leaves$parts), recursive = FALSE))
  }
  leaves <- src$ex$leaves
  urls <- vapply(leaves, `[[`, "", "url")
  last <- cumsum(vapply(leaves, `[[`, 0L, "n"))
  # By URL, which sets the order of the robots.txt requests.
  parts <- lapply(order(as.factor(urls)), function(i) {
    leaf <- leaves[[i]]
    rows <- src$ex$rows[last[[i]] - leaf$n + seq_len(leaf$n), , drop = FALSE]
    page_sink_set_origin(src$page_sink, leaf$home)
    index_leaf_parts(rows, leaf, run$checks, src$layer_sink)
  })
  unlist(parts, recursive = FALSE)
}

# The findings on the rows of one index child, a leaf of expand_index().
index_leaf_parts <- function(rows, leaf, checks, layer_sink) {
  if (nrow(rows) == 0L) {
    return(list())
  }
  base <- sitemap_subject_ref(leaf$url)
  with_phase("validate", base, {
    protocol <- validate_protocol(
      rows,
      sitemap_url = leaf$url,
      subject_ref = base,
      feed = leaf$variant,
      unread = leaf$unread,
      layer_sink = layer_sink,
      source_meta = NULL,
      rulesets = checks$rulesets
    )
    append_robots_part(
      list(protocol),
      rows$loc,
      checks$robots_ctx,
      base,
      checks$page_sink,
      whole_alternates(rows, leaf$unread),
      layer_sink
    )
  })
}

# The code for a condition that ended a source before its checks.
source_failure_code <- function(cnd) {
  if (inherits(cnd, "sitemapr_text_parse_error")) {
    "UNSUPPORTED_FORMAT"
  } else if (inherits(cnd, "sitemapr_empty_archive")) {
    "UNSUPPORTED_MALFORMED_ARCHIVE"
  } else {
    fetch_failure_code(cnd)
  }
}

# Scalar validate_sitemap() still propagates these conditions. Audits and
# batched validation report them on the source as submitted.
validate_failure_finding <- function(source, cnd) {
  code <- source_failure_code(cnd)
  subject <- source$normalized_url[[1L]]
  ref <- sitemap_subject_ref(subject)
  if (code == "UNSUPPORTED_FORMAT") {
    # The rawToChar() parent can quote the entire body.
    detail <- rlang::cnd_message(cnd, inherit = FALSE)
    return(classification_source_finding(code, ref, detail, excerpt = detail))
  }
  if (code == "UNSUPPORTED_MALFORMED_ARCHIVE") {
    # No individual member to name, as for a truncated tar.
    return(decompression_archive_finding(ref, conditionMessage(cnd)))
  }
  build_findings(
    code = code,
    severity = fetch_failure_severity(code),
    layer = "fetch",
    subject_type = "source",
    subject_ref = ref,
    message = sprintf(
      "Submitted sitemap source %s failed: %s",
      message_text(subject),
      conditionMessage(cnd)
    ),
    excerpt = subject,
    reason_code = fetch_reason_code(cnd),
    lines = TRUE
  )
}

# The fetch code for a condition that ended a source's fetch: the specific
# refusal, timeout and body-ceiling codes, else FETCH_FAILED (a non-2xx status,
# a transport failure, a URL ssrfr could not parse). A fetch the policy
# refused, a downgrade under "strict" included, is FETCH_SSRF_BLOCKED, never a
# defect of the sitemap (ADR-013 §3; fetch_policy_refusal()). NULL, a fetch
# that returned a non-2xx record without aborting, is FETCH_FAILED too.
fetch_failure_code <- function(cnd) {
  if (fetch_policy_refusal(cnd)) {
    "FETCH_SSRF_BLOCKED"
  } else if (inherits(cnd, "sitemapr_timeout")) {
    "FETCH_TIMEOUT"
  } else if (inherits(cnd, too_large_failures)) {
    "FETCH_BODY_CEILING_EXCEEDED"
  } else if (inherits(cnd, "sitemapr_redirect_limit")) {
    "FETCH_REDIRECT_LIMIT"
  } else {
    "FETCH_FAILED"
  }
}

# A chain of redirects that is too long is an `error`, reached or not
# (redirect_chain_findings()). Every other one is `fatal`.
fetch_failure_severity <- function(code) {
  if (code == "FETCH_REDIRECT_LIMIT") "error" else "fatal"
}

# Each sitemap that was reached, but after more redirects than Google follows.
# `records` are rows of the `sources` table, NULL for none. A file has no chain.
# The address that was asked for is the one at fault: two of them can lead to
# one sitemap. The message names the start of the chain, which differs from it
# where an address without a scheme only worked with `http`.
redirect_chain_findings <- function(records) {
  n <- lengths(records$redirect_chain) - 1L
  at <- which(n > crawler_max_redirects & is.na(records$error_class))
  url <- vapply(records$redirect_chain[at], `[[`, "", 1L)
  build_findings(
    code = "FETCH_REDIRECT_LIMIT",
    severity = "error",
    layer = "fetch",
    subject_type = "source",
    subject_ref = records$requested_url[at],
    message = sprintf("Sitemap %s %s.", url, redirect_chain_reason(n[at])),
    excerpt = url
  )
}

# Widen the public robots argument to a `robots_context()`. Two shapes reach
# here: the historical `robots_user_agent=` string — a bare matcher user-agent,
# widened onto the Google policy/matcher defaults, which is what every
# string-taking entry point has always meant — and, since SITE-fsawklnl, a
# context object built by the caller, which passes through with all three axes
# intact.
as_robots_context <- function(x) {
  if (inherits(x, "sitemapr_robots_context")) {
    return(x)
  }
  robots_context(product_token = x)
}

# Resolve the robots context for a call, or NULL when the robots allow/disallow
# check is not active. Returns NULL when `check_robots` is FALSE. When
# `check_robots` is TRUE but the optional `robotstxtr` engine is not installed,
# this signals a classed warning naming the install command (the absence is a
# setup fact about the user's machine, NOT a finding about the sitemap) and
# returns NULL so validation proceeds with every other layer unaffected. An
# engine that IS installed but reports an incompatible contract aborts instead
# (robotstxtr_engine_contract()): wrong matcher semantics would silently corrupt
# robots findings, which is worse than failing.
#
# An installed robotstxtr that cannot take the caller's safety settings is not
# asked for any robots.txt (robotstxtr_takes_settings()), with the same warning.
# `supplied` says that the caller gave the robots.txt of a site as text. That
# one is evaluated still, as it takes no request: the context then has `asks`,
# FALSE.
#
# The context is built only AFTER those gates, so its axis validation reads the
# installed sibling's published value sets rather than being skipped. Its
# `rules` collect each robots.txt the call has fetched (robots_decide()), and
# `notes` what each request for one got (R/robots-login.R). source_run() adds
# the `settings` of these requests.
#
# `robots` is what the caller chose (as_robots_context()), or NULL for each of
# `rulesets` with its own crawler (robots_context_for()).
resolve_robots_context <- function(
  check_robots,
  robots,
  supplied = FALSE,
  rulesets = run_manifest_baseline
) {
  if (!check_robots) {
    return(NULL)
  }
  if (!robotstxtr_available()) {
    robots_unavailable_warn(paste(
      "robots allow/disallow check skipped: the optional 'robotstxtr' package",
      "is not installed. Install it"
    ))
    return(NULL)
  }
  robotstxtr_engine_contract()
  asks <- robotstxtr_takes_settings()
  if (!asks) {
    robots_unavailable_warn(sprintf(
      paste(
        "robots allow/disallow check skipped%s: it needs %s, which can apply",
        "the safety settings of `policy` to its requests. Update it"
      ),
      if (supplied) {
        " for every site but the one whose `robots_txt` you supplied"
      } else {
        ""
      },
      robotstxtr_needed
    ))
    if (!supplied) {
      return(NULL)
    }
  }
  context <- if (is.null(robots)) {
    robots_context_for(rulesets)
  } else {
    as_robots_context(robots)
  }
  context$rules <- robots_rules_new()
  context$notes <- robots_rules_new()
  if (!asks) {
    context$asks <- FALSE
  }
  context
}

# `message` ends with how to get the package, and the command follows it.
robots_unavailable_warn <- function(message) {
  from_caller(warn(
    sprintf(
      "%s with %s. All other checks go on.",
      message,
      robotstxtr_install_hint()
    ),
    class = "sitemapr_robots_unavailable"
  ))
}

# A page-inspection loc sink: a mutable env accumulating every advertised loc
# and the sitemap base that advertised it, across every source of a validate
# call, so batch-wide page inspection (E.1f) fetches the union of the call's
# deduped locs and anchors each transport finding to its advertising
# subject_ref. Created only when `inspect_pages = TRUE`; NULL otherwise.
page_sink_new <- function() {
  sink <- new.env(parent = emptyenv())
  sink$loc <- character(0)
  sink$base <- character(0)
  # Parallel to loc/base: the sitemap-DECLARED hreflang alternates for that
  # advertising occurrence (the row's `alternates` list-column entry, or NULL
  # when the source declares none / carries no such column). Consumed by the
  # E.4 page-hreflang reconciliation; ignored by transport / canonical.
  sink$alt <- list()
  # Parallel to loc: the entry URL of the source that advertised it, NA for a
  # local file. Set per source by page_sink_set_origin(), and per child of an
  # index (child_home()); page inspection sends credentials only to a page on
  # one of these origins (SITE-ksiytozz).
  # Until a source sets it, the origin is "", which matches no page: a loc
  # recorded without one fails closed.
  sink$origin <- character(0)
  sink$current_origin <- ""
  # The per-source robots facts objects this call evaluated (E.3b). They ride
  # the PAGE sink rather than a sink of their own because the §5.4 synthesis is
  # the only consumer and it runs only when page inspection is on — so a
  # NULL sink (inspect_pages = FALSE) already means "never recorded", and no
  # call site has to thread a second argument.
  sink$robots <- list()
  sink
}

# Name the entry URL whose locs the sink records next. A no-op when page
# inspection is off (NULL sink).
page_sink_set_origin <- function(sink, origin) {
  if (!is.null(sink)) {
    sink$current_origin <- origin
  }
  invisible(NULL)
}

# Record one source's evaluated robots facts into the sink. A no-op when page
# inspection is off (NULL sink) or the robots check is inactive (NULL facts),
# so neither the inspect_pages = FALSE path nor the check_robots = FALSE path
# changes.
page_sink_add_robots <- function(sink, facts) {
  if (is.null(sink) || is.null(facts)) {
    return(invisible(NULL))
  }
  sink$robots[[length(sink$robots) + 1L]] <- facts
  invisible(NULL)
}

# The call-wide consultable robots facts, or NULL when nothing was evaluated.
page_sink_robots_facts <- function(sink) {
  if (is.null(sink)) {
    return(NULL)
  }
  robots_facts_merge(sink$robots)
}

# Record advertised `locs` (from the same rows-bearing branch that feeds the
# robots check) into the sink, tagged with the advertising sitemap `base`. A
# no-op when `sink` is NULL, so the byte-identical inspect_pages = FALSE path is
# untouched. Blank/NA locs are dropped; page_inspection_dedup() drops any
# remaining non-http(s)/unparseable ones from eligibility.
page_sink_add <- function(sink, locs, base, alternates = NULL) {
  if (is.null(sink)) {
    return(invisible(NULL))
  }
  locs <- as.character(locs)
  keep <- !is.na(locs) & nzchar(locs)
  locs <- locs[keep]
  if (length(locs) == 0L) {
    return(invisible(NULL))
  }
  # The declared-alternates list runs parallel to the RAW loc vector (a row per
  # advertised URL); subset it by the same keep mask so it stays aligned. A
  # source without an `alternates` column (text sitemaps) contributes NULLs.
  alts <- if (is.null(alternates)) {
    vector("list", length(locs))
  } else {
    as.list(alternates)[keep]
  }
  sink$loc <- c(sink$loc, locs)
  sink$base <- c(sink$base, rep(base, length(locs)))
  sink$origin <- c(sink$origin, rep(sink$current_origin, length(locs)))
  sink$alt <- c(sink$alt, alts)
  invisible(NULL)
}

# Append a robots-layer producer part for the advertised `locs` to `parts` when
# the robots check is active (`robots_ctx` non-NULL), and record the same locs
# into the page-inspection `sink` when one is active. The sink record runs
# regardless of the robots check (page inspection is independent of it); both
# are no-ops when their gate is NULL, so the rows-bearing branches can call this
# unconditionally and the inspect_pages = FALSE path stays byte-identical.
append_robots_part <- function(
  parts,
  locs,
  robots_ctx,
  base,
  sink = NULL,
  alternates = NULL,
  layer_sink = NULL
) {
  page_sink_add(sink, locs, base, alternates)
  if (!is.null(sink) && length(robots_testable_locs(locs)) == 0L) {
    pages <- check_stage_groups$page
    none <- stage_evidence(pages, "excluded", evidence_no_pages)
    record_evidence(layer_sink, base, none)
  }
  if (is.null(robots_ctx)) {
    return(parts)
  }
  # One evaluation, two consumers (E.1b): the ROBOTS_* findings for this source
  # and — via the sink — the call-wide decision the §5.4 trap synthesis
  # consults. The findings half is byte-identical to the former
  # `validate_robots()` call.
  part <- robots_part(locs, robots_ctx, base)
  record_robots_evidence(layer_sink, base, part$facts, function(facts) {
    robots_evidence(locs, facts)
  })
  # Page inspection runs for one ruleset, so there is one set of facts.
  page_sink_add_robots(sink, part$facts[[1L]])
  parts[[length(parts) + 1L]] <- part$findings
  parts
}

validate_one_source <- function(source, run) {
  for_one_source(source, source_findings(resolve_source(source, run), run))
}

# The views of `src`, or of the failure that ended it. A source that was fetched
# keeps the finding on its redirects when its content cannot be read.
recorded_findings <- function(src, run) {
  findings <- catch_source_failure(source_findings(src, run))
  if (!inherits(findings, "condition")) {
    return(findings)
  }
  failed_source_views(src$source, findings, run$checks, src$meta)
}

# Append the document-level robots part for the source's own url, or leave
# `parts` untouched when the robots check is inactive (`robots_ctx` NULL).
append_robots_sitemap_part <- function(
  parts,
  sitemap_url,
  robots_ctx,
  base,
  layer_sink = NULL
) {
  if (is.null(robots_ctx)) {
    return(parts)
  }
  part <- robots_sitemap_part(sitemap_url, robots_ctx, base)
  record_robots_evidence(layer_sink, base, part$facts, function(facts) {
    robots_sitemap_evidence(sitemap_url, facts)
  })
  parts[[length(parts) + 1L]] <- part$findings
  parts
}

# Dedup keeps the first row. When a feed was also submitted directly, put
# its own format finding ahead of the one discovered through an index.
# Only a direct finding carries the call's context (unless both are equal).
prefer_submitted_feed_format <- function(findings, ruleset) {
  feeds <- which(findings$code == "ENGINE_UNSUPPORTED_SITEMAP_FORMAT")
  if (length(feeds) < 2L) {
    return(findings)
  }
  direct <- vapply(
    findings$context[feeds],
    identical,
    logical(1L),
    y = unclass(ruleset$context)
  )
  rows <- seq_len(nrow(findings))
  rows[feeds] <- c(feeds[direct], feeds[!direct])
  findings[rows, , drop = FALSE]
}

# Row-bind already assembled findings contracts from per-source validation. The
# per-source contracts are already stamped with the additive columns when an
# engine `ruleset` is active, so the column set widens to match; the baseline
# (`ruleset = NULL`) path keeps the pinned ten columns unchanged. The manifests
# are joined from ALL the parts: a source that ran cleanly has no rows, and is
# just what the manifest is for. The empty one keeps the call's ruleset when no
# part has a manifest.
combine_findings_contracts <- function(parts, ruleset = NULL) {
  manifests <- c(list(run_manifest(ruleset)), lapply(parts, findings_manifest))
  run_manifest_stamp(
    combine_findings_rows(parts, ruleset),
    run_manifest_combine(manifests)
  )
}

combine_findings_rows <- function(parts, ruleset) {
  parts <- parts[vapply(parts, nrow, integer(1L)) > 0L]
  if (length(parts) == 0L) {
    return(findings_stamp_ruleset(empty_findings_contract(), ruleset))
  }
  findings <- do.call(rbind, parts)
  if (!is.null(ruleset)) {
    findings <- prefer_submitted_feed_format(findings, ruleset)
  }
  findings <- findings_dedup(findings)
  findings <- findings_sort(findings)
  cols <- names(empty_findings_contract())
  if (!is.null(ruleset)) {
    cols <- c(cols, findings_additive_cols())
  }
  findings <- findings[, cols, drop = FALSE]
  tibble::new_tibble(findings, nrow = nrow(findings))
}

# Validate several sources. One that fails becomes a finding, and the others
# still give theirs.
validate_sitemap_batch <- function(sources, run) {
  parts <- lapply(seq_len(nrow(sources)), function(i) {
    source <- sources[i, , drop = FALSE]
    among_several(recorded_findings(resolve_or_fail(source, run), run))
  })
  combine_views(parts, run$checks$rulesets)
}

# Build the engine-aware ruleset spec threaded through the pipeline to the
# findings assembler, or NULL for the baseline path. The baseline
# `"sitemaps.org"` returns NULL so the schema-v1 ten-column contract is emitted
# unchanged (no additive columns, ADR-009 §5/§6); an engine overlay returns the
# selected ruleset, its published revision, and the per-source context, stamped
# by the assembler as the four additive columns.
findings_ruleset_spec <- function(sitemap_ruleset, context) {
  if (identical(sitemap_ruleset, "sitemaps.org")) {
    return(NULL)
  }
  list(
    ruleset = sitemap_ruleset,
    ruleset_revision = ruleset_revision(sitemap_ruleset),
    context = context
  )
}

# The one implementation behind every exported validate_sitemap*() entry point.
# They differ ONLY in what they resolve for three arguments: the engine
# `ruleset` spec (NULL on the baseline), the `robots` carrier (a matcher
# user-agent string or a `robots_context()`), and `plural`, NULL for a function
# that takes several sources, and else the name of the one that does.
#
# `mode` is checked by the callers, not here: its default is the choice vector
# itself, which only the exported signature can express. `pages` is what
# page_settings() gives.
validate_sitemap_core <- function(
  x,
  plural,
  mode,
  user_agent,
  limits,
  index_limits,
  policy,
  check_robots,
  robots,
  ruleset,
  pages,
  offline = FALSE
) {
  # Refuse a bad cap before any fetch, and the arguments that would otherwise be
  # looked at only when a source has been read.
  findings_per_code_cap()
  user_agent <- check_user_agent_arg(user_agent, "user_agent")
  force(mode)
  force(ruleset)
  force(pages)
  inspect_pages <- !is.null(pages)
  sources <- sitemap_public_source_records(x, plural)
  offline <- check_offline(
    offline,
    sources,
    stats::setNames(
      c(check_robots, inspect_pages),
      c("check_robots", "inspect_pages")
    )
  )
  robots_ctx <- resolve_robots_context(
    check_robots,
    robots,
    rulesets = run_manifest_ruleset_name(ruleset)
  )
  optional <- option_evidence(
    robots = check_robots,
    pages = inspect_pages,
    root = FALSE,
    skipped = check_robots && is.null(robots_ctx)
  )
  # The page-inspection sink is created ONLY when inspect_pages is on; it stays
  # NULL otherwise so the loc-gathering plumbing is a strict no-op and the
  # result is byte-identical to a call without page inspection.
  page_sink <- if (inspect_pages) page_sink_new() else NULL

  run <- source_run(
    user_agent,
    limits,
    index_limits,
    policy,
    checks = list(
      mode = mode,
      rulesets = stats::setNames(
        list(ruleset),
        run_manifest_ruleset_name(ruleset)
      ),
      robots_ctx = robots_ctx,
      page_sink = page_sink
    ),
    offline = offline
  )
  with_phase("combine", NA, {
    views <- if (!is.null(plural)) {
      validate_one_source(sources[1L, , drop = FALSE], run)
    } else {
      validate_sitemap_batch(sources, run)
    }
    findings <- views[[1L]]
    if (inspect_pages) {
      # The page-layer findings are assembled + combined under the SAME
      # `ruleset` as the base result, so an engine overlay's provenance /
      # context columns (ADR-009 §5.2/§5.3) engage over the transport /
      # canonical / hreflang page findings too rather than emitting as generic
      # baseline diagnostics.
      findings <- page_inspection_finalize(
        base = findings,
        sink = page_sink,
        mode = mode,
        ruleset = ruleset,
        pages = pages,
        user_agent = user_agent,
        limits = run$limits,
        policy = run$policy,
        throttle_state = run$throttle_state
      )
    }
    findings <- add_held_back_findings(findings, run, ruleset)
    findings <- findings_cap_per_code(findings, ruleset)
    findings <- add_call_evidence(findings, call_evidence(optional))
    run_manifest_set_settings(
      findings,
      run_settings(run, inspect_pages = page_setting_list(pages))
    )
  })
}

#' Validate a sitemap source against the schema, protocol, and classification
#' rules
#'
#' The public validation entry point. Reads one or more sitemap sources —
#' sitemap URLs or local sitemap files — runs every finding-producer over them
#' (the XSD schema layer, the protocol/semantic layer, the byte-level
#' classification layer, and, for a sitemap index, the bounded index-expansion
#' layer), and assembles the results into the stable findings contract.
#'
#' The source is read once and branched on its sniffed format: an HTML document
#' served where a sitemap was expected yields an `UNSUPPORTED_HTML_MASQUERADE`
#' classification finding; a plain-text sitemap is checked line-by-line; an
#' RSS 2.0 or Atom 0.3/1.0 feed is parsed into rows and protocol-validated; an
#' XML document is dispatched on its root element. An XML root that is neither
#' `urlset` nor `sitemapindex` yields an `UNSUPPORTED_ROOT` finding rather than
#' an error, and a document that cannot be parsed as XML an
#' `UNSUPPORTED_FORMAT` finding. A `urlset` is schema- and protocol-validated;
#' a `sitemapindex` is schema-validated and recursively expanded (cycle-,
#' depth-, and count-capped), with the traversal events surfaced as `INDEX_*`
#' findings. The sitemaps that it leads to, and those in an archive, get the
#' same schema and protocol checks. An index in an archive is not read, and gets
#' a `DECOMPRESS_NOT_SITEMAP` finding instead.
#'
#' `validate_sitemap()` takes one source, and one that cannot be read stops the
#' call with an error. `validate_sitemaps()` takes one or more, and never stops
#' for a source. One that cannot be read has a finding that says why, and the
#' others are checked. But an `x` that can't be an address, such as
#' `"https://a.test:99999/"`, is an error in the call, and stops it before
#' anything is read. A source that is given twice is checked once. Each is
#' checked by itself, also where one leads to another, as an index does to a
#' sitemap that it lists. To join the findings of several sources, use
#' `validate_sitemaps()`: tables that you bind together yourself lose what each
#' call recorded about its checks.
#'
#' The language and country codes of hreflang links are checked by their shape
#' only, such as `en`, `en-GB` or `zh-Hans`. They are not looked up in a list,
#' so `jp` (Japanese is `ja`) or `xx-YY` passes. The regions `UK`, `EU` and `UN`
#' are the exception: Google ignores them, and they get
#' `HREFLANG_FORMAT_INVALID` as a warning.
#'
#' When `check_robots = TRUE`, each sitemap-advertised URL is additionally
#' tested against its governing robots.txt (via the optional `robotstxtr`
#' engine), emitting `robots`-layer findings for URLs that are disallowed
#' (`ROBOTS_DISALLOWED`, `error`) or that cannot be decided because robots.txt
#' would not fetch (`ROBOTS_INDETERMINATE`, `info`). Each distinct origin's
#' robots.txt is fetched once under the safety settings and the User-Agent of
#' the call, and without your headers and credentials (see [request_policy()]);
#' once for each source, index child and archive member if there is a zero byte
#' in it. Matching is offline, so every advertised URL is checked with no
#' sampling. The sitemap document's own URL is tested too, but not those of the
#' sitemaps an index lists: a sitemap published at a path its own robots.txt
#' disallows yields `ROBOTS_SITEMAP_DISALLOWED` (`error`, scoped to the
#' source). When `robotstxtr` is not installed, or is older than 0.4.0 and so
#' cannot apply the safety settings, a classed warning naming the install
#' command is signaled and the check is skipped; every other layer is
#' unaffected.
#'
#' @param mode `"strict"` (the default) or `"non-strict"`. In `non-strict`,
#'   strict-only findings are dropped; in `strict`, the documented
#'   info-to-warning codes are elevated.
#' @param check_robots Logical; when `TRUE`, run the robots.txt allow/disallow
#'   check over the advertised URLs and the sitemap document itself (requires
#'   the optional `robotstxtr` package, version 0.4.0 or later). Defaults to
#'   `FALSE`.
#' @param robots_user_agent The robots.txt group to match against when
#'   `check_robots = TRUE`, e.g. `"*"` (the catch-all group, the default) or a
#'   specific crawler token such as `"Googlebot"`. Without `check_robots` it is
#'   an error, as it would have no effect. So are `page_sample`, `page_mode`,
#'   `page_limits` and `page_user_agent` without `inspect_pages`.
#' @param inspect_pages Logical; the master opt-in for per-URL page inspection
#'   (Layer E). When `FALSE` (the default) no page is fetched and the result is
#'   byte-identical to a call without it: the pinned ten-column findings surface
#'   and no `page_coverage` attribute. When `TRUE`, a budgeted, deduplicated,
#'   deterministically-sampled set of the advertised page URLs is fetched and
#'   each fetch's transport outcome maps to at most one `page`-layer finding
#'   (`PAGE_STATUS_ERROR`, `PAGE_STATUS_REDIRECT`, `PAGE_REDIRECT_CHAIN`,
#'   `PAGE_FETCH_FAILED`, `PAGE_SSRF_BLOCKED`); the run's coverage rides the
#'   `page_coverage` attribute (see Value). Network expansion is never
#'   implicit. Page inspection is batch-wide: one budget over the union of the
#'   call's deduped page URLs. Every site whose pages a local sitemap or a
#'   local `.tar.gz` archive lists receives all headers and credentials of
#'   `policy`, so use them only with a file you trust (see
#'   [request_policy()]).
#' @param page_sample How many of the listed pages to inspect with `page_mode =
#'   "sample"`, 50 by default. A page that is listed twice counts once. The
#'   choice depends on the addresses alone, so the next call takes the same
#'   ones. More than 50 raises the limits on pages and requests along with it,
#'   unless you set `page_limits`: then the lower number counts.
#' @param page_mode `"sample"` (the default) inspects `page_sample` pages, and
#'   `"full"` all of them, up to the limits in `page_limits`: 50 pages, unless
#'   you raise them.
#' @param page_limits The limits on page inspection, as from [page_limits()].
#'   `NULL`, the default, stands for `page_limits()`: 50 pages and 250 requests.
#'   Where one ends the run early, an `info` finding says so.
#' @param page_user_agent The User-Agent header for the requests of pages. It
#'   goes before a `User-Agent` in `policy`. `NULL`, the default, sends the same
#'   one as for the sitemaps.
#' @inheritParams read_sitemap
#' @inheritSection read_sitemap Errors
#' @inheritSection read_sitemap Printing text from a sitemap
#' @return The findings tibble described in `docs/findings-contract.md`: the
#'   columns `code`, `severity`, `layer`, `subject_type`, `subject_ref`,
#'   `message`, `evidence`, `mode`, `is_strict_only`, and `remediation_hint`, in
#'   the contract's stable order. The same source and mode yield a row-for-row
#'   identical tibble across calls. A genuine transport, SSRF, or HTTP failure
#'   raises a classed error condition. When `inspect_pages = TRUE`, the tibble
#'   additionally carries a `page_coverage` attribute (`attr(x,
#'   "page_coverage")`) — a versioned, batch-wide named list reporting what the
#'   run covered (`eligible`, `deduplicated`, `selected`, `attempted`,
#'   `completed`, `partial`, and which caps bit) so a sampled or capped run is
#'   never misread as clean; it is absent when `inspect_pages = FALSE`. The
#'   tibble may also carry a `layers_run` attribute (`attr(x, "layers_run")`) —
#'   a character vector naming validation layers this run exercised whose
#'   execution the result cannot otherwise evidence, to tell "ran and found
#'   nothing" from "never ran". It records `"robots"` for `check_robots = TRUE`
#'   (a clean robots run emits no findings) and `"schema"` when XSD validation
#'   ran on the parsed document. It is not part of the row contract: treat it as
#'   advisory, present only when there was something to record.
#'   [report_sitemap()] uses its own record of the run, so setting this
#'   attribute by hand changes no report.
#' @export
#' @examples
#' xml <- paste0(
#'   '<urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">',
#'   '<url><loc>https://example.com/</loc>',
#'   '<priority>2.0</priority></url>',
#'   '</urlset>'
#' )
#' path <- tempfile(fileext = ".xml")
#' writeLines(xml, path)
#' validate_sitemap(path, mode = "non-strict")
#'
#' # Validate directly from a sitemap URL.
#' # validate_sitemap("https://example.com/sitemap.xml")
validate_sitemap <- function(
  x,
  ...,
  mode = c("strict", "non-strict"),
  user_agent = default_user_agent(),
  limits = fetch_limits(),
  index_limits = NULL,
  policy = request_policy(),
  check_robots = FALSE,
  robots_user_agent = "*",
  inspect_pages = FALSE,
  page_sample = 50L,
  page_mode = c("sample", "full"),
  page_limits = NULL,
  page_user_agent = NULL,
  offline = FALSE
) {
  check_dots(...)
  check_switch(check_robots, "check_robots")
  if (!check_robots && !identical(robots_user_agent, "*")) {
    refuse_unused("robots_user_agent", "`check_robots = TRUE`")
  }
  validate_sitemap_core(
    x,
    plural = "validate_sitemaps()",
    mode = check_choice(mode),
    user_agent = user_agent,
    limits = limits,
    index_limits = index_limits,
    policy = policy,
    check_robots = check_robots,
    robots = robots_user_agent,
    ruleset = NULL,
    pages = page_settings(
      inspect_pages,
      page_sample,
      check_choice(page_mode),
      page_limits,
      page_user_agent
    ),
    offline = offline
  )
}

#' @rdname validate_sitemap
#' @export
validate_sitemaps <- function(
  x,
  ...,
  mode = c("strict", "non-strict"),
  user_agent = default_user_agent(),
  limits = fetch_limits(),
  index_limits = NULL,
  policy = request_policy(),
  check_robots = FALSE,
  robots_user_agent = "*",
  inspect_pages = FALSE,
  page_sample = 50L,
  page_mode = c("sample", "full"),
  page_limits = NULL,
  page_user_agent = NULL,
  offline = FALSE
) {
  check_dots(...)
  check_switch(check_robots, "check_robots")
  if (!check_robots && !identical(robots_user_agent, "*")) {
    refuse_unused("robots_user_agent", "`check_robots = TRUE`")
  }
  validate_sitemap_core(
    x,
    plural = NULL,
    mode = check_choice(mode),
    user_agent = user_agent,
    limits = limits,
    index_limits = index_limits,
    policy = policy,
    check_robots = check_robots,
    robots = robots_user_agent,
    ruleset = NULL,
    pages = page_settings(
      inspect_pages,
      page_sample,
      check_choice(page_mode),
      page_limits,
      page_user_agent
    ),
    offline = offline
  )
}

# The context that a call under `ruleset` was given, NULL for the default. A
# robots_context() in its place is refused, and so is one that the rules of
# sitemaps.org have no use for.
ruleset_context_input <- function(context, ruleset) {
  default <- ruleset_context()
  if (is.null(context)) {
    return(default)
  }
  check_ruleset_context(context, "ruleset_context")
  if (
    identical(ruleset, run_manifest_baseline) && !identical(context, default)
  ) {
    refuse_unused("ruleset_context", "the ruleset of a search engine")
  }
  context
}

# The same for the robots context.
robots_context_input <- function(context) {
  if (is.null(context)) {
    return(robots_context())
  }
  if (!inherits(context, "sitemapr_robots_context")) {
    robots_context_reject(
      "`robots_context` must be a `robots_context()` object or NULL."
    )
  }
  context
}

check_ruleset_context <- function(context, arg) {
  if (!inherits(context, "sitemapr_ruleset_context")) {
    ruleset_context_reject(
      sprintf("`%s` must be a `ruleset_context()` object.", arg)
    )
  }
}

# Resolve which of the two robots-axis surfaces a ruleset call is using, and
# return the carrier `validate_sitemap_core()` wants. Both reach the same axis:
# `robots_user_agent=` is the string shorthand that widens onto the Google
# defaults, `robots_context=` is the explicit three-axis carrier.
#
# Supplying both is refused rather than silently ranked. The two disagree in
# general — a "Bingbot" string still widens onto the GOOGLE policy and matcher,
# while a context names all three axes — so any precedence rule would leave the
# caller unable to tell from the call which one decided the findings, which is
# the ambiguity the context surface exists to remove.
#
# NULL is no choice: resolve_robots_context() then takes the own crawler of each
# ruleset.
resolve_ruleset_robots_axis <- function(robots_context, robots_user_agent) {
  if (is.null(robots_context)) {
    return(robots_user_agent)
  }
  if (!inherits(robots_context, "sitemapr_robots_context")) {
    robots_context_reject(
      "`robots_context` must be a `robots_context()` object or NULL."
    )
  }
  if (!is.null(robots_user_agent)) {
    robots_context_reject(
      paste0(
        "`robots_context` and `robots_user_agent` both select the robots ",
        "axis; supply one. `robots_user_agent` is the string shorthand that ",
        "widens onto the Google policy and matcher, so it cannot refine a ",
        "context that already names all three axes."
      )
    )
  }
  robots_context
}

#' Validate a sitemap under an engine-aware ruleset (ADR-009)
#'
#' The versioned, engine-aware entry point parallel to [validate_sitemap()]. It
#' runs the identical validation pipeline (the XSD schema, protocol/semantic,
#' byte-level classification, and bounded index-expansion layers), then, when an
#' engine overlay is selected, augments the findings tibble with the additive
#' schema-v2 columns (`docs/decisions/ADR-009-per-engine-validation-profiles.md`
#' §5/§6, `docs/findings-contract.md` "Per-engine ruleset extension").
#'
#' Backwards compatibility is preserved by construction (ADR-009 §5): a baseline
#' call (`sitemap_ruleset = "sitemaps.org"`, the default) returns exactly the
#' pinned ten-column schema-v1 result, byte-identical to [validate_sitemap()].
#' The four additive columns appear **only** for an explicit engine overlay
#' (`"google"` / `"bing"` / `"yandex"`); there is deliberately no `profile=`
#' argument on [validate_sitemap()] and no silent default switch to an engine.
#'
#' This slice fixes the engine-aware carrier and the additive schema; no
#' per-engine evaluators exist yet, so every finding produced under an overlay
#' is a reused baseline code and carries `provenance = "inherited_protocol"` (an
#' ADR-009 §0 executable class). Later slices override the provenance per code.
#'
#' Per-URL page inspection (`inspect_pages = TRUE`) works exactly as in
#' [validate_sitemap()], except the transport / canonical / hreflang page
#' findings are assembled under the selected `sitemap_ruleset` too: under an
#' engine overlay they carry the same additive schema-v2 columns as the base
#' findings, so the per-engine provenance / context (ADR-009 §5.2/§5.3) engages
#' over the page layer rather than emitting as generic baseline diagnostics. As
#' in [validate_sitemap()], `inspect_pages = FALSE` is byte-identical to a call
#' without the argument.
#'
#' This is the engine-aware entry point, and it carries **both** engine-aware
#' axes: pass `robots_context =` to select an engine's robots semantics in the
#' same call (SITE-otfmeyqx). The two axes stay independent as ADR-009 §1
#' requires, so a Bing sitemap ruleset with a Yandex robots context is a legal
#' and honored pair, and a combined call runs the pipeline once rather than
#' fetching everything twice. Where you name no crawler, `check_robots = TRUE`
#' checks for the engine's own. Each axis governs its own columns: the additive
#' ruleset columns appear only under an engine overlay, and `robots_context`
#' appears only when an explicit robots context is supplied. Use
#' [validate_sitemap_robots()] when you want the robots axis alone.
#'
#' @param sitemap_ruleset The engine ruleset to validate under; one of
#'   [sitemap_rulesets()] (baseline `"sitemaps.org"` first, the default). The
#'   baseline emits the schema-v1 result; an engine overlay adds the additive
#'   columns.
#' @param ruleset_context How the sitemap was submitted, from
#'   [ruleset_context()] (the four independent ADR-009 §1 axes). `NULL`, the
#'   default, stands for `ruleset_context()`: not submitted. For an index it
#'   holds for the sitemaps it lists too. An engine overlay carries it in the
#'   list-column `context`. The baseline has no use for it, so there it is an
#'   error.
#' @param robots_user_agent The crawler to check robots.txt for when
#'   `check_robots = TRUE`, by its name there, such as `"Googlebot"`, or `"*"`
#'   for the group for all. `NULL` (the default) takes the engine's own, as
#'   [robots_context_preset()] has it: Googlebot, Bingbot or Yandex, and `"*"`
#'   under the sitemaps.org rules. An engine's own crawler without a group in
#'   robots.txt reads the group `*`. The message about a blocked URL names the
#'   group that blocks it.
#' @param robots_context A robots evaluation context from [robots_context()] or
#'   [robots_context_preset()], or `NULL` (the default) to leave the choice to
#'   `check_robots` and `robots_user_agent`. Supplying one runs the robots layer
#'   by construction — as in [validate_sitemap_robots()], the context IS the
#'   request, so `check_robots` need not also be set — and appends the
#'   `robots_context` list-column. It cannot be combined with
#'   `robots_user_agent`: that argument is the string shorthand for the same
#'   axis, and honoring both would make it ambiguous which one decided the
#'   findings.
#' @inheritParams validate_sitemap
#' @inheritSection read_sitemap Errors
#' @inheritSection read_sitemap Printing text from a sitemap
#' @return The findings tibble of [validate_sitemap()]. Under the baseline
#'   `sitemap_ruleset` it is exactly the pinned ten columns; under an engine
#'   overlay it additionally carries `ruleset` (character), `ruleset_revision`
#'   (character), `context` (a list-column of the context object as a named
#'   list), and `provenance` (character, per finding), appended in that order
#'   after the ten pinned columns. The same source, mode, ruleset, and context
#'   yield a row-for-row identical tibble across calls. An engine overlay also
#'   stamps a `ruleset_run` attribute (`attr(x, "ruleset_run")`) naming the
#'   selected ruleset, to tell an engine-gated check that ran and passed from
#'   one this call could never reach — the `ruleset` column answers that per
#'   row, and a clean run has no rows. Like `layers_run` it is a read-only view
#'   and not part of the row contract; the baseline path stamps nothing.
#'   Supplying `robots_context` appends one further list-column,
#'   `robots_context`, last — after the additive ruleset columns when both axes
#'   are selected. Because each axis governs its own columns, a baseline call
#'   carrying a robots context returns exactly [validate_sitemap_robots()]'s
#'   result for the same context.
#' @seealso [validate_sitemap()] for the baseline entry point,
#'   [validate_sitemap_robots()] for the robots axis alone,
#'   [sitemap_rulesets()] for the ruleset value set, [ruleset_context()] for
#'   the per-source context axes, and [robots_context()] for the robots axes.
#' @export
#' @examples
#' xml <- paste0(
#'   '<urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">',
#'   '<url><loc>https://example.com/</loc></url>',
#'   '</urlset>'
#' )
#' path <- tempfile(fileext = ".xml")
#' writeLines(xml, path)
#'
#' # Baseline: identical to validate_sitemap().
#' validate_sitemap_ruleset(path, "sitemaps.org")
#'
#' # Engine overlay: adds the additive schema-v2 columns.
#' validate_sitemap_ruleset(path, "google")
#'
#' # Both engine-aware axes in one call, independently chosen.
#' # validate_sitemap_ruleset(
#' #   path, "bing", robots_context = robots_context_preset("yandex")
#' # )
validate_sitemap_ruleset <- function(
  x,
  sitemap_ruleset = sitemap_rulesets(),
  ruleset_context = NULL,
  ...,
  mode = c("strict", "non-strict"),
  user_agent = default_user_agent(),
  limits = fetch_limits(),
  index_limits = NULL,
  policy = request_policy(),
  check_robots = FALSE,
  robots_user_agent = NULL,
  robots_context = NULL,
  inspect_pages = FALSE,
  page_sample = 50L,
  page_mode = c("sample", "full"),
  page_limits = NULL,
  page_user_agent = NULL,
  offline = FALSE
) {
  check_dots(...)
  check_switch(check_robots, "check_robots")
  # A robots context is the request to run the layer, as in
  # validate_sitemap_robots(). `check_robots` stays the switch for the name of
  # a crawler.
  robots_on <- check_robots || !is.null(robots_context)
  if (!robots_on && !is.null(robots_user_agent)) {
    refuse_unused("robots_user_agent", "`check_robots = TRUE`")
  }
  sitemap_ruleset <- check_choice(sitemap_ruleset, sitemap_rulesets())
  ruleset_context <- ruleset_context_input(ruleset_context, sitemap_ruleset)
  robots <- resolve_ruleset_robots_axis(robots_context, robots_user_agent)
  findings <- validate_sitemap_core(
    x,
    plural = "validate_sitemaps_ruleset()",
    mode = check_choice(mode),
    user_agent = user_agent,
    limits = limits,
    index_limits = index_limits,
    policy = policy,
    check_robots = robots_on,
    robots = robots,
    ruleset = findings_ruleset_spec(sitemap_ruleset, ruleset_context),
    pages = page_settings(
      inspect_pages,
      page_sample,
      check_choice(page_mode),
      page_limits,
      page_user_agent
    ),
    offline = offline
  )
  if (is.null(robots_context)) {
    return(findings)
  }
  findings_add_robots_context(findings, robots_context)
}

#' @rdname validate_sitemap_ruleset
#' @export
validate_sitemaps_ruleset <- function(
  x,
  sitemap_ruleset = sitemap_rulesets(),
  ruleset_context = NULL,
  ...,
  mode = c("strict", "non-strict"),
  user_agent = default_user_agent(),
  limits = fetch_limits(),
  index_limits = NULL,
  policy = request_policy(),
  check_robots = FALSE,
  robots_user_agent = NULL,
  robots_context = NULL,
  inspect_pages = FALSE,
  page_sample = 50L,
  page_mode = c("sample", "full"),
  page_limits = NULL,
  page_user_agent = NULL,
  offline = FALSE
) {
  check_dots(...)
  check_switch(check_robots, "check_robots")
  # A robots context is the request to run the layer, as in
  # validate_sitemap_robots(). `check_robots` stays the switch for the name of
  # a crawler.
  robots_on <- check_robots || !is.null(robots_context)
  if (!robots_on && !is.null(robots_user_agent)) {
    refuse_unused("robots_user_agent", "`check_robots = TRUE`")
  }
  sitemap_ruleset <- check_choice(sitemap_ruleset, sitemap_rulesets())
  ruleset_context <- ruleset_context_input(ruleset_context, sitemap_ruleset)
  robots <- resolve_ruleset_robots_axis(robots_context, robots_user_agent)
  findings <- validate_sitemap_core(
    x,
    plural = NULL,
    mode = check_choice(mode),
    user_agent = user_agent,
    limits = limits,
    index_limits = index_limits,
    policy = policy,
    check_robots = robots_on,
    robots = robots,
    ruleset = findings_ruleset_spec(sitemap_ruleset, ruleset_context),
    pages = page_settings(
      inspect_pages,
      page_sample,
      check_choice(page_mode),
      page_limits,
      page_user_agent
    ),
    offline = offline
  )
  if (is.null(robots_context)) {
    return(findings)
  }
  findings_add_robots_context(findings, robots_context)
}

# Surface the call's robots context on the result: one additive list-column
# carrying the EXPANDED axes, appended after the pinned columns. This mirrors
# how the engine-aware entry point surfaces its ruleset context, and it is the
# reason a preset expands rather than re-deriving — a caller can read back
# exactly which product token, policy ruleset and matcher backend produced
# these findings.
#
# Constant across rows by construction: the robots context is a call-level
# choice, unlike `ruleset_context()`, which is a per-SOURCE fact. It is stored
# unclassed, as the ruleset context column is, so the column holds plain named
# lists rather than S3 objects.
findings_add_robots_context <- function(findings, context) {
  findings$robots_context <- rep(list(unclass(context)), nrow(findings))
  findings
}

#' Validate a sitemap under an explicit robots context (sitemap-spec §13.0)
#'
#' The robots-aware entry point parallel to [validate_sitemap()]. It runs the
#' identical validation pipeline with the robots allow/disallow layer **on**,
#' evaluated under a caller-supplied [robots_context()] rather than the bare
#' matcher user-agent [validate_sitemap()] accepts, and appends the context to
#' the result as a `robots_context` list-column.
#'
#' Use it when the robots question is "would *this engine* fetch these URLs".
#' [validate_sitemap()] carries only `robots_user_agent`, a matcher user-agent
#' string that widens onto the Google policy and matcher; this entry point
#' carries all three axes, so the `ROBOTS_DISALLOWED` /
#' `ROBOTS_INDETERMINATE` / `ROBOTS_SITEMAP_DISALLOWED` findings are decided by
#' the selected engine's own matcher. Its rules on the status of robots.txt
#' count only in part: sitemapr takes 404 and 410 alone as "allowed", as "When
#' robots.txt gives no decision" explains. Under the default
#' `robots_context()` the result is exactly `validate_sitemap(check_robots =
#' TRUE)`, plus the added column.
#'
#' The robots axes are independent of the `sitemap_ruleset` axis (ADR-009 §1):
#' this entry point selects an engine's **robots** semantics and does not
#' select a sitemap ruleset. It returns the baseline schema-v1 result, so the
#' additive per-engine ruleset columns of [validate_sitemap_ruleset()] are not
#' present. To select both axes, call [validate_sitemap_ruleset()] with its
#' `robots_context` argument; independence means the axes are chosen separately,
#' not that they cannot be chosen together. This entry point remains the
#' shorthand for the robots axis alone, and is exactly
#' `validate_sitemap_ruleset(x, robots_context = robots_context)`.
#'
#' It needs `robotstxtr` 0.4.0 or later, as `check_robots = TRUE` does.
#'
#' A backend the installed `robotstxtr` reports as `capability_unavailable`
#' decides nothing rather than guessing: every advertised URL comes back as
#' `ROBOTS_INDETERMINATE`. The same is true of a product token a bounded
#' matcher backend does not accept — prefer [robots_context_preset()], whose
#' tokens are known-good for their backend.
#'
#' @param robots_context A robots evaluation context from [robots_context()] or
#'   [robots_context_preset()] (the three ADR-009 §1 robots axes). `NULL`, the
#'   default, stands for `robots_context()`: the group `*`, by Google's rules.
#'   Carried into the `robots_context` list-column of the result.
#' @inheritParams validate_sitemap
#' @inheritSection robots_context When robots.txt gives no decision
#' @inheritSection read_sitemap Errors
#' @inheritSection read_sitemap Printing text from a sitemap
#' @return The findings tibble of [validate_sitemap()] — the pinned ten columns
#'   — plus a `robots_context` list-column of the context as a named list,
#'   appended last. The same source, mode and context yield a row-for-row
#'   identical tibble across calls.
#' @seealso [robots_context()] and [robots_context_preset()] for the carrier,
#'   [validate_sitemap()] for the baseline entry point, and
#'   [validate_sitemap_ruleset()] for the independent sitemap-ruleset axis.
#' @export
#' @examples
#' xml <- paste0(
#'   '<urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">',
#'   '<url><loc>https://example.com/</loc></url>',
#'   '</urlset>'
#' )
#' path <- tempfile(fileext = ".xml")
#' writeLines(xml, path)
#'
#' # A local file advertises a remote URL, so this reaches the network only
#' # when `robotstxtr` is installed; without it the layer warns and skips.
#' # validate_sitemap_robots(path, robots_context_preset("yandex"))
validate_sitemap_robots <- function(
  x,
  robots_context = NULL,
  ...,
  mode = c("strict", "non-strict"),
  user_agent = default_user_agent(),
  limits = fetch_limits(),
  index_limits = NULL,
  policy = request_policy(),
  inspect_pages = FALSE,
  page_sample = 50L,
  page_mode = c("sample", "full"),
  page_limits = NULL,
  page_user_agent = NULL
) {
  check_dots(...)
  context <- robots_context_input(robots_context)
  findings <- validate_sitemap_core(
    x,
    plural = "validate_sitemaps_robots()",
    mode = check_choice(mode),
    user_agent = user_agent,
    limits = limits,
    index_limits = index_limits,
    policy = policy,
    # The context is the request for this check. An absent `robotstxtr` still
    # warns and skips, as everywhere else.
    check_robots = TRUE,
    robots = context,
    ruleset = NULL,
    pages = page_settings(
      inspect_pages,
      page_sample,
      check_choice(page_mode),
      page_limits,
      page_user_agent
    )
  )
  findings_add_robots_context(findings, context)
}

#' @rdname validate_sitemap_robots
#' @export
validate_sitemaps_robots <- function(
  x,
  robots_context = NULL,
  ...,
  mode = c("strict", "non-strict"),
  user_agent = default_user_agent(),
  limits = fetch_limits(),
  index_limits = NULL,
  policy = request_policy(),
  inspect_pages = FALSE,
  page_sample = 50L,
  page_mode = c("sample", "full"),
  page_limits = NULL,
  page_user_agent = NULL
) {
  check_dots(...)
  context <- robots_context_input(robots_context)
  findings <- validate_sitemap_core(
    x,
    plural = NULL,
    mode = check_choice(mode),
    user_agent = user_agent,
    limits = limits,
    index_limits = index_limits,
    policy = policy,
    # The context is the request for this check. An absent `robotstxtr` still
    # warns and skips, as everywhere else.
    check_robots = TRUE,
    robots = context,
    ruleset = NULL,
    pages = page_settings(
      inspect_pages,
      page_sample,
      check_choice(page_mode),
      page_limits,
      page_user_agent
    )
  )
  findings_add_robots_context(findings, context)
}
