# audit_sitemap(): rows and findings from one pass (SITE-zkjoglmx, #68).
#
# Calling read_sitemap() and then validate_sitemap() fetches and parses every
# source twice. An audit resolves each source once (R/resolve-source.R) and puts
# both projections on the result: the URL rows (source_rows()) and the findings
# (source_findings()). They are the functions the two single calls use, so on
# any source they read, an audit has the same rows and the same findings.
#
# This file joins the two, over one source or several, and delivers the rows of
# a streamed audit.

# ---- streaming ---------------------------------------------------------------

# Where a streamed audit's rows go: the user callback (or NULL), and how many
# rows went, over all sources of the call. The empty `urls` component carries
# that number as its `streamed_row_count` attribute.
stream_delivery <- function(on_urls) {
  delivery <- new.env(parent = emptyenv())
  delivery$on_urls <- on_urls
  delivery$n_rows <- 0
  delivery
}

deliver_rows <- function(delivery, rows, source) {
  if (!is.null(delivery$on_urls)) {
    stream_emit_leaf(delivery$on_urls, rows, source)
  }
  delivery$n_rows <- delivery$n_rows + nrow(rows)
}

# What takes each leaf of an index in a streamed audit, in expand_index()'s
# place for them. `take()` hands the rows to the callback and checks them, and
# nothing holds them after that. So a check of rows that a caller asks for has
# to happen here. Where the rows are kept, index_rows_parts() checks each leaf
# in the same way. The findings are sorted in the end.
leaf_consumer <- function(run) {
  leaves <- new.env(parent = emptyenv())
  leaves$parts <- list()
  leaves$layer_sink <- layer_sink_new()
  leaves$take <- function(rows, source, leaf) {
    deliver_rows(run$delivery, rows, source)
    leaves$parts <- c(
      leaves$parts,
      index_leaf_parts(rows, leaf, run$checks, leaves$layer_sink)
    )
  }
  leaves
}

# ---- one source --------------------------------------------------------------

# Rows and findings of one source. read_sitemap() and validate_sitemap() differ
# in what is fatal: an unsupported root is an error for the one and a finding
# for the other. So each side fails for itself, and what fails is recorded, as a
# problem or as a finding. `findings` is a list of views (R/ruleset-views.R).
# `src` is given for a source that is open already.
audit_one_source <- function(source, run, src = open_source(source, run)) {
  src <- resolve_or_fail(source, run, src)
  out <- catch_source_failure(audit_rows(src, run))
  if (inherits(out, "condition")) {
    out <- failed_row_output(source, out)
  }
  c(out, list(findings = recorded_findings(src, run)))
}

# The rows side of an audit. A streamed one keeps none: the leaves of an index
# were delivered as they were read, and a single document is delivered here.
audit_rows <- function(src, run) {
  out <- source_rows(src)
  if (is.null(run$delivery)) {
    return(out)
  }
  if (is.null(src$leaves) && nrow(out$rows) > 0L) {
    deliver_rows(run$delivery, out$rows, out$sources)
  }
  out$rows <- empty_sitemap_rows()
  out$rss <- logical()
  out
}

# Combine already-assembled discovery trees, preserving the empty schema.
audit_combine_trees <- function(parts) {
  parts <- parts[vapply(parts, nrow, integer(1L)) > 0L]
  if (length(parts) == 0L) {
    return(empty_sitemap_tree())
  }
  do.call(rbind, parts)
}

#' Audit a sitemap in a single pass
#'
#' Resolves each sitemap source — a sitemap URL or a local sitemap file — just
#' ONCE and derives both the tidy URL table and the validation findings from
#' that single resolved artifact, returning them together as a [sitemap_audit()]
#' object. It is the single-pass equivalent of calling [read_sitemap()] and
#' [validate_sitemap()] separately: it fetches every remote root (and every
#' sitemap-index child) once instead of twice, and the two projections are
#' guaranteed to describe the same snapshot of the source.
#'
#' `audit_urls()` on the result equals [read_sitemap()] on the same source, and
#' `audit_findings()` equals [validate_sitemap()] on the same source and `mode`.
#' The audit also carries the per-source fetch metadata, the non-fatal parse
#' problems, and — for an expanded sitemap index — the discovery tree.
#' A source failure produces a problem and a finding without stopping the
#' audit. The finding identifies the layer that failed. For example, an
#' unreachable source fails at fetch, an empty archive at decompression,
#' and a text sitemap that cannot be decoded at classification.
#'
#' With `from = "root"`, `x` is a site root instead, and the audit starts with
#' the discovery [sitemap_tree()] runs: robots.txt `Sitemap:` directives (or the
#' text you pass as `robots_txt`) and the guessed-path catalog. Each candidate
#' discovery accepted is then audited from the response discovery already
#' fetched, and the result also carries discovery's own findings (ADR-012):
#'
#' \itemize{
#'   \item a robots-declared sitemap is always audited. One that fails to fetch
#'     is the fetch finding a submitted sitemap would get (`FETCH_TIMEOUT`,
#'     `FETCH_REDIRECT_LIMIT`, `FETCH_SSRF_BLOCKED` for a fetch the policy
#'     refused, or `FETCH_FAILED` for a non-2xx status or an unreachable host),
#'     and its source-level
#'     findings (those, and `UNSUPPORTED_HTML_MASQUERADE`, `UNSUPPORTED_ROOT`,
#'     `UNSUPPORTED_FORMAT`, `UNSUPPORTED_MALFORMED_GZIP`) name the robots.txt
#'     that declared it;
#'   \item a robots-declared sitemap on another host than the robots.txt that
#'     declares it yields the info finding
#'     `DISCOVERY_ROBOTS_SITEMAP_CROSS_HOST`, whether or not it works;
#'   \item a guessed path is audited only when its body is a recognized sitemap
#'     format (gzip, a `urlset` or `sitemapindex`, a feed, or text holding a
#'     URL). A guess that 404s, or answers with an HTML page or another XML
#'     root, stays a row of `audit_tree()` (`rejected`, or `accepted` with no
#'     page count) and is never a finding.
#' }
#'
#' `audit_tree()` then holds the discovery tree, with every candidate and any
#' expanded index children, as [sitemap_tree()] would return it.
#'
#' @param mode `"strict"` (the default) or `"non-strict"`, passed through to the
#'   findings projection exactly as [validate_sitemap()] uses it.
#' @param collect When `TRUE` (the default) the tidy URL rows from every source
#'   are collected into the returned `urls` component, exactly as before. When
#'   `FALSE` the audit runs in STREAMING mode: each completed leaf sitemap's
#'   rows are handed to `on_urls` (if supplied) and then discarded, so peak
#'   retained-row memory is bounded to a single leaf rather than the whole
#'   hierarchy. This lets a valid protocol-scale sitemap index be processed
#'   without materializing one combined in-memory table.
#' @param on_urls Optional streaming callback `function(rows, source)` invoked
#'   ONCE per completed leaf sitemap with that leaf's tidy rows and its
#'   per-source fetch-metadata record. Supplying it activates streaming mode
#'   (as if `collect = FALSE`). An error thrown by the callback aborts the audit
#'   cleanly with a classed `sitemapr_stream_callback_error` condition naming
#'   the leaf; the accumulator is not left half-updated.
#' @param from `"sitemap"` (the default): `x` is one or more sitemap URLs or
#'   local files. `"root"`: `x` is a single site-root URL, discovered first.
#' @param use_robots,use_known_paths,robots_txt With `from = "root"`, the
#'   discovery sources, as in [sitemap_tree()]. `robots_txt` supplies the
#'   robots.txt text instead of fetching it, so the findings name
#'   `"supplied robots_txt"` as the declaring source.
#' @param coverage Set to `TRUE` on both captures to retain XML location and
#'   discovery evidence for [compare_sitemap_audits()]. Defaults to `FALSE`.
#'   The optional `url_coverage` attribute adds no requests or component rows.
#' @inheritParams read_sitemap
#' @inheritSection read_sitemap Internal errors
#' @return A [sitemap_audit()] object: a classed list with the components
#'   `urls`, `findings`, `sources`, `problems`, and `tree`. Access them with
#'   [audit_urls()], [audit_findings()], [audit_sources()], [audit_problems()],
#'   and [audit_tree()]. In streaming mode (`collect = FALSE` or a supplied
#'   `on_urls`) the `urls` component is the empty row schema — the rows were
#'   streamed out per leaf — and carries the total number of streamed rows as
#'   its `"streamed_row_count"` attribute; `findings`, `sources`, `problems`,
#'   and `tree` are UNCHANGED from a collected audit, so index-protocol findings
#'   stay complete because they are derived incrementally per leaf.
#' @seealso [read_sitemap()] and [validate_sitemap()] for the equivalent
#'   two-call path, and [report_sitemap()], which accepts the returned object.
#' @export
#' @examples
#' xml <- paste0(
#'   '<urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">',
#'   '<url><loc>https://example.com/</loc>',
#'   '<lastmod>2024-01-01</lastmod></url>',
#'   '<url><loc>https://example.com/about</loc></url>',
#'   '</urlset>'
#' )
#' path <- tempfile(fileext = ".xml")
#' writeLines(xml, path)
#'
#' # One pass yields both the URL table and the findings.
#' audit <- audit_sitemap(path)
#' audit_urls(audit)
#' audit_findings(audit)
#'
#' # Streaming: consume each leaf's rows via a callback instead of collecting
#' # them. `urls` comes back empty, with the streamed row count as an attribute.
#' seen <- 0L
#' streamed <- audit_sitemap(
#'   path,
#'   collect = FALSE,
#'   on_urls = function(rows, source) seen <<- seen + nrow(rows)
#' )
#' seen
#' attr(audit_urls(streamed), "streamed_row_count")
#'
#' # Audit a site from its root: discovery, then every declared sitemap.
#' # audit_findings(audit_sitemap("https://example.com", from = "root"))
#'
#' # Check what a draft robots.txt declares before deploying it.
#' # audit_sitemap(
#' #   "https://example.com",
#' #   from = "root",
#' #   robots_txt = "Sitemap: https://example.com/news.xml",
#' #   use_known_paths = FALSE
#' # )
audit_sitemap <- function(
  x,
  mode = c("strict", "non-strict"),
  user_agent = default_user_agent(),
  limits = fetch_limits(),
  index_limits = NULL,
  policy = request_policy(),
  collect = TRUE,
  on_urls = NULL,
  max_active = NULL,
  from = c("sitemap", "root"),
  use_robots = TRUE,
  use_known_paths = TRUE,
  robots_txt = NULL,
  coverage = FALSE,
  offline = FALSE
) {
  check_switch(collect, "collect")
  check_switch(use_robots, "use_robots")
  check_switch(use_known_paths, "use_known_paths")
  check_switch(coverage, "coverage")
  # Refuse a bad cap before any fetch.
  findings_per_code_cap()
  evidence <- if (coverage) {
    list2env(list(documents = list()), parent = emptyenv())
  }
  check_user_agent_arg(user_agent, "user_agent")
  mode <- match.arg(mode)
  from <- match.arg(from)
  policy <- policy_set_max_active(policy, max_active)
  if (!is.null(on_urls) && !is.function(on_urls)) {
    rlang::abort(
      "`on_urls` must be a function of (rows, source) or NULL.",
      class = "sitemapr_bad_input"
    )
  }
  robots_txt <- check_robots_txt_call(robots_txt, from, use_robots)
  sources <- if (identical(from, "sitemap")) sitemap_public_source_records(x)
  root <- c("from = \"root\"" = identical(from, "root"))
  offline <- check_offline(offline, sources, root)
  # Streaming mode: bound retained row memory to a single leaf. Active when the
  # caller opts out of collection or supplies a per-leaf callback.
  delivery <- if (!collect || !is.null(on_urls)) {
    stream_delivery(on_urls)
  }
  run <- source_run(
    user_agent,
    limits,
    index_limits,
    policy,
    rows = TRUE,
    checks = list(mode = mode, rulesets = ruleset_specs()),
    delivery = delivery,
    evidence = evidence,
    offline = offline
  )

  with_phase("combine", NA, {
    combined <- if (identical(from, "root")) {
      audit_sitemap_root(x, run, use_robots, use_known_paths, robots_txt)
    } else {
      audit_sources_of(x, sources, run)
    }
    if (identical(from, "root")) {
      start <- list(
        use_robots = use_robots,
        use_known_paths = use_known_paths,
        robots_txt = robots_txt_setting(use_robots, robots_txt),
        max_candidates = discovery_limits()$max_candidates
      )
      from <- sprintf("root (%s)", setting_text(start))
    }
    audit_result(combined, run, from)
  })
}

# Where the robots.txt of an audit from a site root came from. The hash tells
# two supplied ones apart, without keeping their text.
robots_txt_setting <- function(use_robots, robots_txt) {
  if (!use_robots) {
    return("off")
  }
  if (is.null(robots_txt)) {
    return("fetched")
  }
  paste("supplied", substr(rlang::hash(robots_txt), 1L, 12L))
}

# Mirror read_sitemap()/validate_sitemap(): a scalar source is projected
# directly (so the outputs are byte-for-byte the scalar read/validate output),
# while a submitted vector is combined the same way the batch paths combine.
audit_sources_of <- function(x, sources, run) {
  if (length(x) == 1L) {
    audit_one_source(sources[1L, , drop = FALSE], run)
  } else {
    audit_sitemap_batch(sources, run)
  }
}

# The `sitemap_audit()` of what all sources gave together. `from` is where the
# audit started, "sitemap" or "root (<settings>)".
audit_result <- function(combined, run, from) {
  # In streaming mode the rows were consumed per leaf, so `urls` is the empty
  # schema; the count of rows streamed out is recorded as an attribute.
  urls <- project_typed_rows(combined$rows, combined$rss)
  if (!is.null(run$delivery)) {
    attr(urls, "streamed_row_count") <- run$delivery$n_rows
  }

  root <- !identical(from, "sitemap")
  findings <- add_held_back_findings(combined$findings[[1L]], run)
  findings <- add_call_evidence(
    findings_cap_per_code(findings),
    call_evidence(option_evidence(robots = FALSE, pages = FALSE, root = root))
  )
  audit <- sitemap_audit(
    urls = urls,
    findings = run_manifest_set_settings(
      findings,
      run_settings(run, from = from)
    ),
    sources = combined$sources,
    problems = rbind(combined$problems, held_back_problems(run$policy)),
    tree = combined$tree
  )
  if (!is.null(run$evidence)) {
    attr(audit, "url_coverage") <- list(
      discovery = run$evidence$discovery,
      documents = do.call(rbind, run$evidence$documents)
    )
  }
  audit
}

# Audit several sources, and join what they give as the batched reads and
# validations do.
audit_sitemap_batch <- function(sources, run) {
  outs <- lapply(seq_len(nrow(sources)), function(i) {
    among_several(audit_one_source(sources[i, , drop = FALSE], run))
  })
  audit_combine_outputs(outs, run$checks$rulesets)
}

# Shared with root discovery (R/audit-root.R). An empty list gives every empty
# table.
audit_combine_outputs <- function(outs, rulesets) {
  views <- combine_views(lapply(outs, `[[`, "findings"), rulesets)
  c(combine_row_outputs(outs), list(findings = views))
}
