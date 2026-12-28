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
# that number as its `streamed_row_count` attribute, and what `sitemaps` holds
# of each as `streamed_sitemaps` (R/row-digests.R).
stream_delivery <- function(on_urls) {
  delivery <- new.env(parent = emptyenv())
  delivery$on_urls <- on_urls
  delivery$n_rows <- 0
  delivery$sitemaps <- new_entries()
  delivery
}

# The callback gets the rows as audit_urls() would have them.
deliver_rows <- function(delivery, rows, source, rss = logical(nrow(rows))) {
  rows <- project_typed_rows(rows, rss)
  record_streamed(delivery, rows)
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
  leaves$parts <- new_entries()
  leaves$layer_sink <- layer_sink_new()
  leaves$take <- function(rows, source, leaf) {
    rss <- rep(identical(leaf$variant, "rss2.0"), nrow(rows))
    deliver_rows(run$delivery, rows, source, rss)
    add_entry(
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

# The audit of one source that stops where read_sitemap() does: with the error
# of a source that cannot be read. For a report, which has one source.
audit_or_stop <- function(
  x,
  mode,
  user_agent,
  limits,
  index_limits,
  policy,
  offline
) {
  check_options()
  sources <- sitemap_public_source_records(x)
  run <- source_run(
    user_agent,
    limits,
    index_limits,
    policy,
    rows = TRUE,
    checks = list(
      mode = mode,
      rulesets = audit_checks_input(NULL, NULL, NULL, NULL)$rulesets
    ),
    offline = check_offline(offline, sources, logical())
  )
  source <- sources[1L, , drop = FALSE]
  with_phase("combine", NA, {
    src <- resolve_or_fail(source, run, open_source(source, run))
    out <- for_one_source(source, source_rows(src))
    audit_result(
      c(out, list(findings = recorded_findings(src, run))),
      run,
      "sitemap",
      option_evidence(robots = FALSE, pages = FALSE, root = FALSE)
    )
  })
}

# The rows side of an audit. A streamed one keeps none: the leaves of an index
# were delivered as they were read, and a single document is delivered here,
# also one without a row.
audit_rows <- function(src, run) {
  out <- source_rows(src)
  if (is.null(run$delivery)) {
    return(out)
  }
  if (!is_index_source(src)) {
    deliver_rows(run$delivery, out$rows, out$sources, out$rss)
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
#' `audit_findings()` equals [validate_sitemap()] on the same source and `mode`,
#' unless `checks` adds others.
#' The audit also carries the per-source fetch metadata, the non-fatal parse
#' problems, and — for an expanded sitemap index — the discovery tree.
#' A source failure produces a problem and a finding without stopping the
#' audit. The finding identifies the layer that failed. For example, an
#' unreachable source fails at fetch, an empty archive at decompression,
#' and a text sitemap that cannot be decoded at classification.
#'
#' A source that cannot be read never stops the call, also when it is the only
#' one. Several sources are audited each by itself. So the URLs of a sitemap
#' that two of them lead to, such as an index and a sitemap that it lists, are
#' there twice.
#'
#' With `from = "root"`, `x` is a site root instead, and the audit starts with
#' the discovery [discover_sitemaps()] runs: robots.txt `Sitemap:` directives
#' (or the text you pass as `robots_txt`) and the guessed-path catalog. Each
#' candidate discovery accepted is then audited from the response discovery
#' already fetched, and the result also carries discovery's own findings:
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
#'     root, stays a `rejected` row of `audit_tree()` and is never a finding;
#'   \item when no sitemap could be read because the site itself could not be
#'     (its address was refused, it asked for a login, it timed out), one
#'     finding with the site as its subject says why, and whether the request
#'     had your login. A site that answers and has no sitemap gets no finding.
#' }
#'
#' `audit_tree()` then holds the discovery tree, with every candidate and any
#' expanded index children, as [discover_sitemaps()] would return it.
#'
#' @section Choosing what to check:
#' The sitemap's own checks, by the rules of sitemaps.org, always run. To look
#' at some of them alone, filter the findings by `layer`. `checks` adds others
#' to the same audit, without reading a sitemap again:
#'
#' \itemize{
#'   \item `"google"`, `"bing"`, `"yandex"`: the rules of that engine, as
#'     [validate_sitemap_ruleset()] applies them. They need no request.
#'   \item `"robots"`: whether robots.txt allows each listed URL and the sitemap
#'     itself (of an index, not the sitemaps it lists), as [validate_sitemap()]
#'     checks with `check_robots = TRUE`. It
#'     requests the robots.txt of each site once, as [validate_sitemap()]
#'     describes. It needs the optional `robotstxtr` package, version 0.4.0 or
#'     later, and without it is skipped with a warning. The findings of
#'     `"google"`, `"bing"` and `"yandex"` are about that engine's own crawler:
#'     Googlebot, Bingbot and Yandex. Those of the sitemaps.org rules are about
#'     the group `*`, and so are those of an engine whose crawler has no group
#'     in robots.txt. The message about a blocked URL names the group that
#'     blocks it. A crawler that you name in `robots_user_agent` or
#'     `robots_context` holds for all of them.
#'   \item `"all"`: every check this version of sitemapr has. A later version
#'     can have more. A job that needs steady results should name its checks.
#' }
#'
#' `"robots"` is not `use_robots`. With `from = "root"`, `use_robots` finds
#' sitemaps through robots.txt, and `"robots"` checks whether URLs are allowed.
#' The check requests robots.txt again for itself, without your headers and
#' credentials, and uses what `use_robots` read with them only where the site
#' answers it with `401` or `403` (see [request_policy()]). A `robots_txt` that
#' you supply serves both, so you can test a draft of it.
#'
#' With an engine in `checks`, `audit_findings()` has one row per problem and a
#' column `rulesets` that names the rules it falls under. A problem that an
#' engine rates differently has another row for it, and a problem that an engine
#' does not mind is without its name:
#'
#' | code | severity | rulesets |
#' |---|---|---|
#' | `PROTOCOL_PRIORITY_OUT_OF_RANGE` | info | `sitemaps.org, google, bing` |
#' | `PROTOCOL_PRIORITY_OUT_OF_RANGE` | warning | `yandex` |
#' | `PROTOCOL_URL_DECODED_TOO_LONG` | error | `yandex` |
#'
#' `audit_findings(audit, ruleset = "google")` returns all that one engine makes
#' of the sitemap. The printed audit and [report_sitemap()] name the checks that
#' did not run and how to add them.
#'
#' @param x The URLs of one or more sitemaps or the paths of local files, up to
#'   25 different ones. `options(sitemapr.max_sources = )` sets another limit,
#'   or `Inf`. With `from = "root"`, the URL of one site.
#' @param mode `"strict"` (the default) or `"non-strict"`, passed through to the
#'   findings projection exactly as [validate_sitemap()] uses it.
#' @param collect When `TRUE` (the default) the tidy URL rows from every source
#'   are collected into the returned `urls` component. When
#'   `FALSE` the audit runs in STREAMING mode: each completed leaf sitemap's
#'   rows are handed to `on_urls` (if supplied) and then discarded, so peak
#'   retained-row memory is bounded to a single leaf rather than the whole
#'   hierarchy. This lets a valid protocol-scale sitemap index be processed
#'   without materializing one combined in-memory table.
#' @param on_urls Optional streaming callback `function(rows, source)`, called
#'   once for each sitemap that was read, in the order in which they are read,
#'   also for one without URLs. The sitemaps in a `.tar.gz` archive come
#'   together, in one call. It is not called for an index or for a sitemap that
#'   could not be read. `rows` has the columns and the types of
#'   [audit_urls()], and `source` is the row of [audit_sources()] about that
#'   sitemap. Supplying it activates streaming mode
#'   (as if `collect = FALSE`). An error thrown by the callback aborts the audit
#'   cleanly with a classed `sitemapr_stream_callback_error` condition naming
#'   the leaf; the accumulator is not left half-updated.
#' @param from `"sitemap"` (the default): `x` is one or more sitemap URLs or
#'   local files. `"root"`: `x` is a single site-root URL, discovered first.
#' @param use_robots,use_known_paths,robots_txt With `from = "root"`, the
#'   discovery sources, as in [discover_sitemaps()]. Without it they have no
#'   effect, so to change them is an error. `robots_txt` supplies the
#'   robots.txt text instead of fetching it, so the findings name
#'   `"supplied robots_txt"` as the declaring source. The `"robots"` check in
#'   `checks` uses that text for the site too.
#' @param coverage Set to `TRUE` on both captures to retain XML location and
#'   discovery evidence for [compare_sitemap_audits()]. Defaults to `FALSE`.
#'   The optional `url_coverage` attribute adds no requests or component rows.
#' @param checks What to check beside the sitemap's own rules: any of
#'   `"google"`, `"bing"`, `"yandex"` and `"robots"`, or `"all"`. `NULL` (the
#'   default) adds nothing. See the section Choosing what to check.
#' @param ruleset_context How the sitemap was submitted, from
#'   [ruleset_context()], for the engine rules that depend on it, as in
#'   [validate_sitemap_ruleset()]. For an index it holds for the sitemaps it
#'   lists too. It needs an engine in `checks`.
#' @param robots_user_agent,robots_context The one crawler that the `"robots"`
#'   check is for, as in [validate_sitemap_ruleset()]: its name in robots.txt,
#'   `"*"` for the group for all, or a [robots_context()]. `NULL` (the default)
#'   checks for the own crawler of each engine in `checks`. They need `"robots"`
#'   in `checks`.
#' @inheritParams read_sitemap
#' @inheritSection validate_sitemap Finding codes
#' @inheritSection read_sitemap Errors
#' @inheritSection read_sitemap Printing text from a sitemap
#' @return A [sitemap_audit()] object: a classed list with the components
#'   `urls`, `findings`, `sources`, `problems`, and `tree`. Access them with
#'   [audit_urls()], [audit_findings()], [audit_sources()], [audit_problems()],
#'   and [audit_tree()]. In streaming mode (`collect = FALSE` or a supplied
#'   `on_urls`) the `urls` component is the empty row schema — the rows were
#'   streamed out per leaf — and carries the total number of streamed rows as
#'   its `"streamed_row_count"` attribute, and what [compare_sitemap_audits()]
#'   needs to tell whether they changed; `findings`, `sources`, `problems`,
#'   and `tree` are UNCHANGED from a collected audit, so index-protocol findings
#'   stay complete because they are derived incrementally per leaf.
#' @seealso [read_sitemap()] and [validate_sitemap()] for the equivalent
#'   two-call path, and [report_sitemap()], which takes the returned object as
#'   its `audit`.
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
#' # The same with the rules of two engines, each problem in one row.
#' audit <- audit_sitemap(path, checks = c("google", "yandex"))
#' audit_findings(audit)[c("code", "severity", "rulesets")]
#' audit_findings(audit, ruleset = "yandex")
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
#' if (interactive()) {
#'   # Audit a site from its root: discovery, then every declared sitemap.
#'   audit_findings(audit_sitemap("https://example.com", from = "root"))
#'
#'   # Check what a draft robots.txt declares before deploying it.
#'   audit_sitemap(
#'     "https://example.com",
#'     from = "root",
#'     robots_txt = "Sitemap: https://example.com/news.xml",
#'     use_known_paths = FALSE
#'   )
#' }
audit_sitemap <- function(
  x,
  ...,
  from = c("sitemap", "root"),
  checks = NULL,
  mode = c("strict", "non-strict"),
  ruleset_context = NULL,
  robots_user_agent = NULL,
  robots_context = NULL,
  use_robots = TRUE,
  use_known_paths = TRUE,
  robots_txt = NULL,
  collect = TRUE,
  on_urls = NULL,
  coverage = FALSE,
  user_agent = default_user_agent(),
  limits = fetch_limits(),
  index_limits = NULL,
  policy = request_policy(),
  max_active = NULL,
  offline = FALSE
) {
  check_dots(...)
  check_switch(collect, "collect")
  check_switch(coverage, "coverage")
  # Refuse a bad cap before any fetch.
  check_options()
  evidence <- if (coverage) {
    list2env(list(documents = list()), parent = emptyenv())
  }
  user_agent <- check_user_agent_arg(user_agent, "user_agent")
  mode <- check_choice(mode)
  from <- check_choice(from)
  policy <- policy_set_max_active(policy, max_active)
  wanted <- audit_checks_input(
    checks,
    ruleset_context,
    robots_user_agent,
    robots_context
  )
  robots_txt <- check_root_call(robots_txt, from, use_robots, use_known_paths)
  sources <- if (identical(from, "sitemap")) sitemap_public_source_records(x)
  offline <- check_offline(
    offline,
    sources,
    c(
      "from = \"root\"" = identical(from, "root"),
      audit_checks_offline(checks, offline)
    )
  )
  delivery <- audit_delivery(collect, on_urls)
  robots_ctx <- resolve_robots_context(
    wanted$robots,
    wanted$robots_axis,
    supplied = !is.null(robots_txt),
    rulesets = names(wanted$rulesets)
  )
  optional <- option_evidence(
    robots = wanted$robots,
    pages = FALSE,
    root = identical(from, "root"),
    skipped = wanted$robots && is.null(robots_ctx)
  )
  run <- source_run(
    user_agent,
    limits,
    index_limits,
    policy,
    rows = TRUE,
    checks = list(
      mode = mode,
      rulesets = wanted$rulesets,
      robots_ctx = robots_ctx
    ),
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
        robots_txt = robots_txt_setting(use_robots, robots_txt)
      )
      from <- sprintf("root (%s)", setting_text(start))
    }
    audit_result(combined, run, from, optional, robots_context)
  })
}

# Streaming mode: bound retained row memory to a single leaf. Active when the
# caller opts out of collection or supplies a per-leaf callback.
audit_delivery <- function(collect, on_urls) {
  if (!is.null(on_urls) && !is.function(on_urls)) {
    abort(
      "`on_urls` must be a function of (rows, source) or NULL.",
      class = "sitemapr_bad_input"
    )
  }
  if (!collect || !is.null(on_urls)) stream_delivery(on_urls)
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
# audit started, "sitemap" or "root (<settings>)", and `optional` the evidence
# of the checks it left out (option_evidence()).
audit_result <- function(
  combined,
  run,
  from,
  optional,
  robots_context = NULL
) {
  # In streaming mode the rows were consumed per leaf, so `urls` is the empty
  # schema; the count of rows streamed out is recorded as an attribute.
  urls <- project_typed_rows(combined$rows, combined$rss)
  if (!is.null(run$delivery)) {
    attr(urls, "streamed_row_count") <- run$delivery$n_rows
    attr(urls, "streamed_sitemaps") <- streamed_sitemaps(run$delivery)
  }

  found <- audit_tables(combined$findings, run, from, optional, robots_context)
  audit <- sitemap_audit(
    urls = urls,
    findings = found$shown,
    sources = combined$sources,
    problems = rbind(combined$problems, call_problems(run$policy)),
    tree = combined$tree
  )
  attr(audit, "ruleset_findings") <- found$views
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
