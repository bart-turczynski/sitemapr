# read_sitemap() entry point (Layer C; architecture.md §7, PRD §1).
#
# The public parse entry point. It resolves a single source (a sitemap URL or a
# local file path), classifies its bytes with the format sniffer, and dispatches
# to the format parser (XML urlset/index, text, gzip, local tar.gz) to produce
# the tidy row tibble. The result carries two attributes (architecture.md §7):
#   - `sources`  : the per-source fetch-metadata records (one row each).
#   - `problems` : the non-fatal `parse_problems()` companion table.
#
# Conditions, never findings (architecture.md §3). The parse API NEVER returns
# a validation findings tibble — that is `validate_sitemap()`'s job. An
# entry-point failure is a CLASSED ERROR: a transport/SSRF/timeout failure
# propagates from `fetch_source()`; a non-2xx terminal status becomes
# `sitemapr_http_error` with the URL and the HTTP status; unsupported content
# becomes `sitemapr_unsupported_format`.
#
# A sitemapindex is expanded recursively by the index-expansion engine
# (R/index-expansion.R): each child is fetched and parsed so its rows carry
# per-child provenance, with cycle detection, a depth cap, a child-count cap,
# and child deduplication. Bounded-traversal events (cycles, depth/count caps,
# nested indexes) are recorded as `problems`, never findings — the stable
# INDEX_* finding codes are `validate_sitemap()`'s job (Layer F).

# Non-fatal problems within a document: undecodable text lines, or XML entries
# with no usable loc, on `ref`.
document_problems <- function(parsed, ref) {
  combine_problems(list(
    parsed$problems,
    missing_loc_problems(parsed$missing_locs, ref)
  ))
}

# A zero-row source-metadata frame, used when a batched read has no successful
# sources but still needs the `sources` attribute schema.
empty_source_metadata <- function() {
  source_metadata()[0L, , drop = FALSE]
}

# Row-bind source-metadata records, preserving the schema when none exist.
combine_source_metadata <- function(parts) {
  parts <- parts[!vapply(parts, is.null, logical(1L))]
  if (length(parts) == 0L) {
    return(empty_source_metadata())
  }
  do.call(rbind, parts)
}

# ---- the rows of a resolved source -------------------------------------------

# What read_sitemap() makes of a resolved source (R/resolve-source.R): a list of
# the faithful `rows` (typed later, ADR-004), the `sources` table, the
# `problems` and the `tree` of an expanded index. A source that cannot be read
# raises its condition.
source_rows <- function(src) {
  if (!is.null(src$failure)) {
    rlang::cnd_signal(src$failure)
  }
  with_phase("rows", src$base, document_rows(src))
}

document_rows <- function(src) {
  archive <- src$archive
  if (!is.null(archive$failure)) {
    rlang::cnd_signal(archive$failure)
  }
  if (!is.null(archive)) {
    return(row_output(archive$rows, src$meta, archive$problems))
  }
  if (!is.null(src$ex)) {
    return(index_row_output(src))
  }
  parsed <- parse_dispatch(src$decoded)
  problems <- document_problems(parsed, src$base)
  unread <- count_listed_sitemaps(parsed$children)
  if (unread > 0L) {
    problems <- rbind(unread_children_problem(unread, src$base), problems)
  }
  row_output(
    parsed$rows,
    src$meta,
    problems,
    rss = rep(identical(parsed$variant, "rss2.0"), nrow(parsed$rows))
  )
}

row_output <- function(
  rows = empty_sitemap_rows(),
  sources = NULL,
  problems = empty_problems(),
  tree = empty_sitemap_tree(),
  rss = logical(nrow(rows))
) {
  list(
    rows = rows,
    sources = sources,
    problems = problems,
    tree = tree,
    rss = rss
  )
}

# Whether each row of an index comes from an RSS feed. `leaves` is as in
# expand_index().
rss_leaf_rows <- function(leaves) {
  rss <- vapply(leaves, function(x) identical(x$variant, "rss2.0"), NA)
  rep(rss, vapply(leaves, `[[`, 0L, "n"))
}

# The rows of an index are those of its children. Its own fetch record comes
# before theirs.
index_row_output <- function(src) {
  ex <- src$ex
  row_output(
    ex$rows,
    if (is.null(ex$sources)) src$meta else rbind(src$meta, ex$sources),
    rbind(
      ex$problems,
      expanded_missing_loc_problems(
        src$decoded$missing_locs,
        src$base,
        ex$no_loc_indexes
      )
    ),
    ex$tree,
    rss_leaf_rows(ex$leaves)
  )
}

# How many sitemaps an index lists. An entry without a loc names none, and one
# listed twice counts once, as an online call fetches it once. NULL, for a
# document that is no index, gives 0.
count_listed_sitemaps <- function(children) {
  loc <- as.character(children$loc)
  named <- !is.na(loc) & nzchar(trim_space(loc))
  length(distinct_children(loc[named])$locs)
}

# The notice of an offline call about the `n` sitemaps that an index lists, for
# a problem and a finding alike.
unread_children_message <- function(n) {
  sprintf(
    "Offline: the %d %s this index lists %s not read.",
    n,
    if (n == 1L) "sitemap" else "sitemaps",
    if (n == 1L) "was" else "were"
  )
}

unread_children_problem <- function(n, path) {
  parse_problems(
    severity = "warning",
    category = "index-expansion",
    subject_ref = path,
    message = unread_children_message(n)
  )
}

# Public entry-point input guard. `create_source_records()` owns URL/path
# normalization. `plural` is the function that takes several sources, for one
# that takes a single one, and NULL for a function that takes several itself.
sitemap_public_source_records <- function(x, plural = NULL) {
  if (
    !is.character(x) ||
      length(x) == 0L ||
      anyNA(x) ||
      !all(nzchar(x))
  ) {
    abort(
      if (is.null(plural)) {
        "`x` must be a non-empty character vector of sitemap sources."
      } else {
        "`x` must be one sitemap address or path, as text."
      },
      class = "sitemapr_bad_input"
    )
  }
  if (!is.null(plural) && length(x) > 1L) {
    abort(
      sprintf(
        "`x` must be one sitemap, not %d. For several, use `%s`.",
        length(x),
        plural
      ),
      class = "sitemapr_bad_input"
    )
  }
  create_source_records(x, as = "sitemap")
}

# Turn one batched read failure into the parse-layer `problems` attribute.
read_source_failure_problem <- function(source, cnd) {
  category <- source_failures[[source_failure_class(cnd)[[1L]]]]
  subject <- source$normalized_url[[1L]]
  parse_problems(
    severity = "warning",
    category = category,
    subject_ref = subject,
    message = sprintf(
      "Submitted sitemap source %s failed: %s",
      message_text(subject),
      conditionMessage(cnd)
    ),
    reason_code = fetch_reason_code(cnd),
    lines = TRUE
  )
}

# The output of a source that could not be read: its problem.
failed_row_output <- function(source, cnd) {
  row_output(problems = read_source_failure_problem(source, cnd))
}

read_one_source <- function(source, run) {
  source_rows(resolve_source(source, run))
}

# Read several sources, continuing after one that fails.
read_sitemap_batch <- function(sources, run) {
  outs <- lapply(seq_len(nrow(sources)), function(i) {
    source <- sources[i, , drop = FALSE]
    out <- catch_source_failure(among_several(read_one_source(source, run)))
    if (inherits(out, "condition")) failed_row_output(source, out) else out
  })
  combine_row_outputs(outs)
}

# Join the outputs of several sources, in order. None gives empty tables.
combine_row_outputs <- function(outs) {
  field <- function(name) lapply(outs, `[[`, name)
  row_output(
    do.call(rbind, c(list(empty_sitemap_rows()), field("rows"))),
    combine_source_metadata(field("sources")),
    combine_problems(field("problems")),
    audit_combine_trees(field("tree")),
    as.logical(unlist(field("rss")))
  )
}

#' Read a sitemap into a tidy tibble of URLs
#'
#' Parses a sitemap source — a sitemap URL or a local sitemap file — into the
#' tidy row tibble: one row per URL with `loc`, `lastmod`,
#' `changefreq`, `priority`, the `images`/`video`/`news`/`alternates` extension
#' list-columns, and `source_sitemap` provenance. Supported formats are XML
#' `urlset` and `sitemapindex`, RSS 2.0 and Atom 0.3/1.0 feeds, the plain-text
#' format, transparent gzip (`.xml.gz`/`.txt.gz`), and — local files only —
#' bounded `.tar.gz` archives. A feed is parsed into the same row schema, one
#' row per item/entry.
#'
#' The result carries a `sources` attribute (the per-source fetch-metadata
#' records) and a `problems` attribute (a tibble of non-fatal issues such as
#' skipped archive members, unfetchable index children, entries with no usable
#' address or with a second one that is not read, or a source of
#' `read_sitemaps()` that failed). A `<lastmod>` that leaves out the month, day
#' or time is read as the first one, so `2024` becomes 2024-01-01. In an RSS
#' feed, `lastmod` is the `<pubDate>`, read as an RFC 822 date only.
#' `read_sitemap()` never returns a validation findings tibble; use
#' `validate_sitemap()` for that.
#'
#' For a sitemap index, `read_sitemap()` follows child sitemaps recursively,
#' detects cycles and applies the depth and count limits in `index_limits`.
#' Each row identifies its source sitemap, and [sitemap_sources()] lists the
#' address each one was read from. An index in a local file is followed in the
#' same way: its `<loc>`s are addresses on the web, so its children are fetched,
#' even when a file with the same name lies next to it. Pass such files as
#' sources of their own to read them instead.
#'
#' With `offline = TRUE` nothing is fetched. The children of an index are then
#' not read, and [sitemap_problems()] has a warning that says so.
#'
#' A `<url>` with an empty or missing `<loc>` stays a row without a URL, and so
#' does a feed entry without a link. An element that looks like an entry and is
#' none is skipped: one outside the sitemap's namespace, such as
#' `<url xmlns="">`, a `<sitemap>` in a `<urlset>`, a `<URL>` in capitals, or an
#' RSS `<item>` outside the `<channel>`. An address that uses an XML entity from
#' another file is not read. [sitemap_problems()] records each of these, listing
#' up to 100 such entries of a kind per sitemap and then counting the rest.
#'
#' `read_sitemap()` takes one source, and one that cannot be read stops the call
#' with an error. `read_sitemaps()` takes one or more, and never stops for a
#' source. One that cannot be read gives no rows and one row in
#' [sitemap_problems()], and the others are read. But an `x` that can't be an
#' address, such as `"https://a.test:99999/"`, is an error in the call, and
#' stops it before anything is read. A source that is given twice is read once.
#' Each is read by itself, so the rows of a sitemap that two of them lead to,
#' such as an index and a sitemap that it lists, are there twice. To join
#' several sources, use `read_sitemaps()`: tables that you bind together
#' yourself lose their problems.
#'
#' @section Errors:
#' Every error has the class `sitemapr_error`, and [sitemapr_conditions] lists
#' the classes below it. An error that sitemapr did not foresee, a
#' `sitemapr_internal_error`, is a bug in the package: it ends the call, and no
#' partial result is returned.
#'
#' @section Printing text from a sitemap:
#' A message, in a table or in a condition, is safe to print. It shows control
#' characters and marks that turn the direction of text, such as `U+202E`,
#' percent-encoded: a sitemap or a server could otherwise use them to change
#' what a terminal shows. The columns with data, such as `loc`, `subject_ref`
#' and `evidence`, have the text as the document has it, so clean it before you
#' write it to a terminal with `cat()`.
#'
#' @param x The URL of a sitemap or the path of a local file (`.xml`, `.txt`,
#'   `.gz`, or `.tar.gz`). `read_sitemaps()` takes several, up to 25 different
#'   ones. `options(sitemapr.max_sources = )` sets another limit, or `Inf`.
#' @param ... Not used. All arguments after it need their name.
#' @param user_agent The User-Agent header for HTTP fetches. Defaults to the
#'   package User-Agent.
#' @param limits Network limits for HTTP fetches, as from `fetch_limits()`.
#' @param index_limits Sitemapindex-expansion bounds (recursion depth and
#'   per-index child-count cap), as from `index_limits()`. Defaults to
#'   `index_limits()`.
#' @param policy A [request_policy()] applied to every HTTP hop (root,
#'   robots.txt, discovery, redirects, and index children) — configure custom
#'   headers, authentication, retry/backoff, and per-host throttling there. The
#'   requests of the robots check follow only its `safety_level`,
#'   `fetch_allow_ranges` and `User-Agent`. Defaults to the no-op policy.
#' @param max_active How many of the sitemaps that an index lists may be fetched
#'   at once. `NULL`, the default, leaves it to `policy`, where the default is
#'   one at a time. See [request_policy()].
#' @param offline By default, a sitemap index in a local file has the sitemaps
#'   it lists fetched from the web. Set to `TRUE` to read local files only and
#'   fetch nothing. What a file refers to on the web, such as the children of an
#'   index, is then left out and reported as not read. A source that is not a
#'   local file stops the call with a `sitemapr_offline` error, and so does
#'   another argument that needs the web, such as `inspect_pages = TRUE`.
#' @return A tibble of URL rows with `sources` and `problems` attributes.
#' @export
#' @examples
#' # Read a local sitemap file into a tidy tibble of URLs.
#' xml <- paste0(
#'   '<urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">',
#'   '<url><loc>https://example.com/</loc>',
#'   '<lastmod>2024-01-01</lastmod></url>',
#'   '<url><loc>https://example.com/about</loc></url>',
#'   '</urlset>'
#' )
#' path <- tempfile(fileext = ".xml")
#' writeLines(xml, path)
#' read_sitemap(path)
#'
#' # Check an index on disk without fetching the sitemaps it lists.
#' index <- paste0(
#'   '<sitemapindex xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">',
#'   '<sitemap><loc>https://example.com/news.xml</loc></sitemap>',
#'   '</sitemapindex>'
#' )
#' writeLines(index, path)
#' sitemap_problems(read_sitemap(path, offline = TRUE))
#'
#' # Read directly from a sitemap URL; a top-level index expands recursively.
#' if (interactive()) {
#'   read_sitemap("https://example.com/sitemap.xml")
#' }
read_sitemap <- function(
  x,
  ...,
  user_agent = default_user_agent(),
  limits = fetch_limits(),
  index_limits = NULL,
  policy = request_policy(),
  max_active = NULL,
  offline = FALSE
) {
  check_dots(...)
  read_sitemap_core(
    x,
    plural = "read_sitemaps()",
    user_agent = user_agent,
    limits = limits,
    index_limits = index_limits,
    policy = policy,
    max_active = max_active,
    offline = offline
  )
}

#' @rdname read_sitemap
#' @export
read_sitemaps <- function(
  x,
  ...,
  user_agent = default_user_agent(),
  limits = fetch_limits(),
  index_limits = NULL,
  policy = request_policy(),
  max_active = NULL,
  offline = FALSE
) {
  check_dots(...)
  read_sitemap_core(
    x,
    plural = NULL,
    user_agent = user_agent,
    limits = limits,
    index_limits = index_limits,
    policy = policy,
    max_active = max_active,
    offline = offline
  )
}

# The one implementation of both. `plural` is as in
# sitemap_public_source_records(): the function for one source stops where that
# cannot be read, and the one for several never does (#147).
read_sitemap_core <- function(
  x,
  plural,
  user_agent,
  limits,
  index_limits,
  policy,
  max_active,
  offline
) {
  user_agent <- check_user_agent_arg(user_agent, "user_agent")
  # Refuse a bad cap before any fetch.
  check_options()
  policy <- policy_set_max_active(policy, max_active)
  sources <- sitemap_public_source_records(x, plural)

  run <- source_run(
    user_agent,
    limits,
    index_limits,
    policy,
    rows = TRUE,
    offline = check_offline(offline, sources)
  )
  with_phase("combine", NA, {
    out <- if (is.null(plural)) {
      read_sitemap_batch(sources, run)
    } else {
      for_one_source(sources, read_one_source(sources, run))
    }
    result <- project_typed_rows(out$rows, out$rss)
    attr(result, "sources") <- out$sources
    attr(result, "problems") <- rbind(
      out$problems,
      call_problems(run$policy)
    )
    result
  })
}
