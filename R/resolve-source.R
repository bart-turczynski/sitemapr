# The one step from a source to its documents (#68; architecture.md §3).
#
# read_sitemap(), validate_sitemap() and audit_sitemap() all start here, so what
# a source is, and which children of an index are read, is decided once:
#
#   open_source()    fetches the source or reads the file, inflates it, and
#                    decodes the document or extracts the archive.
#   expand_source()  fetches and decodes the sitemaps a remote index lists.
#
# Two projections follow, source_rows() (R/read-sitemap.R) and source_findings()
# (R/validate-sitemap.R). An audit wants both. A projection reads no sitemap
# again and leaves the source as it was. The checks may fetch other things: the
# robots.txt files and the pages.
#
# A resolved source is a list, made of what each step learned:
#   source     its row of create_source_records()
#   is_local   whether it is a file
#   failure    the condition of the failed fetch, read or inflation that left it
#              without a document; then it has nothing below
#   policy     the request policy, pinned to the origin of the submitted URL. An
#              index that a redirect led to must not get the credentials, so its
#              children are fetched under this one.
#   final_url  the URL it was read from, NA for a file
#   base       what rows, problems and findings call it: that URL, or the path
#   meta       its row of the `sources` table
#   decoded    the document (R/decode.R), or
#   archive    what came out of a local `.tar.gz` (extract_archive())
#   ex         what expand_index() returned, for a remote index
#   leaves     what a streamed audit made of its leaves (leaf_consumer())

# What one call wants of its sources.
#   rows      whether URL rows are wanted. Without, a text document stays a list
#             of lines, which take a fraction of the memory.
#   checks    NULL, or the checks that are wanted: a list of `mode`, `ruleset`,
#             `robots_ctx` and `page_sink`
#   delivery  NULL, or where a streamed audit's rows go (stream_delivery())
#   evidence  NULL, or the recorder of audit_sitemap(coverage = TRUE)
# An environment and not a list, because a list would evaluate `limits`. Bad
# limits are an error only for a call that fetches something.
source_run <- function(
  user_agent,
  limits,
  index_limits,
  policy,
  rows = FALSE,
  checks = NULL,
  delivery = NULL,
  evidence = NULL
) {
  environment()
}

# ---- first step: the document ------------------------------------------------

# `rec`, a 2xx fetch record that root discovery already made, stands in for the
# fetch.
open_source <- function(source, run, rec = NULL) {
  src <- catch_source_failure({
    src <- obtain_source(source, run, rec)
    with_phase("decode", src$base, decode_source(src, run))
  })
  if (inherits(src, "condition")) failed_source(source, src) else src
}

failed_source <- function(source, cnd) {
  list(source = source, is_local = is_local_source(source), failure = cnd)
}

is_local_source <- function(source) {
  isTRUE(source$is_local_file[[1L]])
}

# The source with its stored `bytes`, not looked at yet.
obtain_source <- function(source, run, rec = NULL) {
  policy <- request_policy_pin(from_caller(run$policy), source)
  url <- source$normalized_url[[1L]]
  if (is_local_source(source)) {
    return(with_phase("read", url, read_local_source(source, policy)))
  }
  if (is.null(rec)) {
    rec <- with_phase(
      "fetch",
      url,
      fetch_source(
        source,
        user_agent = run$user_agent,
        limits = run$limits,
        policy = policy
      )
    )
  }
  if (!is.na(rec$error_class)) {
    rlang::abort(
      sprintf(
        "Entry-point fetch of %s failed with HTTP %s.",
        rec$final_url,
        rec$status
      ),
      class = "sitemapr_entrypoint_error",
      url = rec$final_url,
      status = rec$status
    )
  }
  list(
    source = source,
    is_local = FALSE,
    policy = policy,
    final_url = rec$final_url,
    base = rec$final_url,
    meta = rec,
    bytes = attr(rec, "body")
  )
}

read_local_source <- function(source, policy) {
  path <- source$normalized_url[[1L]]
  assert_local_readable(path)
  size <- file.info(path)$size
  bytes <- read_local_bytes(path, size)
  list(
    source = source,
    is_local = TRUE,
    policy = policy,
    final_url = NA_character_,
    base = path,
    meta = source_metadata(
      requested_url = path,
      final_url = path,
      bytes = as.integer(size),
      format = sniff_format(bytes)
    ),
    bytes = bytes
  )
}

# The file can go away between the check and here.
read_local_bytes <- function(path, size) {
  tryCatch(
    readBin(path, what = "raw", n = size),
    error = function(cnd) {
      rlang::abort(
        conditionMessage(cnd),
        class = "sitemapr_local_read_error",
        path = path,
        cause = cnd
      )
    }
  )
}

decode_source <- function(src, run) {
  opened <- open_document(src$bytes, outer = src$meta$format)
  src$bytes <- NULL
  if (src$is_local && is_local_archive(opened)) {
    src$meta$format <- "tar"
    src$archive <- extract_archive(opened, src$base)
    return(src)
  }
  src$decoded <- decode_opened(opened, src$base, lines_only = !run$rows)
  if (is.null(run$checks)) {
    # A read is done with the bytes and the tree. Not later: R keeps what a
    # function was given until it returns, and expansion takes long.
    src$decoded <- decode_release(src$decoded)
  }
  src
}

# ---- second step: the children of an index -----------------------------------

# A local index has no origin to fetch its children from. A streamed audit takes
# each child's rows as they land (leaf_consumer()).
expand_source <- function(src, run) {
  if (!is.null(src$failure)) {
    return(src)
  }
  with_phase("expand", src$base, expand_document(src, run))
}

expand_document <- function(src, run) {
  origin <- if (src$is_local) NA_character_ else src$policy$origin_url
  page_sink_set_origin(run$checks$page_sink, origin)
  decoded <- src$decoded
  if (any(decoded$format %in% xml_sitemap_formats)) {
    audit_record_locations(run$evidence, decoded, src$base)
  }
  if (src$is_local || !identical(decoded$kind, "sitemapindex")) {
    return(src)
  }
  # An index behind a comment that starts with "<!-->" sniffs as a feed (#102).
  # Only validation goes by its root.
  if (!decoded$format %in% xml_sitemap_formats) {
    if (run$rows) {
      return(src)
    }
    replay_xml_warnings(decoded)
  }
  if (!is.null(run$delivery)) {
    src$leaves <- leaf_consumer(run)
  }
  src$ex <- expand_index(
    src$final_url,
    decoded$children,
    depth = 0L,
    user_agent = run$user_agent,
    limits = run$index_limits,
    net_limits = run$limits,
    policy = src$policy,
    sink = src$leaves$take,
    evidence = run$evidence
  )
  src
}

resolve_source <- function(source, run) {
  expand_source(open_source(source, run), run)
}

# An audit has the XML parser's warnings once more for each step that used to
# parse the document itself.
replay_in_audit <- function(decoded, run) {
  if (run$rows && !is.null(run$checks)) {
    replay_xml_warnings(decoded)
  }
}
