# The one step from a source to its documents (#68; architecture.md §3).
#
# read_sitemap(), validate_sitemap() and audit_sitemap() all start here, so what
# a source is, and which children of an index are read, is decided once:
#
#   open_source()    fetches the source or reads the file, inflates it, and
#                    decodes the document or extracts the archive.
#   expand_source()  fetches and decodes the sitemaps an index lists, wherever
#                    the index came from (ADR-015).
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
#              children are fetched under this one. A file has no origin:
#              each address it lists is one of its own (child_home()).
#   final_url  the URL it was read from, NA for a file
#   base       what rows, problems and findings call it: that URL, or the path
#   meta       its row of the `sources` table
#   decoded    the document (R/decode.R), or
#   checked    for an index whose children are read, the findings that need its
#              bytes and its XML tree, which are let go of before that
#   archive    what came out of a local `.tar.gz` (extract_archive())
#   ex         what expand_index() returned, for an index unless offline
#   leaves     what a streamed audit made of its leaves (leaf_consumer())

# What one call wants of its sources. Bad settings end the call here, before its
# first source, whether or not one of them is fetched (#104).
#   rows      whether URL rows are wanted. Without, a text document stays a list
#             of lines, which take a fraction of the memory.
#   checks    NULL, or the checks that are wanted: a list of `mode`, `rulesets`
#             (ruleset_specs()), `robots_ctx` and `page_sink`
#   delivery  NULL, or where a streamed audit's rows go (stream_delivery())
#   evidence  NULL, or the recorder of audit_sitemap(coverage = TRUE)
#   offline   whether to keep to the files at hand (check_offline())
source_run <- function(
  user_agent,
  limits,
  index_limits,
  policy,
  rows = FALSE,
  checks = NULL,
  delivery = NULL,
  evidence = NULL,
  offline = FALSE
) {
  limits <- check_limits_arg(limits, "limits", fetch_limits)
  index_limits <- resolve_index_limits(index_limits)
  policy <- held_back_log(check_policy_arg(policy))
  if (!is.null(checks$robots_ctx)) {
    settings <- robots_fetch_settings(policy, user_agent)
    checks$robots_ctx$settings <- settings
  }
  list(
    user_agent = user_agent,
    limits = limits,
    index_limits = index_limits,
    policy = policy,
    # One for every fetch of the call but those of the robots check, which
    # robotstxtr makes, so that the wait between two requests to a host also
    # holds between an index and its children, and from one source to the next
    # (ADR-008 §6). NULL without a throttle.
    throttle_state = throttle_state_new(policy$throttle),
    rows = rows,
    checks = checks,
    delivery = delivery,
    evidence = evidence,
    offline = offline
  )
}

# Refuse an offline call that cannot do without the web, before anything is read
# (ADR-015 §2). `sources` are its source records. `asks` names, by argument,
# what else it wants that has to be fetched.
check_offline <- function(offline, sources, asks = logical()) {
  check_switch(offline, "offline")
  if (!offline) {
    return(FALSE)
  }
  asked <- names(asks)[asks]
  if (length(asked) > 0L) {
    abort_offline(sprintf(
      "`offline = TRUE` cannot be combined with `%s`, which needs the web.",
      asked[[1L]]
    ))
  }
  remote <- which(!sources$is_local_file)
  if (length(remote) > 0L) {
    abort_offline(sprintf(
      "With `offline = TRUE` a source must be an existing file, not '%s'.",
      shown_value(
        remote_source_label(sources$original_input[[remote[[1L]]]]),
        2048L
      )
    ))
  }
  TRUE
}

# Refuse a switch that is neither TRUE nor FALSE. Read with isTRUE() alone, a
# "TRUE" or a 1 turned its option off without a word (#111).
check_switch <- function(value, arg) {
  if (!rlang::is_bool(value)) {
    abort(
      sprintf("`%s` must be TRUE or FALSE.", arg),
      class = "sitemapr_bad_input"
    )
  }
}

# The choice that `value`, an argument of the function that calls this, stands
# for: one of `choices`, or the first of them when it is all of them, as in its
# default. As match.arg(), with an error of our class, and only for the whole
# word. The error does not repeat `value`, which can be an address with a login.
check_choice <- function(value, choices = NULL) {
  arg <- rlang::caller_arg(value)
  if (is.null(choices)) {
    choices <- eval(formals(rlang::caller_fn())[[arg]], rlang::caller_env())
  }
  if (identical(value, choices)) {
    return(choices[[1L]])
  }
  if (rlang::is_string(value) && value %in% choices) {
    # Not `value`, which can have a name.
    return(choices[[match(value, choices)]])
  }
  abort(
    sprintf(
      "`%s` must be one of %s.",
      arg,
      paste0("\"", choices, "\"", collapse = ", ")
    ),
    class = "sitemapr_bad_input"
  )
}

# A source that is no file, as a message shows it: without its credentials and
# its query, also where it was given without a scheme (`user:pw@host/path`).
remote_source_label <- function(input) {
  input <- trim_space(enc2utf8(input))
  if (grepl("^[A-Za-z][A-Za-z0-9+.-]*://", input)) {
    return(internal_error_source(input))
  }
  sub("^https://", "", internal_error_source(paste0("https://", input)))
}

abort_offline <- function(message) {
  abort(message, class = c("sitemapr_offline", "sitemapr_bad_input"))
}

# ---- first step: the document ------------------------------------------------

# `rec`, a 2xx fetch record that root discovery already made, stands in for the
# fetch.
open_source <- function(source, run, rec = NULL) {
  src <- catch_source_failure(obtain_source(source, run, rec))
  if (inherits(src, "condition")) {
    return(failed_source(source, src))
  }
  meta <- src$meta
  src <- catch_source_failure(
    with_phase("decode", src$base, decode_source(src, run))
  )
  if (inherits(src, "condition")) failed_source(source, src, meta) else src
}

# `meta` is the fetch record of a source that failed after its fetch.
failed_source <- function(source, cnd, meta = NULL) {
  list(
    source = source,
    is_local = is_local_source(source),
    meta = meta,
    failure = cnd
  )
}

is_local_source <- function(source) {
  isTRUE(source$is_local_file[[1L]])
}

# The source with its stored `bytes`, not looked at yet.
obtain_source <- function(source, run, rec = NULL) {
  policy <- request_policy_pin(run$policy, source)
  url <- source$normalized_url[[1L]]
  if (is_local_source(source)) {
    return(with_phase("read", url, read_local_source(source, policy)))
  }
  if (is.null(rec)) {
    rec <- with_phase("fetch", url, fetch_submitted(source, run, policy))
  }
  list(
    source = source,
    is_local = FALSE,
    policy = policy,
    final_url = rec$final_url,
    base = rec$final_url,
    # Without the body, which would stay for as long as the source.
    meta = drop_body(rec),
    bytes = attr(rec, "body")
  )
}

# The answer for the submitted address itself. An error status is an error here,
# with no warning before it (#146).
fetch_submitted <- function(source, run, policy) {
  heard <- new.env(parent = emptyenv())
  rec <- withCallingHandlers(
    fetch_source(
      source,
      user_agent = run$user_agent,
      limits = run$limits,
      policy = policy,
      throttle_state = run$throttle_state
    ),
    sitemapr_http_warning = function(cnd) {
      heard$status <- cnd
      invokeRestart("muffleWarning")
    }
  )
  if (!is.null(heard$status)) {
    abort_http_status(heard$status)
  }
  rec
}

read_local_source <- function(source, policy) {
  path <- source$normalized_url[[1L]]
  bytes <- read_local_file(path)
  list(
    source = source,
    is_local = TRUE,
    policy = policy,
    final_url = NA_character_,
    base = path,
    meta = source_metadata(
      requested_url = path,
      final_url = path,
      bytes = length(bytes),
      format = sniff_format(bytes)
    ),
    bytes = bytes
  )
}

read_local_file <- function(path) {
  assert_local_readable(path)
  read_local_bytes(path, file.info(path)$size)
}

# The file can go away between the check and here.
read_local_bytes <- function(path, size) {
  catch_error(
    readBin(path, what = "raw", n = size),
    function(cnd) {
      abort(
        conditionMessage(cnd),
        lines = TRUE,
        class = "sitemapr_local_read_error",
        path = path,
        cause = cnd
      )
    }
  )
}

decode_source <- function(src, run) {
  opened <- open_document(
    src$bytes,
    outer = src$meta$format,
    record = src$meta
  )
  src$bytes <- NULL
  if (src$is_local && is_local_archive(opened)) {
    src$meta$format <- "tar"
    src$archive <- extract_archive(
      opened,
      src$base,
      checks = !is.null(run$checks)
    )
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

# The children of an index are fetched wherever it came from. A `<loc>` is
# always an address on the web, never a file next to the index (ADR-015 §1).
# Offline they stay unread. A streamed audit takes each child's rows as they
# land (leaf_consumer()).
expand_source <- function(src, run) {
  src <- expand_sources(list(src), run)[[1L]]
  if (inherits(src, "condition")) stop(src) else src
}

# Several open sources at once: the candidates of a site, whose indexes can lead
# to the same sitemaps. Returns each one expanded, or the condition of one that
# failed.
expand_sources <- function(srcs, run) {
  srcs <- lapply(srcs, function(src) {
    # An index of a site had its begin, or all of it, in open_candidate().
    if (!is.null(c(src$failure, src$begun, src$ex))) {
      return(src)
    }
    catch_source_failure(
      with_phase("expand", src$base, begin_source(src, run))
    )
  })
  begun <- which(!vapply(srcs, function(src) is.null(src$begun), NA))
  done <- finish_expansions(lapply(srcs[begun], `[[`, "begun"))
  for (k in seq_along(begun)) {
    at <- begun[[k]]
    if (inherits(done[[k]], "condition")) {
      srcs[[at]] <- done[[k]]
    } else {
      srcs[[at]]$begun <- NULL
      srcs[[at]]$ex <- done[[k]]
    }
  }
  srcs
}

# What comes before its children are read. An index has its expansion then, as
# `begun` (begin_expansion()). One that cannot wait in the queue has the result,
# `ex`, already.
begin_source <- function(src, run) {
  decoded <- src$decoded
  index <- identical(decoded$kind, "sitemapindex")
  page_sink_set_origin(run$checks$page_sink, page_origin(src, index))
  if (any(decoded$format %in% xml_sitemap_formats)) {
    audit_record_locations(run$evidence, decoded, src$base)
  }
  if (!index || run$offline) {
    return(src)
  }
  if (!is.null(run$checks)) {
    src$checked <- list(
      encoding = encoding_findings(decoded, src$meta, src$base),
      schema = validate_schema(decoded$doc, src$base)
    )
    src$decoded <- decoded <- decode_release(decoded)
  }
  if (!is.null(run$delivery)) {
    src$leaves <- leaf_consumer(run)
  }
  begun <- begin_expansion(
    src$base,
    followed_children(decoded),
    depth = 0L,
    user_agent = run$user_agent,
    limits = run$index_limits,
    net_limits = run$limits,
    policy = src$policy,
    sink = src$leaves$take,
    throttle_state = run$throttle_state,
    evidence = run$evidence,
    checks = !is.null(run$checks),
    from_file = src$is_local,
    redirects = unlist(src$meta$redirect_chain),
    register = if (is.null(run$register)) register_new() else run$register
  )
  if (begun$queued) {
    src$begun <- begun
  } else {
    src$ex <- index_expansion_result(begun, entry_list(begun$outcomes))
  }
  src
}

# What page inspection takes for the origin of the pages a source lists. A file
# has no origin, so what the caller adds is meant for the pages it lists: NA
# lets credentials go to them (ADR-003 §2). An index lists no pages. Its
# children set their own origin (index_rows_parts()), and "" is no page's.
page_origin <- function(src, index) {
  if (!src$is_local) {
    return(src$policy$origin_url)
  }
  if (index) "" else NA_character_
}

resolve_source <- function(source, run) {
  expand_source(open_source(source, run), run)
}

# As resolve_source(), but a source that fails in the expansion is a failed
# source too, like one that fails before it. `src` is an open one, if there is
# one already.
resolve_or_fail <- function(source, run, src = open_source(source, run)) {
  expand_or_fail(list(source), list(src), run)[[1L]]
}

# The same for several open sources (expand_sources()).
expand_or_fail <- function(sources, srcs, run) {
  Map(
    function(expanded, source, src) {
      if (inherits(expanded, "condition")) {
        return(failed_source(source, expanded, src$meta))
      }
      expanded
    },
    expand_sources(srcs, run),
    sources,
    srcs
  )
}
