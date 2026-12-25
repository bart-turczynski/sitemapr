# Which errors are a fact about a source, and which are bugs (#68).
#
# read_sitemap(), validate_sitemap() and audit_sitemap() recover from the
# failures listed here and from nothing else. For one submitted source the first
# two raise such a failure. Several sources and an audit record it, and go on.
# Any other error is one that nobody foresaw: it ends the call as a
# `sitemapr_internal_error`, which says in which phase and at which source.
#
# A dependency's error gets its class where the dependency is called, because
# only there is it known what failed.

# The class of each failure, with the category of the problem that it gives.
source_failures <- c(
  sitemapr_unsupported_format = "classification",
  sitemapr_unsupported_feed = "classification",
  sitemapr_unsupported_root = "classification",
  sitemapr_xml_parse_error = "classification",
  sitemapr_text_parse_error = "classification",
  sitemapr_decompression_error = "decompression",
  sitemapr_malformed_archive = "decompression",
  sitemapr_archive_limit = "decompression",
  sitemapr_empty_archive = "decompression",
  sitemapr_entrypoint_error = "fetch",
  sitemapr_ssrf_blocked = "fetch",
  sitemapr_timeout = "fetch",
  sitemapr_transport_error = "fetch",
  sitemapr_redirect_limit = "fetch",
  sitemapr_body_ceiling = "fetch",
  sitemapr_local_read_error = "fetch",
  sitemapr_xml_content_error = "fetch",
  # Our warning about an HTTP status, under `options(warn = 2)`.
  sitemapr_caller_error = "fetch"
)

# What is wrong with the call and not with a source, or with the package. It
# ends the call as it is.
call_errors <- c(
  "sitemapr_bad_input",
  "sitemapr_offline",
  "sitemapr_input_type_error",
  "sitemapr_input_empty_error",
  "sitemapr_input_parse_error",
  "sitemapr_submitted_list_cap_error",
  "sitemapr_invalid_limits",
  "sitemapr_invalid_request_policy",
  "sitemapr_invalid_robots_context",
  "sitemapr_invalid_ruleset_context",
  "sitemapr_robotstxtr_contract",
  "sitemapr_stream_callback_error"
)

source_failure_class <- function(cnd) {
  intersect(class(cnd), names(source_failures))
}

is_source_failure <- function(cnd) {
  length(source_failure_class(cnd)) > 0L
}

# The value of `expr`, or the condition of the failure that ended it.
catch_source_failure <- function(expr) {
  tryCatch(expr, error = function(cnd) {
    if (!is_source_failure(cnd)) {
      stop(cnd)
    }
    cnd
  })
}

# Work on one of several sources. Our own warnings stay quiet there: what they
# tell, an HTTP status above all, is in the result of that source. The XML
# parser's come out, as for a single source (#109).
among_several <- function(expr) {
  suppressWarnings(expr, classes = "rlang_warning")
}

# ---- errors nobody foresaw ---------------------------------------------------

# Run one phase of the work on `source`, a URL or a path, NA for work on the
# call as a whole. An error that is neither a source's nor the caller's becomes
# a `sitemapr_internal_error` with the fields `phase` and `source`, and with the
# error as its parent. The innermost phase names it.
with_phase <- function(phase, source, expr) {
  withCallingHandlers(expr, error = function(cnd) {
    known <- inherits(cnd, c("sitemapr_internal_error", call_errors))
    if (!known && !is_source_failure(cnd) && !is_time_limit(cnd)) {
      abort_internal(cnd, phase, source)
    }
  })
}

# Whether the caller's setTimeLimit() ran out. R gives that error no class, and
# R.utils::withTimeout() knows it by its text, so the text has to stay.
is_time_limit <- function(cnd) {
  limits <- c(
    "reached elapsed time limit",
    "reached session elapsed time limit",
    "reached CPU time limit",
    "reached session CPU time limit"
  )
  conditionMessage(cnd) %in% gettext(limits, domain = "R")
}

abort_internal <- function(cnd, phase, source) {
  source <- internal_error_source(source)
  at <- if (is.na(source)) "" else paste(" at", source)
  rlang::abort(
    c(
      sprintf("Internal error in sitemapr%s (phase: %s).", at, phase),
      i = "This is a bug in the package. The call returns no partial result."
    ),
    class = "sitemapr_internal_error",
    phase = phase,
    source = source,
    parent = cnd,
    call = NULL
  )
}

# The source without credentials, query and fragment: people paste errors into
# bug reports. Not with the URL parser, which may be what failed.
internal_error_source <- function(source) {
  source <- as.character(source)[1L]
  if (!grepl("^[A-Za-z][A-Za-z0-9+.-]*://", source, useBytes = TRUE)) {
    return(source)
  }
  source <- sub("[?#].*$", "", source, useBytes = TRUE)
  sub("^([^:]+://)[^/]*@", "\\1", source, useBytes = TRUE)
}

# ---- errors of the caller's --------------------------------------------------

# Give one of our warnings. Where `options(warn = 2)` makes an error of it, that
# is no bug of the package, so the error keeps its message and gets the class
# that says so. (An error from the caller's own warning handler never comes by
# here: R looks for its handlers outside of ours.)
from_caller <- function(warn) {
  tryCatch(warn, error = function(cnd) {
    class(cnd) <- c("sitemapr_caller_error", class(cnd))
    stop(cnd)
  })
}
