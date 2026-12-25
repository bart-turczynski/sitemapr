# The failures of a source (#68). For one submitted source, read_sitemap() and
# validate_sitemap() raise such a failure. Several sources and an audit record
# it, and go on.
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
  # Settings are looked at only when something is fetched, so a bad one is
  # recorded for each source that needs it.
  sitemapr_invalid_limits = "fetch",
  sitemapr_invalid_request_policy = "fetch",
  sitemapr_caller_error = "fetch"
)

source_failure_class <- function(cnd) {
  intersect(class(cnd), names(source_failures))
}

is_source_failure <- function(cnd) {
  length(source_failure_class(cnd)) > 0L
}

# The value of `expr`, or the condition of what failed. A failed callback is the
# caller's error and no failure of the source.
catch_source_failure <- function(expr) {
  tryCatch(expr, error = function(cnd) {
    if (inherits(cnd, "sitemapr_stream_callback_error")) {
      stop(cnd)
    }
    cnd
  })
}

# ---- errors of the caller's --------------------------------------------------

# Run code of the caller's inside ours: a lazily evaluated argument, or what a
# handler or `options(warn = 2)` makes of a warning. Its error is no bug of the
# package, so it keeps its message, and gets the class that says so.
from_caller <- function(expr) {
  tryCatch(expr, error = function(cnd) {
    if (!is_source_failure(cnd)) {
      class(cnd) <- c("sitemapr_caller_error", class(cnd))
    }
    stop(cnd)
  })
}
