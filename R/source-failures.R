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
  # Our warning about it, under `options(warn = 2)`.
  "sitemapr_robots_engine_failed",
  "sitemapr_stream_callback_error"
)

source_failure_class <- function(cnd) {
  intersect(class(cnd), names(source_failures))
}

is_source_failure <- function(cnd) {
  length(source_failure_class(cnd)) > 0L && !inherits(cnd, call_errors)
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

# Whether the caller's setTimeLimit() ran out. R gives that error no class of
# its own, and R.utils::withTimeout() knows it by its text, so the text has to
# stay.
is_time_limit <- function(cnd) {
  if (!identical(class(cnd), c("simpleError", "error", "condition"))) {
    return(FALSE)
  }
  limits <- c(
    "reached elapsed time limit",
    "reached session elapsed time limit",
    "reached CPU time limit",
    "reached session CPU time limit"
  )
  conditionMessage(cnd) %in% gettext(limits, domain = "R")
}

# The value of `expr`, or what `handle` makes of the error that ended it. The
# one way here to catch every error: the caller's time limit is about the call
# and not about what `expr` read, so it goes on, as R gave it (#133). A test
# finds a handler that catches every error without this. A
# handler that signals a condition gives it the frame of the function it is
# written in as `call`: rlang would name this one.
catch_error <- function(expr, handle) {
  tryCatch(expr, error = function(cnd) {
    if (is_time_limit(cnd)) {
      stop(cnd)
    }
    handle(cnd)
  })
}

abort_internal <- function(cnd, phase, source) {
  source <- internal_error_source(source)
  at <- if (is.na(source)) "" else paste(" at", source)
  abort(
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
  source <- readable_text(as.character(source)[1L])
  source <- sub("^\\s+(?=[A-Za-z][A-Za-z0-9+.-]*://)", "", source, perl = TRUE)
  if (!grepl("^[A-Za-z][A-Za-z0-9+.-]*://", source)) {
    return(source)
  }
  sub("[?#].*$", "", hide_login(source))
}

# The "@" after a login, as people type it and as it may be encoded: the
# full-width and the small one are refused by the parser, and so stay visible.
at_sign <- "(@|\uff20|\ufe6b|%(25)*40)"

# The colon in a login, written in the same ways.
login_colon <- "(:|\uff1a|%(25)*3[Aa])"

# `url`, one address, without its login. This looks at the text alone. Where a
# host or a port is none, the login may be anywhere. Without a scheme, a name
# such as "sitemap@2x.xml" has no login, as no colon is before its "@".
hide_login <- function(url) {
  scheme <- regmatches(url, regexpr("^([A-Za-z][A-Za-z0-9+.-]*://)?", url))
  rest <- substring(url, nchar(scheme) + 1L)
  host <- sub("^.*@", "", sub("[/?#].*$", "", rest))
  if (two_addresses(url) || !is_host_and_port(host)) {
    return(hide_unreadable_login(url))
  }
  colon <- if (nzchar(scheme)) "" else paste0(login_colon, "[^/?#]*")
  paste0(scheme, sub(paste0("^[^/?#]*", colon, "@"), "", rest))
}

# Does another address with a password follow in `url`, as in
# "https://a.test/, https://user:pw@b.test/"? It reads as one address of the
# first site, which would get the password in the path. A colon before a port is
# no login.
two_addresses <- function(url) {
  login <- regmatches(url, regexpr(paste0("^.*", at_sign), url))
  separator <- ",;|\\s\u00a0\u3000\u3001\uff0c"
  second <- paste0(
    "(?i)[",
    separator,
    "][\"'<(]*[a-z][a-z0-9+.-]*(:[/\\\\]+|[/\\\\]{2,})(?!\\[)[^]/?#:",
    separator,
    "]*",
    login_colon,
    "(?![/\\\\]|[0-9]{1,5}[/?#\\\\])"
  )
  length(login) == 1L && grepl(second, login, perl = TRUE)
}

# Not "https", which is a scheme with its colon or a slash missing. The parser
# takes a comma for part of a host, but it separates two addresses.
is_host_and_port <- function(x) {
  port <- suppressWarnings(as.integer(sub("^.*:", "", x)))
  grepl("^([^][@:,;|[:space:]]+|\\[[^]]*\\])(:[0-9]{1,5})?$", x) &&
    !grepl("%(25)*(40|3A)|^https?$", x, ignore.case = TRUE) &&
    (is.na(port) || port <= 65535L)
}

# The same for an address that cannot be read. A password in it can hold a
# slash, a "?", a "#" or an "@", and the "@" can be encoded. So all up to the
# last "@" goes, unless no colon is before it, which may be a path such as
# "/@name". The mark says that something is missing.
hide_unreadable_login <- function(url) {
  # The fullwidth and the small "@" are typed for the plain one.
  url <- gsub("\uff20", "@", url, fixed = TRUE)
  url <- gsub("\ufe6b", "@", url, fixed = TRUE)
  # Also a word before the address, which has no colon and so no password.
  scheme <- regmatches(url, regexpr("^([^:@]*://)?", url))
  rest <- substring(url, nchar(scheme) + 1L)
  login <- regmatches(rest, regexpr(paste0("^.*", at_sign), rest))
  secret <- login_colon
  if (nzchar(scheme)) {
    secret <- paste0("^[^/?#]*", at_sign, "|", login_colon)
  }
  if (length(login) == 0L || !grepl(secret, login)) {
    return(url)
  }
  paste0(scheme, "redacted:@", substring(rest, nchar(login) + 1L))
}

# ---- errors of the caller's --------------------------------------------------

# Give one of our warnings. Where `options(warn = 2)` makes an error of it, that
# is no bug of the package, so the error keeps its message and gets the class
# that says so, and `class`. (An error from the caller's own warning handler
# never comes by here: R looks for its handlers outside of ours.)
from_caller <- function(warn, class = NULL) {
  catch_error(warn, function(cnd) {
    class(cnd) <- c(class, "sitemapr_caller_error", class(cnd))
    stop(cnd)
  })
}
