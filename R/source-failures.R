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
  sitemapr_decompression_limit = "decompression",
  sitemapr_malformed_archive = "decompression",
  sitemapr_archive_limit = "decompression",
  sitemapr_empty_archive = "decompression",
  sitemapr_http_error = "fetch",
  sitemapr_ssrf_blocked = "fetch",
  sitemapr_timeout = "fetch",
  sitemapr_transport_error = "fetch",
  sitemapr_redirect_limit = "fetch",
  sitemapr_body_ceiling = "fetch",
  sitemapr_local_read_error = "fetch",
  sitemapr_xml_content_error = "fetch"
)

# Those of them that are about an address on the web.
fetch_failures <- c(
  "sitemapr_http_error",
  "sitemapr_ssrf_blocked",
  "sitemapr_timeout",
  "sitemapr_transport_error",
  "sitemapr_redirect_limit",
  "sitemapr_body_ceiling"
)

# Those that are about a body over a limit, as an answer or inflated.
too_large_failures <- c("sitemapr_body_ceiling", "sitemapr_decompression_limit")

# What is wrong with the call and not with a source, or with the package. It
# ends the call as it is. So does `sitemapr_caller_error` (from_caller()).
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

# The classes of an error: its own, `class`, and those above it in the tree that
# ?sitemapr_conditions shows. abort() gives them to every error (#146).
error_classes <- function(class = NULL) {
  source <- any(class %in% names(source_failures))
  unique(c(
    class,
    if (any(class %in% call_errors)) "sitemapr_bad_input",
    if (any(class %in% fetch_failures)) "sitemapr_fetch_error",
    if (source) "sitemapr_source_error",
    "sitemapr_error"
  ))
}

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
# parser's come out, as for a single source (#109), and so do those of the
# caller's `on_urls`.
among_several <- function(expr) {
  suppressWarnings(expr, classes = "sitemapr_warning")
}

# The value of `expr`, the work on the one source of a call. An error about it
# says which one that is.
for_one_source <- function(source, expr) {
  out <- catch_source_failure(expr)
  if (inherits(out, "condition")) {
    rlang::cnd_signal(name_source(out, source))
  }
  out
}

# `cnd`, a source failure, with the submitted source in its field `source`, as
# it was given but for its login. A name without a scheme may have been meant
# for a file, so where the web has nothing under it, the error says that there
# is no such file either (#146).
name_source <- function(cnd, source) {
  given <- source$original_input[[1L]]
  local <- isTRUE(source$is_local_file[[1L]])
  cnd$source <- hide_login(readable_text(given), address = !local)
  guessed <- isTRUE(source$scheme_inferred[[1L]])
  if (guessed && inherits(cnd, "sitemapr_fetch_error")) {
    note <- sprintf("There is also no file of that name in '%s'.", getwd())
    cnd$message <- paste(cnd$message, message_text(note))
  }
  cnd
}

# ---- errors nobody foresaw ---------------------------------------------------

# Run one phase of the work on `source`, a URL or a path, NA for work on the
# call as a whole. An error that is neither a source's nor the caller's becomes
# a `sitemapr_internal_error` with the fields `phase` and `source`, and with the
# error as its parent. The innermost phase names it.
with_phase <- function(phase, source, expr) {
  withCallingHandlers(expr, error = function(cnd) {
    ends <- c("sitemapr_internal_error", "sitemapr_caller_error", call_errors)
    known <- inherits(cnd, ends)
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

# How a text without a scheme begins if it has a login: with a colon, or with a
# path after a host that has a dot. So "img@2x/s.xml" and "/@name/" have none.
schemeless_login <- paste0(
  "^[^/?#]*(",
  login_colon,
  "[^/?#]*@|",
  at_sign,
  "[^/?#]*[.][^/?#]*/)"
)

# The beginning of `url` before its host, with a `scheme` or without one. The
# parser takes any number of slashes there, and people forget the colon.
url_start <- function(url, scheme) {
  start <- sprintf("(?i)^((%s|https?)?//[/\\\\]*)?", scheme)
  regmatches(url, regexpr(start, url, perl = TRUE))
}

# `url`, one address, without its login. This looks at the text alone. Where a
# host or a port is none, the login may be anywhere. Without a scheme, `url` may
# be a name such as "sitemap@2x.xml", unless it is known to be an `address`.
hide_login <- function(url, address = FALSE) {
  scheme <- url_start(url, "[a-z][a-z0-9+.-]*:")
  rest <- substring(url, nchar(scheme) + 1L)
  address <- address || nzchar(scheme)
  host <- sub("^.*@", "", sub("[/?#].*$", "", rest))
  if (two_addresses(url) || !is_host_and_port(host)) {
    return(hide_unreadable_login(url, address))
  }
  if (address || grepl(schemeless_login, rest, perl = TRUE)) {
    rest <- sub("^[^/?#]*@", "", rest)
  }
  paste0(scheme, rest)
}

# Does another address with a password follow in `url`, as in
# "https://a.test/, https://user:pw@b.test/"? It reads as one address of the
# first site, which would get the password in the path. A colon before a port is
# no login.
two_addresses <- function(url) {
  login <- regmatches(url, regexpr(paste0("^.*", at_sign), url))
  separator <- ",;|\u3001\uff0c"
  space <- "\\s\u00a0\u3000"
  # A user name ends where the next address can begin. So no text is read twice,
  # however many beginnings it has.
  name <- function(without) {
    sprintf(
      "(?:[^]/?#:\uff1a%%\\\\%s%s]++|\\\\(?!\\\\)|%%(?!(25)*3a))",
      separator,
      without
    )
  }
  colon <- paste0(login_colon, "(?![/\\\\]|[0-9]{1,5}[/?#\\\\])")
  second <- paste0(
    "(?i)[",
    space,
    separator,
    "][\"'<(]*",
    # A scheme with a slash or more, or the usual one without any.
    "(https?:|[a-z][a-z0-9+.-]*+(:[/\\\\]|[/\\\\]{2}))[/\\\\]*+(?!\\[)(",
    # A user name with a space in it is none if it begins as a host does, with a
    # dot in its first word, and the password has a space too: that is a text
    # such as "see https://b.test at 10:30 by me@c.test".
    paste(
      paste0(name(space), "*+", colon),
      paste0(name(""), "*+", colon, "[^", space, "]*+$"),
      paste0(
        name(paste0(space, ".")),
        "++[",
        space,
        "]",
        name(""),
        "*+",
        colon
      ),
      sep = "|"
    ),
    ")"
  )
  length(login) == 1L && grepl(second, login, perl = TRUE)
}

# Not "https", which is a scheme with its colon or a slash missing. The parser
# takes a comma for part of a host, but it separates two addresses.
is_host_and_port <- function(x) {
  port <- suppressWarnings(as.integer(sub("^.*:", "", x)))
  grepl("^([^][@:,;|[:space:]]+|\\[[^]]*\\])(:[0-9]{1,5})?$", x) &&
    !grepl("[\uff20\ufe6b\uff1a]|%(25)*(40|3a)|^https?$", ascii_lower(x)) &&
    (is.na(port) || port <= 65535L)
}

# The same for an address that cannot be read. A password in it can hold a
# slash, a "?", a "#" or an "@", and the "@" can be encoded. So all up to the
# last "@" goes, unless no colon is before it, which may be a path such as
# "/@name". The mark says that something is missing. For `address`, see
# hide_login().
hide_unreadable_login <- function(url, address = FALSE) {
  # The fullwidth and the small "@" are typed for the plain one.
  url <- gsub("\uff20", "@", url, fixed = TRUE)
  url <- gsub("\ufe6b", "@", url, fixed = TRUE)
  # Also a word before the address, which is no login.
  scheme <- url_start(url, "[^:@]*:")
  rest <- substring(url, nchar(scheme) + 1L)
  login <- regmatches(rest, regexpr(paste0("^.*", at_sign), rest))
  if (length(login) == 0L) {
    return(url)
  }
  site <- substring(rest, nchar(login) + 1L)
  secret <- grepl(login_colon, login)
  if (address || nzchar(scheme)) {
    secret <- secret || grepl(paste0("^[^/?#]*", at_sign), login)
  }
  secret <- secret || grepl(schemeless_login, rest, perl = TRUE)
  if (secret) paste0(scheme, "redacted:@", site) else url
}

# ---- errors of the caller's --------------------------------------------------

# Give a warning, ours or the XML parser's. Where `options(warn = 2)` makes an
# error of it, that is no bug of the package, so the error keeps its message and
# gets the class that says so, and `class`. (An error from the caller's own
# warning handler never comes by here: R looks for its handlers outside of
# ours.)
from_caller <- function(warn, class = NULL) {
  catch_error(warn, function(cnd) {
    classes <- c(class, error_classes("sitemapr_caller_error"), class(cnd))
    class(cnd) <- unique(classes)
    stop(cnd)
  })
}
