# How a request policy and its login look when they are printed: what is set,
# and never the secret (#134). Typing the name of a policy at the console prints
# it, and so do a script's log and a knitted report.

hidden_value <- "<hidden>"

#' @export
format.sitemapr_request_policy <- function(x, ...) {
  shown <- c(
    headers = shown_headers(x$headers),
    auth = shown_login(x$auth),
    carry = shown_setting(x$carry),
    retry = shown_retry(x$retry),
    throttle = shown_throttle(x$throttle),
    max_active = shown_setting(x$max_active),
    safety_level = shown_setting(x$safety_level),
    fetch_allow_ranges = shown_setting(x$fetch_allow_ranges)
  )
  c("<sitemapr_request_policy>", sprintf("  %s: %s", names(shown), shown))
}

#' @export
print.sitemapr_request_policy <- function(x, ...) {
  cat(format(x, ...), sep = "\n")
  invisible(x)
}

# paste(), message() and sprintf("%s") ask for this.
#' @export
as.character.sitemapr_request_policy <- function(x, ...) {
  format(x)
}

#' @export
format.sitemapr_request_auth <- function(x, ...) {
  sprintf("<sitemapr_request_auth> %s", shown_login(x))
}

#' @export
print.sitemapr_request_auth <- function(x, ...) {
  cat(format(x, ...), sep = "\n")
  invisible(x)
}

#' @export
as.character.sitemapr_request_auth <- function(x, ...) {
  format(x)
}

# Each of these gives one text, or NULL where nothing is set. A policy can be
# edited after it was built, so none of them trusts its shape.

shown_setting <- function(value) {
  if (length(value) == 0L) {
    return(NULL)
  }
  toString(escape_controls(readable_or_hidden(value), space = FALSE))
}

readable_or_hidden <- function(value) {
  value <- readable_text(as.character(value))
  value[is.na(value)] <- hidden_value
  value
}

# A header without a name could be a secret by itself, so only names are shown.
shown_headers <- function(headers) {
  if (length(headers) == 0L) {
    return(NULL)
  }
  name <- names(headers)
  if (is.null(name)) {
    name <- rep("", length(headers))
  }
  name[is.na(name) | !nzchar(name)] <- "(no name)"
  toString(paste(
    escape_controls(readable_or_hidden(name), space = FALSE),
    "=",
    hidden_value
  ))
}

# The user name is hidden too: some services take a token there, beside an empty
# password or any word.
shown_login <- function(auth) {
  if (length(auth) == 0L) {
    return(NULL)
  }
  if (!is.list(auth)) {
    return(hidden_value)
  }
  if (!identical(auth$scheme, "basic")) {
    return(sprintf("bearer, token = %s", hidden_value))
  }
  sprintf("basic, username = %s, password = %s", hidden_value, hidden_value)
}

shown_retry <- function(retry) {
  if (!is.list(retry)) {
    return(shown_setting(retry))
  }
  sprintf(
    "max_tries = %s, statuses = %s, backoff = %s to %s s%s",
    shown_setting(retry$max_tries),
    paste(retry$statuses, collapse = "/"),
    shown_setting(retry$backoff_min),
    shown_setting(retry$backoff_max),
    if (isTRUE(retry$retry_on_failure)) ", retry_on_failure" else ""
  )
}

shown_throttle <- function(throttle) {
  if (!is.list(throttle)) {
    return(shown_setting(throttle))
  }
  sprintf("min_interval = %s s", shown_setting(throttle$min_interval))
}
