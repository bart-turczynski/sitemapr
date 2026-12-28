# The number of different sources that one call takes: the option
# `sitemapr.max_sources`, 25 by default.
source_limits <- function(max_sources = getOption("sitemapr.max_sources", 25)) {
  check_limit(max_sources, "sitemapr.max_sources", allow_inf = TRUE, least = 1)
  list(max_sources = max_sources)
}

#' Does a raw input string carry an explicit URL scheme?
#'
#' Detects a leading `scheme://` on the *raw* user string. `rurl` defaults
#' schemeless input to `http`, which is wrong for sitemapr's entrypoint policy,
#' so scheme presence is decided here before the parse.
#'
#' @param x Character vector of raw inputs.
#' @return Logical vector, `TRUE` where a `scheme://` prefix is present.
#' @keywords internal
#' @noRd
has_explicit_scheme <- function(x) {
  grepl("^[a-zA-Z][a-zA-Z0-9+.-]*://", x)
}

#' Classify a raw input string as a local file path
#'
#' A path-like input is treated as a local file: a `file://` URL, an absolute
#' path, one that starts with `./`, `../` or `~` or has a backslash, or a
#' schemeless input that already exists on disk. Any other input with no
#' `scheme://` prefix is a bare host candidate. An absolute path is a
#' POSIX one (leading `/`), a Windows drive-letter one (`C:\` or `C:/`, either
#' letter case) or a UNC one (leading `\\`), recognized the same way on every
#' platform. A drive letter needs its slash, so `example.com:8080` and
#' `a:8080` stay hosts. We deliberately do not require an absolute path to
#' exist (the acceptance spec submits a non-existent one); existence is checked
#' later by the read layer, never here.
#'
#' With a login, `file://user@host/` is an address, and so are
#' `//user:pw@host/` and `\\\\user:pw@host\\` unless there is such a file.
#' `https:\\host` is one with a slip in it. So no message quotes a login as part
#' of a path.
#'
#' @param x Character vector of raw inputs.
#' @param names The same as `system_names()` has them.
#' @return Logical vector, `TRUE` where the input denotes a local file.
#' @keywords internal
#' @noRd
is_local_file_input <- function(x, names = system_names(x)) {
  has_scheme <- has_explicit_scheme(x)
  # A schemeless input that is no path is a bare-host candidate (a site/sitemap
  # host) unless it already exists on disk as a file.
  existing <- !has_scheme
  existing[existing] <- file.exists(names[existing])
  is_path(x) | existing
}

# Whether `x` can only be a path, by its text alone.
is_path <- function(x) {
  # By bytes: the name of a file need not be text in this locale.
  begins <- function(root, login) {
    pattern <- paste0("(?s)^", root, "(?!", login, at_sign, ")")
    grepl(pattern, x, perl = TRUE, useBytes = TRUE)
  }
  file_url <- begins("(?i)file://", "([^/:]*:[^/\\\\].*|[^/\\\\:]*)")
  # In the place of the server, the colon of a login can be escaped.
  escaped <- paste0("[^\\\\]*", login_colon, "[^\\\\]*")
  absolute <- begins("/", "/([^/:]*:.*|[^/]*)") |
    begins("\\\\\\\\", paste0("([^\\\\:]*:.*|", escaped, ")")) |
    grepl("^[A-Za-z]:[/\\\\]", x, useBytes = TRUE)
  # No host looks like these, so the web is never asked for one (#146).
  dots <- grepl("^(~|[.]{1,2}([/\\\\]|$))", x, useBytes = TRUE)
  login <- paste0("([^\\\\]*|.*:.*|\\\\\\\\", escaped, ")")
  backslash <- begins("(?![A-Za-z][A-Za-z0-9+.-]+:)", login) &
    grepl("^[^?#]*\\\\", x, useBytes = TRUE)
  file_url | absolute | dots | backslash
}

#' Strip a `file://` prefix to a bare filesystem path
#'
#' @param x Character vector of raw inputs.
#' @return Character vector with any `file://` (and `file:///`) prefix removed.
#' @keywords internal
#' @noRd
strip_file_scheme <- function(x) {
  out <- sub("^file://", "", x, ignore.case = TRUE)
  # `file:///abs/path` -> `/abs/path`; `file://host/path` left as-is otherwise.
  out
}

#' Abort unless a local sitemap path is a readable file
#'
#' The single guard every local read runs before its `readBin()`, which would
#' otherwise fail with base R's bare "cannot open the connection" (and leak a
#' `file()` warning) on a missing, unreadable or directory path. A batched
#' call or `audit_sitemap()` maps the condition to FETCH_FAILED.
#'
#' @param path Scalar local filesystem path.
#' @return `path`, invisibly, when it is a readable file.
#' @keywords internal
#' @noRd
assert_local_readable <- function(path) {
  # R warns about a path that is longer than the system takes.
  readable <- suppressWarnings(file.access(path, mode = 4L)) == 0L
  problem <- if (!readable) {
    "does not exist or is not readable"
  } else if (dir.exists(path)) {
    "is a directory, not a file"
  }
  if (!is.null(problem)) {
    abort(
      sprintf("Local sitemap file %s %s.", path, problem),
      class = "sitemapr_local_read_error",
      path = path
    )
  }
  invisible(path)
}

# Names of files, checked by readable_text(), as R has to get them to find the
# files; `given` has them as the caller wrote them. A name without a mark is
# what the system gave, as list.files() does, so it stays as it is. R converts a
# marked one to the session's encoding. The system may have the file, or the
# folder of a new one, under the UTF-8 bytes instead, or the encoding may lack a
# character, as the C locale does. The name then goes without its mark.
#
# Windows finds a file by its marked name in every session, and without the mark
# R may open another file there, as session_drops_top_bit() says. In a session
# of several bytes per character, as a Japanese one, R stops with an error at
# UTF-8 without its mark, so the marked name is the only one to try.
system_names <- function(x, given = x) {
  if (.Platform$OS.type == "windows" || l10n_info()[["UTF-8"]]) {
    return(x)
  }
  plain <- Encoding(given) == "unknown"
  x[plain] <- given[plain]
  if (l10n_info()[["MBCS"]]) {
    return(x)
  }
  at <- which(Encoding(x) == "UTF-8")
  bytes <- x[at]
  Encoding(bytes) <- "unknown"
  keep <- !is.na(iconv(x[at], "UTF-8", ""))
  keep[keep] <- path_found(bytes[keep]) <= path_found(x[at][keep])
  bytes[keep] <- x[at][keep]
  x[at] <- bytes
  x
}

# How much of each path is there: 2 for the file, 1 for its folder, or 0.
path_found <- function(x) {
  x <- strip_file_scheme(x)
  ifelse(file.exists(x), 2L, as.integer(dir.exists(dirname(x))))
}

# `x`, checked by readable_text(), with each local path as system_names() has
# it.
unmark_paths <- function(x, given) {
  names <- system_names(x, given)
  local <- is_local_file_input(x, names)
  x[local] <- names[local]
  x
}

#' Turn user input into normalized source records
#'
#' Converts a single URL string, a single local file path, or a character
#' vector of sitemap URLs into a tibble of normalized source records, applying
#' sitemapr's entrypoint scheme policy and recording both the original and
#' normalized values. No network or filesystem access occurs here.
#'
#' URL mechanics (IDNA/Punycode host, dot-segment path resolution,
#' lower-cased scheme/host) are delegated to `parse_url_adapter()`; the dedup
#' identity key comes from `build_fetch_key()`.
#'
#' Entrypoint scheme policy:
#' \itemize{
#'   \item Schemeless input gets `https://` prepended and
#'     `scheme_inferred = TRUE`.
#'   \item Explicit `http://`/`https://` is preserved exactly, with
#'     `scheme_inferred = FALSE`.
#' }
#' No http fallback is performed here; that is the fetch layer's responsibility.
#'
#' @param x A single URL string, a single local file path, or a character
#'   vector of sitemap URLs.
#' @param as `"sitemap"` (default) treats each input as a direct sitemap
#'   URL/file and keeps its full path; `"site"` treats input as a site root and
#'   reduces the normalized URL to its origin.
#' @param limits A limits list, as from `source_limits()`.
#' @return A data.frame (tibble-shaped) of normalized source records.
#' @keywords internal
#' @noRd
create_source_records <- function(
  x,
  as = c("sitemap", "site"),
  limits = source_limits()
) {
  as <- check_choice(as)

  if (!is.character(x)) {
    abort(
      "`x` must be a character vector of URLs or file paths.",
      class = "sitemapr_input_type_error"
    )
  }
  if (length(x) == 0L) {
    abort(
      "`x` must contain at least one input.",
      class = "sitemapr_input_empty_error"
    )
  }

  given <- x
  x <- check_readable(given, "x", class = "sitemapr_input_parse_error")
  x <- unmark_paths(x, given)
  # A browser reads an address without the white space around it (WHATWG URL,
  # basic URL parser, step 1). A file can have such a name.
  address <- !is_local_file_input(x)
  x[address] <- trim_space(x[address])
  provenance <- if (length(x) > 1L) "submitted-list" else "submitted-directly"

  # Without the names of `x`, which rbind() would take for its own arguments.
  records <- lapply(
    unname(x),
    normalize_one,
    as = as,
    provenance = provenance
  )
  out <- do.call(rbind, records)

  # Dedup FIRST on the full-URL identity key, THEN enforce the list cap.
  keys <- out$loc_key
  keys[out$is_local_file] <- full_paths(keys[out$is_local_file])
  out <- out[!duplicated(keys), , drop = FALSE]
  rownames(out) <- NULL

  if (provenance == "submitted-list" && nrow(out) > limits$max_sources) {
    abort(
      sprintf(
        paste(
          "`x` has %d different sources, and one call takes %s. To raise that",
          "limit, set `options(sitemapr.max_sources = %d)`."
        ),
        nrow(out),
        number_text(limits$max_sources),
        nrow(out)
      ),
      class = "sitemapr_submitted_list_cap_error",
      cap = limits$max_sources,
      n = nrow(out)
    )
  }

  out
}

# Each path in full, so that `x.xml` and `./x.xml` are one file (#150). A path
# without a file stays as it is.
full_paths <- function(paths) {
  there <- file.exists(paths)
  paths[there] <- normalizePath(paths[there], mustWork = FALSE)
  paths
}

#' Build a single source record from one raw input
#'
#' @param raw A length-1 character input.
#' @param as Entrypoint mode, `"sitemap"` or `"site"`.
#' @param provenance Provenance label for the record.
#' @return A one-row data.frame with the source-record columns.
#' @keywords internal
#' @noRd
local_source_record <- function(raw, provenance) {
  path <- strip_file_scheme(raw)
  source_record_row(
    original_input = raw,
    normalized_url = path,
    scheme = NA_character_,
    host = NA_character_,
    port = NA_integer_,
    path = path,
    query = NA_character_,
    fragment = NA_character_,
    is_local_file = TRUE,
    scheme_inferred = FALSE,
    provenance = provenance,
    loc_key = path
  )
}

parsed_url_source_record <- function(
  raw,
  as,
  provenance,
  parsed,
  scheme_inferred
) {
  scheme <- parsed$scheme[[1L]]
  host <- parsed$host[[1L]]
  port <- parsed$port[[1L]]
  path <- parsed$path[[1L]]
  query <- parsed$query[[1L]]
  fragment <- parsed$fragment[[1L]]

  site <- identical(as, "site")
  loc_key <- build_fetch_key(parsed, site = site)[[1L]]
  if (site) {
    path <- NA_character_
    query <- NA_character_
    fragment <- NA_character_
  }

  source_record_row(
    original_input = raw,
    normalized_url = hide_key_login(loc_key),
    scheme = scheme,
    host = host,
    port = port,
    path = path,
    query = query,
    fragment = fragment,
    is_local_file = FALSE,
    scheme_inferred = scheme_inferred,
    provenance = provenance,
    loc_key = loc_key
  )
}

normalize_one <- function(raw, as, provenance) {
  if (identical(as, "site")) {
    # Not a folder that has the name of the site.
    refuse_file_as_site(raw)
  } else if (is_local_file_input(raw)) {
    return(local_source_record(raw, provenance))
  }
  parsed <- parse_input_url(raw)
  scheme_inferred <- !has_explicit_scheme(raw)
  parsed_url_source_record(raw, as, provenance, parsed, scheme_inferred)
}

refuse_file_as_site <- function(raw) {
  if (is_path(raw)) {
    abort(
      sprintf(
        "The root of a site is an address, not a path such as '%s'.",
        raw
      ),
      class = "sitemapr_bad_input"
    )
  }
}

# The parsed address `raw`, which gets "https://" when it has no scheme, or an
# error. A usable parse includes `ok-ftp` and a host warning (`localhost`), so
# the address must also be http(s).
parse_input_url <- function(raw) {
  explicit <- has_explicit_scheme(raw)
  parsed <- parse_url_adapter(if (explicit) raw else paste0("https://", raw))
  usable <- url_parse_usable(parsed$parse_status[[1L]]) &&
    ascii_lower(as.character(parsed$scheme[[1L]])) %in% c("http", "https")
  if (usable && !scheme_mistyped(raw)) {
    return(parsed)
  }
  # Without a login or a query, which may hold a key (#126).
  shown <- hide_unreadable_login(trim_space(raw), address = TRUE)
  hidden <- if (!identical(shown, trim_space(raw))) {
    " (all before the last \"@\" is hidden, as it may hold a login)"
  }
  shown <- sub("[?#].*$", "", shown)
  abort(
    paste0("Could not parse input as a URL: ", shown, hidden),
    class = "sitemapr_input_parse_error",
    input = shown
  )
}

# Is the scheme of `raw` one with a slip in it, as in "https:/site.test/",
# "https//site.test/", "https://https://site.test/" and an address in quotes?
# Read as it stands, it names the host "https", which would get the login meant
# for the site (#126). A tab or a line break counts as nothing, as the parser
# drops both. Two addresses in one text are a slip too.
scheme_mistyped <- function(raw) {
  explicit <- has_explicit_scheme(raw)
  rest <- gsub("[\t\r\n]", "", raw)
  if (explicit) {
    rest <- sub("^[^/]*//", "", rest)
  }
  http <- "^\\s*https?(:|[^a-z0-9.-]{0,2}[/\\\\]{2})"
  no_port <- "^[^/\\\\?#:@]*:[/\\\\]"
  two_addresses(raw) ||
    grepl(http, rest, ignore.case = TRUE, perl = TRUE) ||
    !explicit && grepl(no_port, rest, perl = TRUE)
}

#' Construct one source-record row with a stable column set and types
#'
#' @keywords internal
#' @noRd
source_record_row <- function(
  original_input,
  normalized_url,
  scheme,
  host,
  port,
  path,
  query,
  fragment,
  is_local_file,
  scheme_inferred,
  provenance,
  loc_key
) {
  data.frame(
    original_input = as.character(original_input),
    normalized_url = as.character(normalized_url),
    scheme = as.character(scheme),
    host = as.character(host),
    port = as.integer(port),
    path = as.character(path),
    query = as.character(query),
    fragment = as.character(fragment),
    is_local_file = as.logical(is_local_file),
    scheme_inferred = as.logical(scheme_inferred),
    provenance = as.character(provenance),
    loc_key = as.character(loc_key),
    stringsAsFactors = FALSE
  )
}
