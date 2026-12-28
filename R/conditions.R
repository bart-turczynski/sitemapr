#' Errors and warnings of sitemapr
#'
#' @description
#' Every error that sitemapr raises has the class `sitemapr_error`, and every
#' warning the class `sitemapr_warning`. A more specific class says what
#' happened, so a program can treat a sitemap that can't be read in another way
#' than a mistake in the call.
#'
#' @section Errors:
#'
#' \preformatted{
#' sitemapr_error
#' |-- sitemapr_bad_input               the call is wrong
#' |-- sitemapr_source_error            a sitemap can't be used
#' |   |-- sitemapr_fetch_error           no usable answer from the web
#' |   |   |-- sitemapr_http_error          a status other than 2xx
#' |   |   |-- sitemapr_transport_error     no answer, or a damaged one
#' |   |   |-- sitemapr_timeout
#' |   |   |-- sitemapr_ssrf_blocked        refused before the request
#' |   |   |-- sitemapr_redirect_limit
#' |   |   `-- sitemapr_body_ceiling        a download over the limit
#' |   |-- sitemapr_local_read_error      a file that is missing or unreadable
#' |   |-- sitemapr_decompression_error   damaged gzip data
#' |   |-- sitemapr_decompression_limit   gzip data that is too large inflated
#' |   |-- sitemapr_malformed_archive
#' |   |-- sitemapr_archive_limit
#' |   |-- sitemapr_empty_archive
#' |   |-- sitemapr_unsupported_format    no sitemap: HTML, an image, nothing
#' |   |-- sitemapr_unsupported_root      XML of another kind
#' |   |-- sitemapr_unsupported_feed
#' |   |-- sitemapr_xml_parse_error       XML that is not well-formed
#' |   |-- sitemapr_xml_content_error     XML that R can't hold
#' |   `-- sitemapr_text_parse_error      text that can't be decoded
#' |-- sitemapr_caller_error            a warning that your session made fatal
#' `-- sitemapr_internal_error          a bug in sitemapr
#' }
#'
#' An error can have a class of its own below one of these, such as
#' `sitemapr_offline` or `sitemapr_invalid_limits` below `sitemapr_bad_input`.
#'
#' The errors have fields, which you get with `$`:
#'
#' - `source`, of every `sitemapr_source_error`: the source as you gave it,
#'   without its login.
#' - `url`, of every `sitemapr_fetch_error`: the address that failed, without
#'   its login. After a redirect, that is not the address you gave.
#' - `status`, of every `sitemapr_fetch_error`: the HTTP status, or `NA` where
#'   there was none.
#'
#' The backtrace of an error, its field `trace`, quotes the call as you wrote
#' it. If you typed a login into that call, remove the field before you share
#' the error.
#'
#' Only a call for one source, such as [read_sitemap()], raises a
#' `sitemapr_source_error`. A call for several, such as [read_sitemaps()], and
#' [audit_sitemap()] go on with the next source, and report what failed in
#' their result.
#'
#' @section Internal errors:
#' An error that sitemapr did not foresee is a bug in the package. It ends the
#' call with a `sitemapr_internal_error`, also when several sources were given,
#' and no partial result is returned. The condition has the `phase` of the work
#' (`"discover"`, `"fetch"`, `"read"`, `"decode"`, `"expand"`, `"rows"`,
#' `"validate"` or `"combine"`), the `source` (without its login, query and
#' fragment, or `NA`) and the original error as its `parent`. Please report it.
#'
#' A limit set with [setTimeLimit()] normally ends the call with R's own error.
#'
#' @section Warnings:
#' - `sitemapr_http_warning`: a sitemap that an index lists has a status other
#'   than 2xx. The call goes on without it. The fields are `url` and `status`.
#' - `sitemapr_robots_bad_directive`: a `Sitemap:` line in robots.txt that is
#'   no absolute address was skipped.
#' - `sitemapr_robots_unavailable` and `sitemapr_robots_engine_failed`: the
#'   check of robots.txt did not run.
#'
#' With `options(warn = 2)`, R makes an error of a warning, and that ends the
#' call. The first of these warnings does not end it: the result has the status
#' of that sitemap among its problems.
#'
#' @name sitemapr_conditions
#' @aliases sitemapr_error sitemapr_warning
#' @seealso [read_sitemap()], [validate_sitemap()], [discover_sitemaps()]
#' @examples
#' # A missing file is a sitemapr_source_error.
#' result <- tryCatch(
#'   read_sitemap("./no-such-file.xml"),
#'   sitemapr_source_error = function(cnd) {
#'     message("Not read: ", cnd$source)
#'     NULL
#'   }
#' )
NULL
