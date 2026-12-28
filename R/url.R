#' Parse URLs into sitemapr's canonical component set
#'
#' Thin wrapper over `rurl::safe_parse_urls()` that pins the canonicalization
#' options sitemapr relies on (the WHATWG URL standard, IDNA/Punycode host
#' output, dot-segment path normalization, lower-cased host, and RFC 3987 IRI
#' to RFC 3986 URI mapping of the path/query). The host is IDNA-encoded and the
#' path/query are percent-encoded (`path_encoding = "encode"`), so a Unicode
#' `loc`/sitemap URL resolves to its canonical ASCII URI form — the form an
#' HTTP request line actually carries and the form the identity key must
#' compare on. The mapping is a no-op for an already-ASCII URL and never
#' double-encodes an existing `%XX` octet, so query parameters and pre-encoded
#' paths pass through verbatim; entrypoint scheme policy (bare domain to
#' `https://`) belongs to a later unit, not here. The untouched input is
#' preserved in `original_url`.
#'
#' Performance (ADR-005): `rurl::safe_parse_urls()` runs a per-URL R routine
#' (IDNA, Public Suffix List, IRI to URI encoding) and costs ~1.8 ms/URL —
#' ~90 s for a max-size 50 000-`<loc>` sitemap. The vast majority of real
#' `<loc>`s are plain ASCII `http(s)` URLs that this canonicalization leaves
#' byte-for-byte unchanged, so `rurl` is invoked only for the URLs where it can
#' actually change the answer (`url_needs_rurl()`); the rest are resolved from a
#' cheap `curl` component split. The fast path is taken **only where `rurl` is a
#' proven no-op**, so the merged components are identical to running `rurl` on
#' every URL — see the equivalence test in `tests/testthat/test-url.R`. Only
#' `parse_status` differs: a fast row reports `"ok-fast"` (a simple ASCII host,
#' usable, its TLD and Public Suffix List class not evaluated), where `rurl`
#' would say `ok` or a host warning. Test it with `url_parse_usable()`.
#'
#' @param urls Character vector of URL strings.
#' @param compare_passwords For XML loc validation only, assign private
#'   password groups within this batch. Fast rows have no password.
#' @return A data.frame with one row per input URL, including at least
#'   `original_url`, `scheme`, `host`, `port`, `path`, `query`, `fragment`,
#'   `user`, `is_ip_host`, and `parse_status` (rurl's, or `"ok-fast"`).
#' @keywords internal
#' @noRd
parse_url_adapter <- function(urls, compare_passwords = FALSE) {
  n <- length(urls)
  if (n == 0L) {
    return(rurl_parse(urls, compare_passwords))
  }

  fast <- !url_needs_rurl(urls)
  fc_kept <- NULL
  if (any(fast)) {
    fc <- url_fast_components_vec(urls[fast])
    # Candidates that did not resolve to a proven no-op defer to rurl.
    fast[which(fast)[!fc$resolved]] <- FALSE
    fc_kept <- fc[fc$resolved, , drop = FALSE]
  }

  if (!any(fast)) {
    return(rurl_parse(urls, compare_passwords))
  }

  # Build both halves on the identical canonical schema, then restore order.
  fast_df <- url_fast_rows(urls[fast], fc_kept)
  if (compare_passwords) {
    fast_df$password_group <- 0L
  }
  if (all(fast)) {
    return(fast_df)
  }
  slow_df <- rurl_parse(urls[!fast], compare_passwords)
  combined <- rbind(fast_df, slow_df)
  combined[order(c(which(fast), which(!fast))), , drop = FALSE]
}

# The canonical URL-component columns every sitemapr consumer reads. Both the
# rurl output and the fast-path frame are projected onto exactly this set before
# they are combined, so sitemapr depends on the columns it uses, not on rurl's
# full schema width: rurl may add columns (as 2.1.0 did: password, domain, tld,
# domain_ascii/unicode, tld_ascii/unicode, clean_url) without breaking the
# fast/slow rbind. Outside original_url keep only the presence of a password.
url_adapter_cols <- c(
  "original_url",
  "scheme",
  "host",
  "port",
  "path",
  "query",
  "fragment",
  "user",
  "has_password",
  "is_ip_host",
  "parse_status"
)

# The pinned rurl call (canonicalization options sitemapr relies on), projected
# onto sitemapr's canonical column set.
rurl_parse <- function(urls, compare_passwords = FALSE) {
  parsed <- rurl::safe_parse_urls(
    url_drop_dots(urls),
    url_standard = "whatwg",
    host_encoding = "idna",
    path_normalization = "dot_segments",
    case_handling = "lower_host",
    path_encoding = "encode"
  )
  parsed$original_url <- as.character(urls)
  parsed$has_password <- !is.na(parsed$password) & nzchar(parsed$password)
  cols <- url_adapter_cols
  if (compare_passwords) {
    parsed$password_group <- url_password_group(parsed$password, urls)
    cols <- c(cols, "password_group")
  }
  parsed <- parsed[, cols, drop = FALSE]
  parsed$path <- url_normalize_triplets(parsed$path)
  parsed$query <- url_query_keep_malformed(parsed$query, parsed$original_url)
  parsed$query <- url_normalize_triplets(parsed$query, decode = FALSE)
  parsed$port <- url_drop_default_port(parsed$scheme, parsed$port)
  parsed
}

# Resolve the `.` and `..` in the path of an address that is too long for any
# sitemap (over 2,048 characters), as the parser would (WHATWG URL, path state).
# rurl up to 3.1.1 takes time by the square of their number: half a minute for
# one address of 100 kB (#151).
url_drop_dots <- function(urls) {
  parts <- "(?is)^(\\s*(?:https?|ftp):[/\\\\]*[^/\\\\?#]*)([^?#]*)(.*)$"
  dots <- "(?i)(^|[/\\\\])([.]|%2e){1,2}([/\\\\]|$)"
  for (i in which(nchar(urls, type = "bytes") > 2048L)) {
    # The parser drops these wherever they are.
    url <- gsub("[\t\r\n]", "", urls[[i]])
    path <- sub(parts, "\\2", url, perl = TRUE)
    if (grepl(parts, url, perl = TRUE) && grepl(dots, path, perl = TRUE)) {
      urls[[i]] <- paste0(
        sub(parts, "\\1", url, perl = TRUE),
        path_drop_dots(path),
        sub(parts, "\\3", url, perl = TRUE)
      )
    }
  }
  urls
}

# One pass over the segments of `path`, which starts with a slash.
path_drop_dots <- function(path) {
  # strsplit() drops an empty segment at the end, which tells `/a/` from `/a`.
  segments <- strsplit(paste0(path, "/"), "[/\\\\]")[[1L]][-1L]
  plain <- gsub("%2e", ".", segments, ignore.case = TRUE)
  up <- plain == ".."
  stay <- plain == "."
  kept <- integer(length(segments))
  n <- 0L
  for (i in seq_along(segments)) {
    if (up[[i]]) {
      n <- max(n - 1L, 0L)
    } else if (!stay[[i]]) {
      n <- n + 1L
      kept[[n]] <- i
    }
  }
  out <- segments[kept[seq_len(n)]]
  if (up[[length(up)]] || stay[[length(stay)]]) {
    out <- c(out, "")
  }
  paste0("/", paste(out, collapse = "/"))
}

# WHATWG parsing keeps a path's percent-triplets as written, so `/%41` and `/A`
# would get different keys. Normalize them here as RFC 3986 §6.2.2.1-2 says:
# upper-case the hex digits and decode only unreserved octets (ALPHA, DIGIT,
# `-`, `.`, `_`, `~`). Reserved octets such as `%2F` stay encoded, so `/a%2Fb`
# and `/a/b` remain different identities. A malformed escape is left alone.
#
# The query only has its hex upper-cased (`decode = FALSE`), so `?q=%c3%bc` and
# `?q=%C3%BC` share a key while `?q=%7E` and `?q=~` do not. rurl 3.0.1 and 3.1.0
# upper-case it and rurl main keeps it as written; doing it here gives the same
# key under each. A malformed escape such as `%zz` keeps its case as written
# (WHATWG): `url_query_keep_malformed()` undoes older rurl's `%ZZ`.
url_normalize_triplets <- function(x, decode = TRUE) {
  has <- !is.na(x) & grepl("%[0-9A-Fa-f]{2}", x)
  if (!any(has)) {
    return(x)
  }
  # Match a preceding incomplete escape (`%` or `%H`) with the triplet.
  # Keep that prefix verbatim and the triplet encoded: decoding `%31` in
  # `%4%31` would create `%41`, which a second pass would turn into `A`.
  hits <- gregexpr("(%[0-9A-Fa-f]?)?%[0-9A-Fa-f]{2}", x[has])
  regmatches(x[has], hits) <- lapply(
    regmatches(x[has], hits),
    function(m) {
      prefix <- nchar(m) - 3L
      triplet <- substring(m, prefix + 1L)
      octet <- strtoi(substring(triplet, 2L), 16L)
      unreserved <- decode &
        prefix == 0L &
        ((octet >= 0x41 & octet <= 0x5A) |
          (octet >= 0x61 & octet <= 0x7A) |
          (octet >= 0x30 & octet <= 0x39) |
          octet %in% c(0x2D, 0x2E, 0x5F, 0x7E))
      decoded <- vapply(octet, function(o) rawToChar(as.raw(o)), "")
      encoded <- paste0(substr(m, 1L, prefix), ascii_upper(triplet))
      ifelse(unreserved, decoded, encoded)
    }
  )
  x
}

# rurl 3.0.1 and 3.1.0 upper-case the two bytes after every `%` of the query,
# valid triplet or not, in a scan that consumes three bytes per `%`; rurl main
# keeps a malformed escape as written. WHATWG keeps it as written, so `?q=%zz`
# and `?q=%ZZ` are different queries: take the case of those bytes from the
# input (`original`), which rurl's version cannot change. Each `%` of the input
# query survives in rurl's query in order (WHATWG percent-encodes no `%`), and
# rurl's own encoding adds only valid triplets, so the k-th malformed `%` of one
# is the k-th of the other. Should the counts disagree, the query takes rurl
# 3.1.0's spelling (`url_old_rurl_case()`), which is the same whichever rurl
# gave it, so the key never depends on the installed rurl. WHATWG drops a tab
# or newline from the input before parsing, so `src` does too. The path needs
# none of this: rurl 3.1.0 already keeps `/a%zz` as written.
url_query_keep_malformed <- function(query, original) {
  todo <- which(
    !is.na(query) &
      !is.na(original) &
      grepl("%", query, fixed = TRUE) &
      grepl("^[^?#]*\\?", original, perl = TRUE, useBytes = TRUE)
  )
  for (i in todo) {
    src <- sub("^[^?#]*\\?([^#]*).*$", "\\1", original[i], useBytes = TRUE)
    src <- gsub("[\t\n\r]", "", src, useBytes = TRUE)
    query[i] <- url_restore_malformed_case(query[i], src)
  }
  query
}

# Only rurl's parsed user enters the key. Recover the original spelling up
# to the authority's last @ and then the first password separator. Earlier
# @ signs belong to the userinfo, and encoded delimiters stay encoded.
url_user_key <- function(user, original) {
  url_userinfo_component(user, original, password = FALSE)
}

# Reduce the parsed passwords to row numbers before leaving the parser.
# Zero unifies absent and empty passwords, including on the fast path.
url_password_group <- function(password, original) {
  group <- integer(length(original))
  i <- which(!is.na(password) & nzchar(password))
  if (length(i)) {
    value <- url_userinfo_component(password[i], original[i], password = TRUE)
    group[i] <- match(value, value)
  }
  group
}

url_userinfo_component <- function(value, original, password) {
  if (all(is.na(value))) {
    return(value)
  }
  todo <- which(!is.na(original) & grepl("%", value, fixed = TRUE))
  for (i in todo) {
    src <- gsub("[\t\n\r]", "", original[i], useBytes = TRUE)
    src <- sub(
      "^[\\x01-\\x20]*(?:[A-Za-z][A-Za-z0-9+.-]*:)?[/\\\\]*([^/\\\\?#]*)@.*$",
      "\\1",
      src,
      perl = TRUE,
      useBytes = TRUE
    )
    src <- if (password) {
      sub("^[^:]*:", "", src, useBytes = TRUE)
    } else {
      sub(":.*$", "", src, useBytes = TRUE)
    }
    value[i] <- url_restore_malformed_case(value[i], src)
  }
  url_normalize_triplets(value, decode = FALSE)
}

# Byte positions of each `%` that starts no valid percent-triplet.
url_malformed_pct <- function(b) {
  hex <- function(j) {
    j <= length(b) &
      b[pmin(j, length(b))] %in% charToRaw("0123456789ABCDEFabcdef")
  }
  pct <- which(b == charToRaw("%"))
  pct[!(hex(pct + 1L) & hex(pct + 2L))]
}

# Lower-case again each byte after a malformed `%` (two at most, up to the next
# `%`) that rurl upper-cased but `src` spells in lower case.
url_restore_malformed_case <- function(query, src) {
  b <- charToRaw(query)
  s <- charToRaw(src)
  mb <- url_malformed_pct(b)
  ms <- url_malformed_pct(s)
  if (length(mb) == 0L) {
    return(query)
  }
  if (length(mb) != length(ms)) {
    return(url_old_rurl_case(query))
  }
  open <- rep(TRUE, length(mb))
  for (j in 1:2) {
    open <- open & mb + j <= length(b) & ms + j <= length(s)
    open[open] <- b[mb[open] + j] != charToRaw("%")
    raised <- open
    raised[open] <- url_is_raised(b[mb[open] + j], s[ms[open] + j])
    b[mb[raised] + j] <- s[ms[raised] + j]
  }
  rawToChar(b)
}

# Which bytes of `b` are the upper case of the lower-case ASCII letter in `s`.
url_is_raised <- function(b, s) {
  lower <- as.integer(s)
  lower >= 0x61L & lower <= 0x7AL & as.integer(b) == lower - 32L
}

# rurl 3.0.1 and 3.1.0's scan of one query: upper-case the two bytes after each
# `%`, left to right, consuming three bytes per `%`. It only changes case, so
# it gives one result for rurl main's spelling and for the old one's.
url_old_rurl_case <- function(query) {
  at <- gregexpr("%..", query, perl = TRUE, useBytes = TRUE)
  regmatches(query, at) <- lapply(regmatches(query, at), ascii_upper)
  query
}

# A serialized `url` whose query keeps the malformed escapes of `location`, the
# text it was resolved from, or of `base` when `location` has no query of its
# own (`#f`, which keeps the base's query): rurl 3.0.1 and 3.1.0's
# `resolve_url()` upper-cases them (see url_query_keep_malformed()). Its other
# parts are left as they are.
url_serialized_keep_malformed <- function(url, location, base) {
  has <- !is.na(url) & grepl("^[^#]*\\?", url, perl = TRUE, useBytes = TRUE)
  own <- grepl("^[^#]*\\?", location, perl = TRUE, useBytes = TRUE)
  src <- ifelse(own, location, base)
  for (i in which(has)) {
    m <- regexec("^([^?#]*\\?)([^#]*)(.*)$", url[i], useBytes = TRUE)
    part <- regmatches(url[i], m)[[1L]]
    query <- url_query_keep_malformed(part[[3L]], src[i])
    url[i] <- paste0(part[[2L]], query, part[[4L]])
  }
  url
}

# A scheme's default port names the same origin as no port, so both paths
# report it as NA, as rurl's WHATWG default does (WHATWG URL, special schemes).
# rurl releases before that default kept it; normalizing here keeps the port
# column, and the fast/rurl agreement, the same under either.
url_default_ports <- c(
  http = 80L,
  https = 443L,
  ws = 80L,
  wss = 443L,
  ftp = 21L
)

url_drop_default_port <- function(scheme, port) {
  port <- as.integer(port)
  def <- unname(url_default_ports[ascii_lower(as.character(scheme))])
  port[!is.na(port) & !is.na(def) & port == def] <- NA_integer_
  port
}

# `:port`, or "" for no port and for the scheme's default one.
url_port_suffix <- function(scheme, port) {
  port <- url_drop_default_port(scheme, port)
  ifelse(is.na(port), "", paste0(":", port))
}

# The site of each parsed row, `scheme://host[:port]` without userinfo. This is
# the one rule for "same site": two rows are on the same site when their origins
# are equal (RFC 6454 §4). It decides sitemap scope and where credentials may
# go, so no caller writes its own comparison. A row the parser refused has the
# origin "NA://NA", so a caller that could meet two of them checks the host.
url_origin <- function(parsed) {
  paste0(
    parsed$scheme,
    "://",
    parsed$host,
    url_port_suffix(parsed$scheme, parsed$port)
  )
}

# Cheap, vectorized first cut: a URL MIGHT need rurl if it is not pure ASCII, or
# carries a `%` (possible escape normalization), or contains a character rurl
# would percent-encode or that complicates parsing. Returning TRUE only routes a
# URL to rurl; the exact per-component decision is `url_fast_components_vec()`.
# Conservative by design: a false TRUE costs only speed, never correctness.
url_needs_rurl <- function(urls) {
  is.na(urls) |
    grepl("[\\x80-\\xff]", urls, perl = TRUE, useBytes = TRUE) | # non-ASCII
    grepl("%", urls, fixed = TRUE) | # existing escape; rurl owns it
    grepl("@", urls, fixed = TRUE) | # userinfo; defer to rurl
    grepl("[^A-Za-z0-9._~:/?#&=-]", urls) # any char outside the no-op set
}

# Path segments and query allow only characters rurl's `encode` config leaves
# untouched (verified empirically): unreserved + `/` in the path; additionally
# `&` `=` `?` in the query. Anything else (sub-delims, parens, `:` in a path,
# `+`, `;`, ...) is encoded by rurl, so such a URL is not fast-eligible.
# Vectorized over a character vector of paths -> logical vector.
url_path_is_noop <- function(path) {
  empty <- is.na(path) | !nzchar(path)
  # No dot-segments or empty segments: rurl resolves `/./` and `/../` and keeps
  # `//`; deferring `//` only costs speed, never correctness.
  # `(^|/)[.]{1,2}(/|$)` matches a `.`/`..` segment anywhere (equivalent to the
  # per-segment `%in% c(".", "..")` check); `//` is tested directly.
  ok <- grepl("^[A-Za-z0-9._~/-]*$", path) &
    !grepl("//", path, fixed = TRUE) &
    !grepl("(^|/)[.]{1,2}(/|$)", path)
  empty | (!is.na(ok) & ok)
}

# Vectorized over a character vector of queries -> logical vector.
url_query_is_noop <- function(query) {
  is.na(query) | !nzchar(query) | grepl("^[A-Za-z0-9._~&=/?-]*$", query)
}

# A host is fast-eligible only when it is unambiguously a DNS name: ASCII
# letters/digits/dots/hyphens whose rightmost label contains a letter. That
# excludes every IP-literal form (dotted-quad, decimal, hex, IPv6) so the
# security-sensitive `is_ip_host` flag is never guessed here — those defer to
# rurl, which owns IP detection. Vectorized over a
# character vector of hosts -> logical vector.
url_host_is_dns_name <- function(host) {
  ok <- !is.na(host) & nzchar(host) & grepl("^[A-Za-z0-9.-]+$", host)
  last <- sub("^.*\\.", "", host)
  # A 0x hex last label sends the host to WHATWG's IPv4 parser, so it is no
  # DNS name ("0x7f.0x1").
  ok & grepl("[A-Za-z]", last) & !grepl("^0[xX][0-9a-fA-F]*$", last)
}

# A port is resolved here only when it has 1 to 5 digits and is at most 65535
# (WHATWG's u16 range, the one `rurl_parse()` pins). A longer digit string
# (`:00000000080`) or a larger value defers to rurl, which decides whether it
# is valid; it is never passed to `as.integer()`, which would warn and give NA.
url_fast_authority <- function(auth) {
  host <- auth
  port <- rep(NA_integer_, length(auth))
  has_colon <- grepl(":", auth, fixed = TRUE)
  pm <- regmatches(auth, regexec("^([^:]+):([0-9]{1,5})$", auth))
  colon_ok <- lengths(pm) == 3L
  ci <- which(has_colon & colon_ok)
  if (length(ci)) {
    cmat <- do.call(rbind, pm[ci])
    host[ci] <- cmat[, 2L]
    port[ci] <- as.integer(cmat[, 3L])
  }
  in_range <- is.na(port) | port <= 65535L
  list(
    host = host,
    port = port,
    colon_ok = !has_colon | (colon_ok & in_range)
  )
}

url_fast_query <- function(u) {
  has_q <- grepl("?", u, fixed = TRUE)
  query <- rep(NA_character_, length(u))
  query[has_q] <- sub("^[^?]*\\?([^#]*).*$", "\\1", u[has_q])
  invalid <- has_q & (is.na(query) | !nzchar(query) | !url_query_is_noop(query))
  list(
    query = query,
    valid = !invalid
  )
}

url_fast_fragment <- function(u) {
  fragment <- rep(NA_character_, length(u))
  has_f <- grepl("#", u, fixed = TRUE)
  fragment[has_f] <- sub("^[^#]*#(.*)$", "\\1", u[has_f])
  fragment[!is.na(fragment) & !nzchar(fragment)] <- NA_character_
  fragment
}

url_fast_empty_components <- function(n) {
  list(
    scheme = rep(NA_character_, n),
    host = rep(NA_character_, n),
    port = rep(NA_integer_, n),
    path = rep(NA_character_, n),
    query = rep(NA_character_, n),
    fragment = rep(NA_character_, n),
    resolved = rep(FALSE, n)
  )
}

url_fast_set_resolved <- function(out, oi, keep, sch, h, p, pth, q, frag) {
  kept <- which(keep)
  gi <- oi[kept]
  out$resolved[gi] <- TRUE
  out$scheme[gi] <- sch[kept]
  out$host[gi] <- ascii_lower(h[kept])
  out$port[gi] <- p[kept]
  out$path[gi] <- pth[kept]
  out$query[gi] <- q[kept]
  out$fragment[gi] <- frag[kept]
  out
}

url_fast_apply_matches <- function(out, u, mm, ok) {
  oi <- which(ok)
  uok <- u[ok]
  mat <- do.call(rbind, mm[ok]) # cols: full, scheme, authority, path
  sch <- ascii_lower(mat[, 2L])
  auth <- mat[, 3L]
  rawpath <- mat[, 4L]

  keep <- sch %in% c("http", "https")
  authority <- url_fast_authority(auth)
  h <- authority$host
  p <- authority$port
  keep <- keep & authority$colon_ok
  keep <- keep & url_host_is_dns_name(h)

  pth <- ifelse(is.na(rawpath) | !nzchar(rawpath), "/", rawpath)
  keep <- keep & url_path_is_noop(pth)

  query <- url_fast_query(uok)
  keep <- keep & query$valid
  url_fast_set_resolved(
    out,
    oi,
    keep,
    sch,
    h,
    p,
    pth,
    query$query,
    url_fast_fragment(uok)
  )
}

# Split fast-prefiltered URLs into components by regex and confirm every one is
# a proven rurl no-op, in a single vectorized pass. Returns a data.frame with
# one row per input URL: the six component columns plus a `resolved` logical
# that is TRUE only where every component is a confirmed no-op (a FALSE row
# defers to rurl; its component cells are NA). Done by slicing the raw string
# (not `curl::curl_parse_url`, which returns decoded query `params` rather than
# the raw query) so the fast-path components are literally the input's — which,
# for a no-op URL, is exactly what rurl emits.
url_fast_components_vec <- function(u) {
  out <- url_fast_empty_components(length(u))
  mm <- regmatches(
    u,
    regexec("^([A-Za-z][A-Za-z0-9+.-]*)://([^/?#]+)(/[^?#]*)?", u)
  )
  ok <- lengths(mm) == 4L # full + 3 groups; 0 = no match -> defer to rurl
  if (any(ok)) {
    out <- url_fast_apply_matches(out, u, mm, ok)
  }

  data.frame(
    scheme = out$scheme,
    host = out$host,
    port = out$port,
    path = out$path,
    query = out$query,
    fragment = out$fragment,
    resolved = out$resolved,
    stringsAsFactors = FALSE
  )
}

# Assemble the fast rows onto sitemapr's canonical column set
# (`url_adapter_cols`) from the resolved-component frame
# (`url_fast_components_vec()`, `resolved` rows only). The host is a confirmed
# DNS name so is_ip_host is FALSE. The components (scheme, host, port, path,
# query, user, is_ip_host) are byte-identical to rurl by the no-op invariant.
#
# parse_status is `"ok-fast"`, a sitemapr value and not a rurl verdict: a
# simple ASCII host parsed by the fast path, usable, with its TLD and Public
# Suffix List class not evaluated. rurl would say `ok` or one of the host
# warnings (`warning-no-tld`, `warning-invalid-tld`, `warning-public-suffix`)
# for it, all usable, so `url_parse_usable()` treats both paths alike.
# Asking rurl per host would cost a full parse per distinct host.
url_fast_rows <- function(urls, fc) {
  data.frame(
    original_url = as.character(urls),
    scheme = fc$scheme,
    host = fc$host,
    port = url_drop_default_port(fc$scheme, fc$port),
    path = fc$path,
    query = fc$query,
    fragment = fc$fragment,
    user = NA_character_,
    has_password = FALSE,
    is_ip_host = FALSE,
    parse_status = "ok-fast",
    stringsAsFactors = FALSE
  )[, url_adapter_cols, drop = FALSE]
}

# Statuses whose row still has a usable scheme and host: every `ok*` (rurl's
# `ok`, `ok-ftp`, `ok-scheme-relative` and the fast path's `ok-fast`) and
# rurl's three host warnings, which
# flag a host with no or an unknown TLD or one that is itself a public
# suffix (`localhost`, `example.test`, `co.uk`). Those hosts are real fetch
# targets and parse, so a caller that needs a parsed URL accepts them; it
# still checks the scheme it needs. `error`, `warning-userinfo` and NA are
# not usable. Vectorized over a character vector of statuses.
url_parse_usable <- function(status) {
  status <- as.character(status)
  !is.na(status) &
    (startsWith(status, "ok") |
      status %in%
        c("warning-no-tld", "warning-invalid-tld", "warning-public-suffix"))
}

# Preserve userinfo for ssrfr when the canonical key would lose it. The
# fixed user with an empty password keeps these targets distinct from clean
# URLs and from a real username (a literal colon is a separator). Never put
# a submitted password in a key. Site discovery drops the whole authority's
# userinfo when building its origin, so it needs the marker for either part.
build_fetch_key <- function(parsed, site = FALSE) {
  has_user <- !is.na(parsed$user) & nzchar(parsed$user)
  if (site) {
    key <- url_origin(parsed)
    mark <- has_user | parsed$has_password
  } else {
    key <- build_loc_key(parsed)
    mark <- parsed$has_password
    # An encoded username can decode to empty. Keep the usual username key
    # only if ssrfr still refuses it without the password. L0 never does DNS.
    for (i in which(has_user & mark)) {
      check <- ssrfr::ssrf_inspect_url(key[[i]], layer = "L0")
      mark[i] <- !identical(check$code, "userinfo")
    }
  }
  key[mark] <- sub("://([^/?#]*@)?", "://redacted:@", key[mark])
  key
}

# A key as results show it. A user name can be a token (#145).
hide_key_login <- function(key) {
  sub("^([^/?#]*://)[^/?#]*@", "\\1redacted:@", key)
}

# Keep the submitted fetch identity for refused references in reports, without
# the login. Leave other URLs as advertised.
# The text decides for one without "scheme://": a version of rurl can read
# "user:pw/x@a.test/" as an address with the scheme "user".
refused_source_ref <- function(url) {
  if (is.na(url) || !grepl(at_sign, url)) {
    return(url)
  }
  if (!has_explicit_scheme(url)) {
    return(hide_login(url))
  }
  parsed <- parse_url_adapter(url)
  if (!is_one_web_address(parsed) || has_login_in_path(url)) {
    return(hide_unreadable_login(url))
  }
  userinfo <- parsed$has_password || !is.na(parsed$user) && nzchar(parsed$user)
  if (userinfo) hide_key_login(build_fetch_key(parsed)) else url
}

# Addresses that a document or robots.txt names, as a result shows them: those
# that are `unread` can hold a login (#172).
unread_refs <- function(urls, unread) {
  for (i in which(unread)) {
    urls[[i]] <- refused_source_ref(urls[[i]])
  }
  urls
}

# Not one with a comma in the host, which is between two addresses
# (is_host_and_port()).
is_one_web_address <- function(parsed) {
  url_parse_usable(parsed$parse_status) &&
    parsed$scheme %in% c("http", "https") &&
    !grepl("[,;]", parsed$host)
}

# Does the path of `url` hold another address with a password (#164)? A redirect
# to "<https://user:pw@b.test/>" reads as a path of the same site. By now the
# parser has escaped what stood before it. A path that begins with
# "user:pw@b.test/" is one too: "https:/user:pw@b.test/" was meant.
has_login_in_path <- function(url) {
  text <- gsub("(?i)%(20|22|3c|c2%a0|ef%bb%bf)", " ", url, perl = TRUE)
  path <- sub("^[^:]*://[^/\\\\?#]*[/\\\\]*", "", text)
  login <- "[^/?#]*:[^/?#]*@[^/?#]*[.][^/?#]*/"
  below <- "(?i)^[^?#]*https?:?/[^?#]*/"
  scheme_mistyped(url) ||
    two_addresses(paste("https://a.test/", path)) ||
    grepl(paste0("^", login), path) ||
    # The parser made a slash of the backslash in "https://IT\\user:pw@b.test/".
    grepl(paste0(below, login), path, perl = TRUE)
}

#' Assemble sitemapr's canonical sitemap URL (identity key)
#'
#' Builds the canonical sitemap URL string from the parsed component set. This
#' also supplies the fetch target, subject to the guard in `build_fetch_key()`.
#'
#' Unlike `rurl::clean_url` — which is a display helper that drops port, query,
#' and fragment, and so would produce the wrong fetch URL for a dynamic sitemap
#' endpoint or a paginated `sitemapindex` child (`?page=2`) and the wrong
#' identity for a non-default port — this build keeps the components that
#' matter and canonicalizes the ones that don't (SITE-vrgszbnu):
#'
#' \itemize{
#'   \item \strong{user name} — escapes follow the query rule below. The
#'     password is omitted.
#'   \item \strong{host, path} — kept (host already IDNA/lower-cased
#'     and path dot-segment-normalized by `parse_url_adapter()`).
#'   \item \strong{query} — kept, with the hex of a valid percent-escape
#'     upper-cased, a malformed one (`%zz`) kept as written, and nothing
#'     decoded. A sitemap served from a dynamic route
#'     (`sitemap.php?page=2`) or a query-parametrized index child is a distinct
#'     resource; dropping the query would fetch the wrong document. Tracking-
#'     parameter stripping is deliberately NOT attempted (the server is the
#'     authority for what a query means).
#'   \item \strong{port} — kept when explicit and non-default; the scheme's
#'     default port (`:80` for http, `:443` for https) is dropped so that
#'     `https://h:443/s` and `https://h/s` are one identity (the default-port
#'     equivalence bug this fixes).
#'   \item \strong{fragment} — dropped. A fragment is never sent over HTTP and
#'     does not identify a separate fetched resource (RFC 3986 §3.5), so it
#'     belongs to neither the fetch URL nor the identity.
#' }
#'
#' Vectorized over rows.
#'
#' @param parsed A parsed structure from `parse_url_adapter()` (one or many
#'   rows).
#' @return Character vector of canonical sitemap URLs, one per input row.
#' @keywords internal
#' @noRd
build_loc_key <- function(parsed) {
  blank <- function(x) is.na(x) | !nzchar(x)

  scheme <- as.character(parsed$scheme)
  host <- as.character(parsed$host)
  path <- as.character(parsed$path)
  query <- as.character(parsed$query)
  user <- url_user_key(as.character(parsed$user), parsed$original_url)

  userinfo <- ifelse(blank(user), "", paste0(user, "@"))
  path_part <- ifelse(blank(path), "", path)
  query_part <- ifelse(blank(query), "", paste0("?", query))

  paste0(
    scheme,
    "://",
    userinfo,
    host,
    url_port_suffix(scheme, parsed$port),
    path_part,
    query_part
  )
}
