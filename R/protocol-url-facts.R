# URL facts shared by the loc, text, index and hreflang checks.

# Classify a raw `<loc>` string's absoluteness from the ORIGINAL text, never the
# parsed scheme: `rurl` synthesizes an `http` scheme for a relative input
# (`/page` parses as host `page`), so absoluteness can only be read off the
# original string. Returns "http(s)" (absolute and fetchable), "other-scheme"
# (an absolute URI with a non-http(s) scheme such as `ftp:`/`data:`/`mailto:`),
# or "relative" (no scheme, or a scheme-relative `//host/...`).
loc_absoluteness <- function(loc) {
  out <- rep("relative", length(loc))
  has_scheme <- grepl("^[A-Za-z][A-Za-z0-9+.-]*:", loc)
  is_httpish <- grepl("^https?://", loc, ignore.case = TRUE)
  out[has_scheme] <- "other-scheme"
  out[is_httpish] <- "http(s)"
  out
}

# An invalid percent-escape is a `%` not followed by two hex digits (RFC 3986
# §2.1). A well-escaped `%XX` and a literal-free URL are both clean.
has_invalid_escape <- function(loc) {
  grepl("%(?![0-9A-Fa-f]{2})", loc, perl = TRUE)
}

# A character that must be percent-encoded and is illegal unescaped in BOTH an
# RFC 3986 URI and an RFC 3987 IRI (RFC 3987 only adds non-ASCII `ucschar`, so
# every ASCII "excluded"/"unwise" character stays illegal): a raw space, the
# RFC 3986 excluded set (`" < > \ ^ ` `` ` `` ` { | }`), and C0/DEL controls.
# `%` is deliberately excluded (a malformed escape is the INVALID_ESCAPE code
# and a well-formed `%XX` is conformant); `#` is excluded (the fragment lint).
# Drives the `warning` tier of PROTOCOL_URL_NOT_ESCAPED (ADR-005 decision 2).
# The control range deliberately starts at \x01, not \x00: a NUL can never
# reach this predicate on either path, so widening it would be dead code. The
# text path raises in `text_as_string()` (`rawToChar()` rejects an embedded
# NUL) and libxml2 rejects a NUL at parse both as a raw byte and as `&#0;` —
# it is not a legal XML character at all (XML 1.0 §2.2). Verified on
# SITE-lcmvzpel; do not "fix" the boundary.
has_uri_illegal_char <- function(loc) {
  grepl("[ \"<>\\\\^`{|}\x01-\x1f\x7f]", loc, perl = TRUE, useBytes = TRUE)
}

# A raw non-ASCII byte marks a `<loc>` written as an IRI (RFC 3987): conformant
# per sitemaps.org, but crawlers fetch its percent-encoded URI form. Drives the
# `info` tier of PROTOCOL_URL_NOT_ESCAPED (ADR-005 decision 2). Byte-wise so a
# multibyte UTF-8 sequence is detected regardless of the string's declared enc.
has_non_ascii <- function(loc) {
  grepl("[\\x80-\\xff]", loc, perl = TRUE, useBytes = TRUE)
}

# The scheme+host+port authority of a parsed row, with the scheme's default port
# collapsed (matching build_loc_key()), used for same-origin scope comparison.
loc_authority <- function(parsed) {
  scheme <- as.character(parsed$scheme)
  host <- as.character(parsed$host)
  port <- parsed$port
  is_default <- (scheme == "http" & port == 80L) |
    (scheme == "https" & port == 443L)
  drop_port <- is.na(port) | (!is.na(is_default) & is_default)
  paste0(scheme, "://", host, ifelse(drop_port, "", paste0(":", port)))
}

# The sitemap's own directory prefix: its path up to and including the last `/`.
# `/a/sitemap.xml` -> `/a/`; `/sitemap.xml` -> `/`; empty -> `/`.
loc_directory_prefix <- function(path) {
  path <- as.character(path)
  path[is.na(path) | !nzchar(path)] <- "/"
  sub("[^/]*$", "", path)
}

loc_scope_self <- function(sitemap_url) {
  if (is.na(sitemap_url)) {
    return(list(authority = NA_character_, directory = NA_character_))
  }

  parsed_self <- parse_url_adapter(sitemap_url)
  list(
    authority = loc_authority(parsed_self),
    directory = loc_directory_prefix(parsed_self$path)
  )
}

# Percent-decoded character length of each URL. utils::URLdecode is per-string
# and can error on a malformed escape, so decode defensively and fall back to
# the raw string (the invalid-escape rule reports malformed escapes separately).
loc_decoded_length <- function(l) {
  vapply(
    l,
    function(x) {
      nchar(tryCatch(utils::URLdecode(x), error = function(e) x))
    },
    integer(1),
    USE.NAMES = FALSE
  )
}

# TRUE where an absolute http(s) URL that parsed with no host (`no_host`) has
# a host and lost it only to an invalid port: out of range (`:99999`) or not a
# number (`:80x`). As in the WHATWG parser for a special scheme, any run of `/`
# or `\` follows `scheme:` (`https:///a.com:99999/` has host `a.com`), and the
# authority runs from there to the first `/`, `\`, `?` or `#`, and from after
# its last `@`; its port follows the first `:` outside an IPv6 literal's
# brackets. The host part and the port must both be non-empty (`https://:80/`
# has no host), and the URL with the port removed must parse with a host, so
# rurl decides what is valid: `:00080` parses and never reaches here.
# Vectorized over `l`, the absolute locs (never NA).
loc_bad_port <- function(l, no_host) {
  out <- rep(FALSE, length(l))
  idx <- which(no_host)
  if (length(idx) == 0L) {
    return(out)
  }
  # Match the parser's preprocessing without changing the reported loc.
  clean <- gsub("[\t\r\n]", "", l[idx])
  parts <- regmatches(
    clean,
    regexec("^([A-Za-z][A-Za-z0-9+.-]*:[/\\\\]*)([^/\\\\?#]*)(.*)$", clean)
  )
  matched <- lengths(parts) == 4L
  # Every absolute loc starts `http(s):` and so matches; this guards the
  # `do.call(rbind, ...)` below, which gives NULL for an empty list.
  if (!any(matched)) {
    return(out)
  }
  idx <- idx[matched]
  parts <- do.call(rbind, parts[matched])
  # The host and port, after the authority's last `@`. Userinfo is dropped
  # from the reparse below: it never decides whether the host parses.
  hostport <- sub("^.*@", "", parts[, 3L])
  hp <- regmatches(
    hostport,
    regexec("^(\\[[^\\]]*\\]|[^:\\[]*):(.*)$", hostport, perl = TRUE)
  )
  split <- lengths(hp) == 3L
  hp_mat <- matrix("", nrow = length(hp), ncol = 3L)
  if (any(split)) {
    hp_mat[split, ] <- do.call(rbind, hp[split])
  }
  host_part <- hp_mat[, 2L]
  port_part <- hp_mat[, 3L]
  cand <- split & nzchar(host_part) & nzchar(port_part)
  if (!any(cand)) {
    return(out)
  }
  # A slash keeps trailing host whitespace inside the authority, where it
  # remains invalid even when the input ends immediately after the port.
  reparsed <- parse_url_adapter(paste0(parts[cand, 2L], host_part[cand], "/"))
  host <- as.character(reparsed$host)
  out[idx[cand]] <- !is.na(host) & nzchar(host)
  out
}

# For each position of `x`, the position of the first eligible element equal
# to it; NA where the position is not eligible or `x` is NA (`match()` would
# pair one NA with another). A position whose result is below its own index
# repeats an earlier eligible value. Shared by the XML and text duplicate
# passes; it builds no binding from a value, so a value of any length is safe.
first_occurrence <- function(x, eligible) {
  out <- rep(NA_integer_, length(x))
  pos <- which(eligible & !is.na(x))
  out[pos] <- pos[match(x[pos], x[pos])]
  out
}

# One number per distinct combination of the vectors' values, in linear time.
# NA is a value of its own, unlike in a pasted key, where it reads as "NA".
combination_id <- function(...) {
  Reduce(
    function(id, x) {
      values <- unique(x)
      # A double: the product passes the largest integer at 46,341 values.
      pair <- as.numeric(id) * length(values) + match(x, values)
      match(pair, unique(pair))
    },
    list(...),
    0
  )
}
