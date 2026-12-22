# URL handling follows the sitemap spec exactly and never reshapes a URL's
# meaning (ADR-005): we report the raw bytes and use the canonical form only as
# a comparison key and a `resolves-to` hint. A `<loc>` is validated as: absolute
# `http`/`https`, host present, shorter than 2048 chars, in the sitemap's scope,
# and with valid percent-escaping. Two spec-grounded findings fall out of the
# raw-vs-canonical delta: equivalence (a sitemapr lint the spec is silent on) is
# split by confidence into byte-identical repeats (`PROTOCOL_DUPLICATE_LOC`) and
# equivalent URLs whose raw bytes differ (`PROTOCOL_URL_EQUIVALENT`);
# encoding conformance (mandated: URLs must be URL-escaped per RFC 3986/3987)
# surfaces as `PROTOCOL_URL_NOT_ESCAPED` (`info` for a raw IRI, `warning` for a
# char illegal in both a URI and an IRI). The canonical key is sitemapr's own
# `build_loc_key()` (keeps query, collapses the scheme's default port, drops the
# fragment) and NEVER `rurl::clean_url`/`get_clean_url`, which discard the
# meaningful query/port that distinguish two sitemap entries. IRIs are accepted
# and compared in their percent-encoded URI form (the RFC 3987 -> 3986 mapping
# is done once in `parse_url_adapter()` via `path_encoding = "encode"`).

# Per-`<loc>` URL rules over the parsed rows. Returns a (possibly empty)
# protocol-findings tibble. `sitemap_url` is the sitemap's own absolute URL,
# used for scope; `NA` skips the scope check (undefined without an origin).
# Non-absolute (relative or non-http(s) scheme) locs -> a single clear finding
# per entry; the remaining URL-structure checks assume an absolute http(s) URL.
loc_not_absolute_findings <- function(loc, bad, base) {
  out <- list()
  for (j in bad) {
    out[[length(out) + 1L]] <- protocol_url_finding(
      "PROTOCOL_URL_NOT_ABSOLUTE",
      "error",
      "entry",
      base,
      j,
      loc[j],
      sprintf(
        "<loc> '%s' is not an absolute http/https URL.",
        loc[j]
      )
    )
  }
  out
}

# URL-structure findings for one absolute http(s) `<loc>` at entry `j`, built
# from the per-entry flags precomputed vectorized by `validate_loc_urls()`:
# bad port and no-host (both terminal), over-length, invalid escape,
# not-escaped (IRI/illegal char), fragment, userinfo, out-of-scope. `f` is a
# named list for this one entry; `canonical` is its RFC-3986 URI form (for the
# not-escaped `info` message that names the resolved URL crawlers fetch).
loc_single_url_findings <- function(l, j, f, sitemap_url, base, canonical) {
  if (f$bad_port) {
    return(list(protocol_url_finding(
      "PROTOCOL_URL_BAD_PORT",
      "error",
      "entry",
      base,
      j,
      l,
      sprintf("<loc> '%s' has an invalid port.", l)
    )))
  }
  if (f$no_host) {
    return(list(protocol_url_finding(
      "PROTOCOL_URL_NO_HOST",
      "error",
      "entry",
      base,
      j,
      l,
      sprintf("<loc> '%s' has no host component.", l)
    )))
  }

  out <- list()

  if (f$too_long) {
    out <- c(
      out,
      list(protocol_url_finding(
        "PROTOCOL_URL_TOO_LONG",
        "warning",
        "entry",
        base,
        j,
        l,
        sprintf(
          "<loc> is %d characters; sitemap URLs must be under 2048.",
          nchar(l)
        )
      ))
    )
  }

  if (f$decoded_too_long) {
    out <- c(
      out,
      list(protocol_url_finding(
        "PROTOCOL_URL_DECODED_TOO_LONG",
        "error",
        "entry",
        base,
        j,
        l,
        sprintf(
          paste0(
            "<loc> decodes to %d characters; Yandex rejects a decoded URL ",
            "longer than 1024."
          ),
          loc_decoded_length(l)
        )
      ))
    )
  }

  c(
    out,
    loc_escape_findings(l, j, f, base, canonical),
    loc_url_component_findings(l, j, f, sitemap_url, base)
  )
}

loc_invalid_escape_finding <- function(l, j, base) {
  protocol_url_finding(
    "PROTOCOL_URL_INVALID_ESCAPE",
    "error",
    "entry",
    base,
    j,
    l,
    sprintf("<loc> '%s' contains an invalid percent-escape.", l)
  )
}

loc_not_escaped_finding <- function(l, j, base, severity, message) {
  protocol_url_finding(
    "PROTOCOL_URL_NOT_ESCAPED",
    severity,
    "entry",
    base,
    j,
    l,
    message
  )
}

loc_escape_findings <- function(l, j, f, base, canonical) {
  out <- list()

  if (f$invalid_escape) {
    out <- c(out, list(loc_invalid_escape_finding(l, j, base)))
  }

  if (f$not_escaped_warn) {
    out <- c(
      out,
      list(loc_not_escaped_finding(
        l,
        j,
        base,
        "warning",
        sprintf(
          paste0(
            "<loc> '%s' contains a character illegal unescaped in both a URI ",
            "and an IRI; sitemap URLs must be RFC-3986 percent-escaped."
          ),
          l
        )
      ))
    )
  } else if (f$not_escaped_info) {
    out <- c(
      out,
      list(loc_not_escaped_finding(
        l,
        j,
        base,
        "info",
        sprintf(
          paste0(
            "<loc> '%s' is a valid IRI written unescaped; crawlers fetch its ",
            "percent-encoded URI form: '%s'."
          ),
          l,
          canonical
        )
      ))
    )
  }

  out
}

loc_fragment_finding <- function(l, j, base) {
  protocol_url_finding(
    "PROTOCOL_URL_FRAGMENT",
    "info",
    "entry",
    base,
    j,
    l,
    sprintf("<loc> '%s' contains a fragment, which crawlers ignore.", l)
  )
}

loc_userinfo_finding <- function(l, j, base) {
  protocol_url_finding(
    "PROTOCOL_URL_USERINFO",
    "info",
    "entry",
    base,
    j,
    l,
    sprintf("<loc> '%s' contains userinfo, which crawlers ignore.", l)
  )
}

loc_url_component_findings <- function(l, j, f, sitemap_url, base) {
  out <- list()

  if (f$fragment) {
    out <- c(out, list(loc_fragment_finding(l, j, base)))
  }

  if (f$userinfo) {
    out <- c(out, list(loc_userinfo_finding(l, j, base)))
  }

  if (f$out_of_scope) {
    out <- c(
      out,
      list(protocol_url_finding(
        "PROTOCOL_URL_OUT_OF_SCOPE",
        "warning",
        "entry",
        base,
        j,
        l,
        sprintf(
          paste0(
            "<loc> '%s' is outside the sitemap's scope (same host and ",
            "same-or-lower path as %s)."
          ),
          l,
          sitemap_url
        )
      ))
    )
  }

  out
}

# Compare the shared key within each private password group. Keep positions
# in the original vector so interleaved groups still name their first holder.
loc_first_equivalent <- function(keys, group, eligible) {
  if (!any(group != 0L)) {
    return(first_occurrence(keys, eligible))
  }
  first <- rep(NA_integer_, length(keys))
  for (i in split(which(eligible), group[eligible])) {
    first[i] <- i[match(keys[i], keys[i])]
  }
  first
}

# Equivalence detection over the absolute, host-bearing entries only, split into
# two confidence tiers (ADR-005 decision 1; both `warning`). A repeat whose RAW
# `<loc>` bytes are identical to an earlier entry is a plain duplicate
# (`PROTOCOL_DUPLICATE_LOC`, "identical to entry N"); a repeat whose raw bytes
# differ but whose canonical key and private password group match an
# earlier entry likely resolves to the same URL (`PROTOCOL_URL_EQUIVALENT`,
# naming the resolved form). Each repeat is flagged against its own entry.
# `keys` is the precomputed canonical key per absolute row (built once by the
# caller and reused by the not-escaped `info` message).
#
# The first holders come from `first_occurrence()`, never from a URL-named
# binding: an R name is capped at 10,000 bytes, and a loc or its canonical key
# can be longer (SITE-cdtaemxi). The canonical tier looks only at rows that are
# not raw repeats; the first holder of a key is never a raw repeat, so this is
# the same holder the raw-then-canonical scan would name.
loc_duplicate_findings <- function(parsed, absolute, loc, base, keys) {
  has_host <- !is.na(parsed$host) & nzchar(as.character(parsed$host))
  if (!any(has_host)) {
    return(list())
  }
  raw <- loc[absolute]
  pos <- seq_along(raw)
  first_raw <- first_occurrence(raw, has_host)
  raw_repeat <- has_host & first_raw < pos
  first_canon <- loc_first_equivalent(
    keys,
    parsed$password_group,
    has_host & !raw_repeat
  )
  canon_repeat <- !raw_repeat & first_canon < pos
  out <- list()
  for (k in which(raw_repeat | canon_repeat)) {
    j <- absolute[k]
    if (raw_repeat[k]) {
      out[[length(out) + 1L]] <- protocol_url_finding(
        "PROTOCOL_DUPLICATE_LOC",
        "warning",
        "entry",
        base,
        j,
        raw[k],
        sprintf(
          "<loc> is byte-identical to entry %d.",
          absolute[first_raw[k]]
        )
      )
    } else {
      out[[length(out) + 1L]] <- protocol_url_finding(
        "PROTOCOL_URL_EQUIVALENT",
        "warning",
        "entry",
        base,
        j,
        raw[k],
        sprintf(
          "<loc> likely resolves to the same URL as entry %d: '%s'.",
          absolute[first_canon[k]],
          keys[k]
        )
      )
    }
  }
  out
}

# Yandex hard-rejects a <loc> whose percent-DECODED whole-URL length exceeds
# ~1,024 chars (sitemap-spec §12.5) - distinct from PROTOCOL_URL_TOO_LONG (raw,
# 2,048, warning). Measured on the decoded whole URL (query counts; not
# per-segment); a value that decodes short is accepted. yandex ruleset only, so
# the baseline / google / bing paths are unaffected.
loc_decoded_over_limit <- function(l, ruleset) {
  if (!identical(loc_scope_engine(ruleset), "yandex")) {
    return(rep(FALSE, length(l)))
  }
  loc_decoded_length(l) > 1024L
}

loc_rule_flags <- function(
  loc,
  absolute,
  parsed,
  sitemap_url,
  ruleset = NULL,
  scope = NULL
) {
  l <- loc[absolute]
  host <- as.character(parsed$host)
  user <- as.character(parsed$user)
  path <- as.character(parsed$path)
  self <- loc_scope_self(sitemap_url)

  no_host <- is.na(host) | !nzchar(host)
  bad_port <- loc_bad_port(l, no_host)
  applies <- !no_host
  not_escaped_warn <- applies & has_uri_illegal_char(l)
  out_of_scope <- loc_out_of_scope(parsed, path, applies, self, ruleset)
  if (!is.null(scope)) {
    scope$eligible <- any(applies & !bad_port)
    scope$origin <- !is.na(self$authority)
  }

  list(
    bad_port = bad_port,
    no_host = no_host,
    too_long = applies & nchar(l) >= 2048L,
    decoded_too_long = applies & loc_decoded_over_limit(l, ruleset),
    invalid_escape = applies & has_invalid_escape(l),
    not_escaped_warn = not_escaped_warn,
    not_escaped_info = applies & !not_escaped_warn & has_non_ascii(l),
    fragment = applies & grepl("#", l, fixed = TRUE),
    userinfo = applies & !is.na(user) & nzchar(user),
    out_of_scope = out_of_scope
  )
}

loc_flag_at <- function(flags, k) {
  lapply(flags, function(x) x[k])
}

loc_flag_hits <- function(flags) {
  Reduce(`|`, flags)
}

loc_rule_findings <- function(loc, absolute, flags, sitemap_url, base, keys) {
  l <- loc[absolute]
  out <- list()
  for (k in which(loc_flag_hits(flags))) {
    out <- c(
      out,
      loc_single_url_findings(
        l[k],
        absolute[k],
        loc_flag_at(flags, k),
        sitemap_url,
        base,
        keys[k]
      )
    )
  }
  out
}

validate_loc_urls <- function(
  rows,
  sitemap_url,
  base,
  ruleset = NULL,
  scope = NULL
) {
  loc <- rows$loc
  keep <- !is.na(loc) & nzchar(loc)
  idx <- which(keep)
  if (length(idx) == 0L) {
    return(empty_protocol_findings())
  }

  kind <- loc_absoluteness(loc[idx])
  bad <- idx[kind != "http(s)"]
  out <- loc_not_absolute_findings(loc, bad, base)

  absolute <- idx[kind == "http(s)"]
  if (length(absolute) == 0L) {
    # Unreachable empty-guard: with no absolute URL left, every kept loc was
    # non-absolute and already emitted a finding above, so `out` is non-empty.
    if (length(out) == 0L) {
      return(empty_protocol_findings()) # nocov
    }
    return(do.call(rbind, out))
  }

  parsed <- parse_url_adapter(loc[absolute], compare_passwords = TRUE)
  keys <- build_loc_key(parsed)

  flags <- loc_rule_flags(loc, absolute, parsed, sitemap_url, ruleset, scope)
  out <- c(
    out,
    loc_rule_findings(loc, absolute, flags, sitemap_url, base, keys)
  )
  out <- c(out, loc_duplicate_findings(parsed, absolute, loc, base, keys))

  if (length(out) == 0L) {
    return(empty_protocol_findings())
  }
  do.call(rbind, out)
}
