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
loc_not_absolute_findings <- function(loc, bad, base, text = FALSE) {
  loc_findings(text)(
    "PROTOCOL_URL_NOT_ABSOLUTE",
    "error",
    base,
    bad,
    loc[bad],
    sprintf("<loc> '%s' is not an absolute http/https URL.", loc[bad])
  )
}

# The code, severity and message of each URL-structure rule, in report order,
# under the name of its flag in `loc_rule_flags()`. A bad port and a missing
# host leave no other flag set. `message` is called once per rule, with the
# vectors of the entries it hit: the raw loc, its RFC-3986 URI form (the
# resolved URL crawlers fetch), and `scope`, how they differ from the sitemap
# (loc_scope_differs()). `hint` is called with `scope`.
loc_url_rules <- function() {
  list(
    bad_port = loc_url_rule(
      "PROTOCOL_URL_BAD_PORT",
      "error",
      function(l, ...) sprintf("<loc> '%s' has an invalid port.", l)
    ),
    no_host = loc_url_rule(
      "PROTOCOL_URL_NO_HOST",
      "error",
      function(l, ...) {
        sprintf(
          ifelse(
            loc_names_host(l),
            "<loc> '%s' has a host that is not valid.",
            "<loc> '%s' has no host."
          ),
          l
        )
      }
    ),
    too_long = loc_url_rule(
      "PROTOCOL_URL_TOO_LONG",
      "warning",
      function(l, ...) {
        sprintf(
          "<loc> is %d characters; sitemap URLs must be under 2048.",
          nchar(l)
        )
      }
    ),
    decoded_too_long = loc_url_rule(
      "PROTOCOL_URL_DECODED_TOO_LONG",
      "error",
      function(l, ...) {
        sprintf(
          paste0(
            "<loc> decodes to %d characters; Yandex rejects a decoded URL ",
            "longer than 1024."
          ),
          loc_decoded_length(l)
        )
      }
    ),
    invalid_escape = loc_url_rule(
      "PROTOCOL_URL_INVALID_ESCAPE",
      "error",
      function(l, ...) {
        sprintf("<loc> '%s' contains an invalid percent-escape.", l)
      }
    ),
    not_escaped_warn = loc_url_rule(
      "PROTOCOL_URL_NOT_ESCAPED",
      "warning",
      function(l, ...) {
        sprintf(
          paste0(
            "<loc> '%s' contains a character illegal unescaped in both a URI ",
            "and an IRI; sitemap URLs must be RFC-3986 percent-escaped."
          ),
          l
        )
      }
    ),
    not_escaped_info = loc_url_rule(
      "PROTOCOL_URL_NOT_ESCAPED",
      "info",
      function(l, canonical, ...) {
        sprintf(
          paste0(
            "<loc> '%s' is a valid IRI written unescaped; crawlers fetch its ",
            "percent-encoded URI form: '%s'."
          ),
          l,
          canonical
        )
      }
    ),
    fragment = loc_url_rule(
      "PROTOCOL_URL_FRAGMENT",
      "info",
      function(l, ...) {
        sprintf("<loc> '%s' contains a fragment, which crawlers ignore.", l)
      }
    ),
    userinfo = loc_url_rule(
      "PROTOCOL_URL_USERINFO",
      "info",
      function(l, ...) {
        sprintf("<loc> '%s' contains userinfo, which crawlers ignore.", l)
      }
    ),
    out_of_scope = loc_url_rule(
      "PROTOCOL_URL_OUT_OF_SCOPE",
      "warning",
      function(l, scope, ...) {
        sprintf(
          "<loc> '%s' is outside the scope of the sitemap %s: %s.",
          l,
          scope$sitemap_url,
          loc_scope_reason(scope)
        )
      },
      hint = loc_scope_hint
    )
  )
}

loc_url_rule <- function(code, severity, message, hint = NULL) {
  list(code = code, severity = severity, message = message, hint = hint)
}

# TRUE where a URL that parsed with no host names one that is not valid, such as
# `https://exa mple.test/`: something is left of the authority, as
# loc_bad_port() takes it, without the userinfo and the port. The possessive
# `?+` keeps the name of a user from passing for a host.
loc_names_host <- function(l) {
  grepl(
    "^[^:]*:[/\\\\]*(?:[^/\\\\?#]*@)?+[^/\\\\?#@:]",
    l,
    perl = TRUE,
    useBytes = TRUE
  )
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
# two confidence tiers (ADR-005 decision 1; both `info`). A repeat whose RAW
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
loc_duplicate_findings <- function(
  parsed,
  absolute,
  loc,
  base,
  keys,
  text = FALSE
) {
  has_host <- !is.na(parsed$host) & nzchar(as.character(parsed$host))
  if (!any(has_host)) {
    return(empty_findings())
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
  k <- which(raw_repeat | canon_repeat)
  same <- raw_repeat[k]
  unit <- if (text) "line" else "entry"
  loc_findings(text)(
    ifelse(same, "PROTOCOL_DUPLICATE_LOC", "PROTOCOL_URL_EQUIVALENT"),
    "info",
    base,
    absolute[k],
    raw[k],
    ifelse(
      same,
      sprintf(
        "<loc> is byte-identical to %s %d.",
        unit,
        absolute[first_raw[k]]
      ),
      sprintf(
        "<loc> likely resolves to the same URL as %s %d: '%s'.",
        unit,
        absolute[first_canon[k]],
        keys[k]
      )
    )
  )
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

# Which rules each URL breaks: a value per URL, or for a rule that depends on
# the ruleset a matrix with a column for each of `rulesets`.
loc_rule_flags <- function(
  loc,
  absolute,
  parsed,
  sitemap_url,
  rulesets = ruleset_specs(),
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
  under_each <- function(flag) {
    do.call(
      cbind,
      each_ruleset(rulesets, function(ruleset, name) {
        flag(ruleset)
      })
    )
  }
  if (!is.null(scope)) {
    scope$eligible <- any(applies & !bad_port)
    scope$origin <- !is.na(self$authority)
  }
  note_evidence(scope, url_evidence(TRUE, TRUE, any(applies)))

  list(
    bad_port = bad_port,
    no_host = no_host & !bad_port,
    too_long = applies & nchar(l) >= 2048L,
    decoded_too_long = applies &
      under_each(function(ruleset) loc_decoded_over_limit(l, ruleset)),
    invalid_escape = applies & has_invalid_escape(l),
    not_escaped_warn = not_escaped_warn,
    not_escaped_info = applies & !not_escaped_warn & has_non_ascii(l),
    fragment = applies & grepl("#", l, fixed = TRUE),
    userinfo = applies & (!is.na(user) & nzchar(user) | parsed$has_password),
    out_of_scope = under_each(function(ruleset) {
      loc_out_of_scope(parsed, path, applies, self, ruleset)
    })
  )
}

# One table per rule that hit an entry, joined in entry order.
loc_rule_findings <- function(
  loc,
  absolute,
  parsed,
  flags,
  sitemap_url,
  base,
  keys,
  text = FALSE
) {
  l <- loc[absolute]
  rules <- loc_url_rules()
  hits <- lapply(flags[names(rules)], function(flag) {
    which(rowSums(as.matrix(flag), na.rm = TRUE) > 0)
  })
  hits <- hits[lengths(hits) > 0L]
  parts <- lapply(names(hits), function(name) {
    k <- hits[[name]]
    rule <- rules[[name]]
    scope <- if (identical(name, "out_of_scope")) {
      loc_scope_differs(parsed[k, , drop = FALSE], sitemap_url)
    }
    found <- loc_findings(text)(
      rule$code,
      rule$severity,
      base,
      absolute[k],
      l[k],
      rule$message(l[k], canonical = keys[k], scope = scope)
    )
    if (!is.null(rule$hint)) {
      found$remediation_hint <- rule$hint(scope)
    }
    found$rulesets <- flag_marks(flags[[name]], k)
    findings_at(k, found)
  })
  bind_findings_at(parts)
}

# What makes a finding on the URL at a position: that of an entry, or with
# `text` that of a line of a text sitemap.
loc_findings <- function(text) {
  if (text) text_loc_findings else entry_findings
}

# With `text`, `rows` are the lines of a text sitemap.
validate_loc_urls <- function(
  rows,
  sitemap_url,
  base,
  rulesets = ruleset_specs(),
  scope = NULL,
  text = FALSE
) {
  loc <- rows$loc
  keep <- !is.na(loc) & nzchar(loc)
  idx <- which(keep)
  if (length(idx) == 0L) {
    note_evidence(scope, url_evidence(FALSE, FALSE, FALSE))
    return(empty_findings())
  }

  kind <- loc_absoluteness(loc[idx])
  bad <- idx[kind != "http(s)"]
  out <- loc_not_absolute_findings(loc, bad, base, text)

  absolute <- idx[kind == "http(s)"]
  if (length(absolute) == 0L) {
    note_evidence(scope, url_evidence(TRUE, FALSE, FALSE))
    return(out)
  }

  parsed <- parse_url_adapter(loc[absolute], compare_passwords = TRUE)
  keys <- build_loc_key(parsed)

  flags <- loc_rule_flags(loc, absolute, parsed, sitemap_url, rulesets, scope)
  bind_findings(list(
    out,
    loc_rule_findings(
      loc,
      absolute,
      parsed,
      flags,
      sitemap_url,
      base,
      keys,
      text
    ),
    loc_duplicate_findings(parsed, absolute, loc, base, keys, text)
  ))
}
