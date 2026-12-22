# The hreflang policy (D.3) is sitemap-specific, NOT generic
# BCP-47/`xs:language` (PRD §17; sitemap-spec.md §5.4): it accepts only `lang`,
# `lang-REGION`, `lang-Script`, `lang-Script-REGION`, and `x-default`, where
# `lang` is ISO 639-1 (2 alpha), `REGION` ISO 3166-1 alpha-2 (2 alpha), and
# `Script` ISO 15924 (4 alpha). No IANA registry snapshot is shipped, so the
# subtags are matched by alpha-length and position, not against a code list;
# casing (lang lowercase, Script Title-case, REGION UPPERCASE, `x-default`
# exactly lowercase) is checked for reporting but the ORIGINAL value is always
# preserved in evidence. The schema layer (XSD) owns structural failures of an
# `xhtml:link` under the generic `SCHEMA_INVALID` code; the eight `HREFLANG_*`
# codes here are purely semantic.

# A 2-/4-alpha subtag test (case-insensitive); the building block of the family
# structure check below.
hreflang_is_alpha2 <- function(s) grepl("^[A-Za-z]{2}$", s)
hreflang_is_alpha4 <- function(s) grepl("^[A-Za-z]{4}$", s)

# Assign a role (`"lang"`, `"region"`, `"script"`) to each hyphen-separated
# subtag by position and alpha-length, or return `NULL` when the structure fits
# no accepted family. With no IANA snapshot the subtags are matched by shape
# only; the one place casing carries meaning structurally is a standalone
# all-UPPERCASE 2-letter token, which reads as a region used alone (e.g. `US`)
# and is therefore rejected here as a non-family token (the caller maps `NULL`
# to `HREFLANG_FORMAT_INVALID`).
# Single-subtag family (`lang`): a 2-alpha token, but a standalone all-UPPERCASE
# 2-letter token reads as a region used alone (e.g. `US`) and is rejected.
hreflang_roles_1 <- function(parts) {
  if (!hreflang_is_alpha2(parts[1])) {
    return(NULL)
  }
  if (parts[1] == ascii_upper(parts[1]) && parts[1] != ascii_lower(parts[1])) {
    return(NULL)
  }
  "lang"
}

# Two-subtag families: `lang-REGION` (alpha2-alpha2) or `lang-Script`
# (alpha2-alpha4).
hreflang_roles_2 <- function(parts) {
  if (!hreflang_is_alpha2(parts[1])) {
    return(NULL)
  }
  if (hreflang_is_alpha2(parts[2])) {
    return(c("lang", "region"))
  }
  if (hreflang_is_alpha4(parts[2])) {
    return(c("lang", "script"))
  }
  NULL
}

# Assign a role (`"lang"`, `"region"`, `"script"`) to each hyphen-separated
# subtag by position and alpha-length, or return `NULL` when the structure fits
# no accepted family. With no IANA snapshot the subtags are matched by shape
# only (see the per-arity helpers; the caller maps `NULL` to
# `HREFLANG_FORMAT_INVALID`).
hreflang_roles <- function(parts) {
  n <- length(parts)
  if (n == 1L) {
    return(hreflang_roles_1(parts))
  }
  if (n == 2L) {
    return(hreflang_roles_2(parts))
  }
  is_lsr <- n == 3L &&
    hreflang_is_alpha2(parts[1]) &&
    hreflang_is_alpha4(parts[2]) &&
    hreflang_is_alpha2(parts[3])
  if (is_lsr) {
    return(c("lang", "script", "region"))
  }
  NULL
}

# TRUE when every subtag matches the convention for its role: lang lowercase,
# region UPPERCASE, script Title-case.
hreflang_case_ok <- function(parts, roles) {
  for (i in seq_along(parts)) {
    p <- parts[i]
    ok <- switch(
      roles[i],
      lang = identical(p, ascii_lower(p)),
      region = identical(p, ascii_upper(p)),
      script = identical(
        p,
        paste0(
          ascii_upper(substr(p, 1L, 1L)),
          ascii_lower(substr(p, 2L, nchar(p)))
        )
      )
    )
    if (!ok) {
      return(FALSE)
    }
  }
  TRUE
}

# Classify one ORIGINAL `hreflang` value into a single primary code (precedence
# matters; the first applicable wins): `"valid"`, `"valid-xdefault"`,
# `"HREFLANG_XDEFAULT_INVALID"`, `"HREFLANG_FORMAT_INVALID"`,
# `"HREFLANG_SEPARATOR_INVALID"`, or `"HREFLANG_NONSTANDARD_CASE"`. An
# `x-default`-like value (case-folded, `_` to `-`) must be EXACTLY `x-default`
# to be clean; any near miss is `XDEFAULT_INVALID`. Otherwise: empty or
# whitespace-padded gives `FORMAT_INVALID`; `_`, `--`, an edge `-`, or internal
# whitespace gives `SEPARATOR_INVALID`; a structure outside the accepted
# families gives `FORMAT_INVALID`; a well-structured token with off-convention
# casing gives `NONSTANDARD_CASE`.
# `x-default`-like (case-folded, `_`->`-`): EXACTLY `x-default` is clean, any
# near miss is invalid. Returns the code, or `NULL` when not `x-default`-like.
hreflang_xdefault_code <- function(raw, trimmed) {
  if (
    !identical(ascii_lower(gsub("_", "-", trimmed, fixed = TRUE)), "x-default")
  ) {
    return(NULL)
  }
  if (identical(raw, "x-default")) {
    "valid-xdefault"
  } else {
    "HREFLANG_XDEFAULT_INVALID"
  }
}

# TRUE when the token uses a disallowed separator: `_`, `--`, an edge `-`, or
# internal whitespace.
hreflang_has_bad_separator <- function(trimmed) {
  grepl("_", trimmed, fixed = TRUE) ||
    grepl("--", trimmed, fixed = TRUE) ||
    grepl("(^-)|(-$)|[[:space:]]", trimmed)
}

classify_hreflang_token <- function(raw) {
  raw <- as.character(raw)
  trimmed <- trimws(raw)
  xdefault <- hreflang_xdefault_code(raw, trimmed)
  if (!is.null(xdefault)) {
    return(xdefault)
  }
  if (!nzchar(trimmed) || !identical(raw, trimmed)) {
    return("HREFLANG_FORMAT_INVALID")
  }
  if (hreflang_has_bad_separator(trimmed)) {
    return("HREFLANG_SEPARATOR_INVALID")
  }
  parts <- strsplit(trimmed, "-", fixed = TRUE)[[1]]
  roles <- hreflang_roles(parts)
  if (is.null(roles)) {
    return("HREFLANG_FORMAT_INVALID")
  }
  if (!hreflang_case_ok(parts, roles)) {
    return("HREFLANG_NONSTANDARD_CASE")
  }
  "valid"
}

# One per-`<xhtml:link>` hreflang finding (`subject_type = "entry"`, ref
# `…#entry:i:link:m`). `i` is the 1-based row/entry index, `m` the 1-based link
# index within that entry.
protocol_hreflang_finding <- function(
  code,
  severity,
  base,
  i,
  m,
  excerpt,
  message,
  is_strict_only = FALSE
) {
  protocol_findings(
    code = code,
    severity = severity,
    subject_type = "entry",
    subject_ref = protocol_ref_fragment(
      base,
      sprintf("#entry:%d:link:%d", i, m)
    ),
    message = message,
    evidence = list(finding_evidence(excerpt = excerpt)),
    is_strict_only = is_strict_only
  )
}

# One entry-level hreflang finding (ref `…#entry:i`), for set-level rules
# such as the missing `x-default`.
protocol_hreflang_set_finding <- function(code, severity, base, i, message) {
  protocol_findings(
    code = code,
    severity = severity,
    subject_type = "entry",
    subject_ref = protocol_ref_fragment(base, sprintf("#entry:%d", i)),
    message = message,
    evidence = list(finding_evidence()),
    is_strict_only = FALSE
  )
}

# Severity for the per-token classifier codes: structural/format failures are
# errors; a casing deviation is only `info`. BCP 47 (RFC 5646 §2.1.1) treats
# language tags as case-insensitive, so an off-case tag (`en-us`) is a fully
# valid, engine-honored tag — a deviation from the RECOMMENDED canonical form,
# not a conformance problem. Aligns with sitemap-validator (SITE reconcile #3).
hreflang_token_severity <- function(code) {
  if (identical(code, "HREFLANG_NONSTANDARD_CASE")) "info" else "error"
}

# Build the LINK_ATTR_INVALID message from the specific attribute problems.
hreflang_attr_message <- function(rel, hreflang_missing, href_missing) {
  reasons <- character(0)
  if (is.null(rel)) {
    reasons <- c(reasons, "rel is absent")
  } else if (!identical(as.character(rel), "alternate")) {
    reasons <- c(reasons, sprintf("rel='%s' is not 'alternate'", rel))
  }
  if (hreflang_missing) {
    reasons <- c(reasons, "hreflang is absent")
  }
  if (href_missing) {
    reasons <- c(reasons, "href is absent or empty")
  }
  sprintf(
    "<xhtml:link> has invalid required attributes: %s.",
    paste(reasons, collapse = "; ")
  )
}

# Hreflang token policy over the `alternates` list-column. Each row's entry is
# `NULL` (no alternates) or a list of `xml2::as_list()`-converted `<xhtml:link>`
# elements. Per-link checks (attributes, token format/separator/case, relative
# href) and per-`<url>` set checks (duplicate token, duplicate / missing
# `x-default`) are emitted as protocol findings. Returns a (possibly empty)
# protocol-findings tibble.
# Classify one link's `hreflang` value: its normalized token (`NA` when the
# value is an `x-default`), the two `x-default` flags, and any per-token finding
# (`NULL` when the token is clean). Pure; the caller folds the result into its
# per-`<url>` state.
hreflang_token_outcome <- function(hl, base, i, m) {
  raw <- as.character(hl)
  code <- classify_hreflang_token(raw)
  is_xd <- identical(
    ascii_lower(gsub("_", "-", trimws(raw), fixed = TRUE)),
    "x-default"
  )
  finding <- NULL
  if (!code %in% c("valid", "valid-xdefault")) {
    finding <- protocol_hreflang_finding(
      code,
      hreflang_token_severity(code),
      base,
      i,
      m,
      raw,
      hreflang_token_message(code, raw)
    )
  }
  # A blank/whitespace-only token normalizes to "" and is already reported as
  # HREFLANG_FORMAT_INVALID above; exclude it from duplicate detection.
  token_norm <- ascii_lower(trimws(raw))
  list(
    norm = if (is_xd || !nzchar(token_norm)) NA_character_ else token_norm,
    is_xdefault = is_xd,
    xdefault_clean = is_xd && identical(code, "valid-xdefault"),
    finding = finding
  )
}

# The required-attribute check for one `<xhtml:link>`: `rel="alternate"`, a
# present `hreflang`, and a non-empty `href`. Returns a 0-/1-element list.
hreflang_attr_finding <- function(rel, hl, hf, base, i, m) {
  hreflang_missing <- is.null(hl)
  href_missing <- is.null(hf) || !nzchar(trimws(as.character(hf)))
  rel_bad <- is.null(rel) || !identical(as.character(rel), "alternate")
  if (!(rel_bad || hreflang_missing || href_missing)) {
    return(list())
  }
  list(protocol_hreflang_finding(
    "HREFLANG_LINK_ATTR_INVALID",
    "error",
    base,
    i,
    m,
    if (hreflang_missing) NA_character_ else as.character(hl),
    hreflang_attr_message(rel, hreflang_missing, href_missing)
  ))
}

# The relative-href check for one `<xhtml:link>`. Returns a 0-/1-element list.
hreflang_href_finding <- function(hf, base, i, m) {
  href_missing <- is.null(hf) || !nzchar(trimws(as.character(hf)))
  if (href_missing || loc_absoluteness(as.character(hf)) != "relative") {
    return(list())
  }
  list(protocol_hreflang_finding(
    "HREFLANG_HREF_RELATIVE",
    "warning",
    base,
    i,
    m,
    as.character(hf),
    sprintf(
      "hreflang href '%s' is relative; an absolute URL is required.",
      hf
    ),
    is_strict_only = TRUE
  ))
}

# Per-`<xhtml:link>` checks for one `<url>`'s alternates (attributes, token
# format/separator/case, relative href). Returns the per-link findings plus the
# set-level state the caller's set checks consume.
hreflang_link_findings <- function(alts, base, i) {
  nlink <- length(alts)
  token_norm <- rep(NA_character_, nlink)
  is_xdefault <- rep(FALSE, nlink)
  xdefault_clean <- rep(FALSE, nlink)
  any_hreflang <- FALSE
  out <- list()

  for (m in seq_len(nlink)) {
    a <- hreflang_link_attrs(alts[[m]])
    out <- c(out, hreflang_attr_finding(a$rel, a$hreflang, a$href, base, i, m))

    if (!is.null(a$hreflang)) {
      any_hreflang <- TRUE
      o <- hreflang_token_outcome(a$hreflang, base, i, m)
      token_norm[m] <- o$norm
      is_xdefault[m] <- o$is_xdefault
      xdefault_clean[m] <- o$xdefault_clean
      if (!is.null(o$finding)) {
        out[[length(out) + 1L]] <- o$finding
      }
    }

    out <- c(out, hreflang_href_finding(a$href, base, i, m))
  }

  list(
    findings = out,
    token_norm = token_norm,
    is_xdefault = is_xdefault,
    xdefault_clean = xdefault_clean,
    any_hreflang = any_hreflang
  )
}

# Duplicate non-`x-default` tokens within one `<url>`: each repeat past the
# first occurrence is flagged against its own link, naming the first.
hreflang_dup_token_findings <- function(token_norm, base, i) {
  out <- list()
  # Even an invalid token can repeat and exceed R's 10,000-byte name limit.
  first <- first_occurrence(token_norm, eligible = TRUE)
  for (m in which(first < seq_along(token_norm))) {
    key <- token_norm[m]
    out[[length(out) + 1L]] <- protocol_hreflang_finding(
      "HREFLANG_DUPLICATE",
      "warning",
      base,
      i,
      m,
      key,
      sprintf(
        "hreflang '%s' duplicates link %d in this <url>.",
        key,
        first[m]
      )
    )
  }
  out
}

# More than one clean `x-default` in one `<url>` is a duplicate (malformed ones
# are already reported as XDEFAULT_INVALID by the per-token classifier).
hreflang_xdefault_dup_findings <- function(xdefault_clean, base, i) {
  out <- list()
  for (m in which(xdefault_clean)[-1]) {
    out[[length(out) + 1L]] <- protocol_hreflang_finding(
      "HREFLANG_XDEFAULT_INVALID",
      "error",
      base,
      i,
      m,
      "x-default",
      "x-default appears more than once in this <url>; only one is permitted."
    )
  }
  out
}

# `x-default` is recommended whenever any alternate is annotated; "absent" means
# no `x-default`-like value at all (a malformed attempt is reported, not treated
# as missing).
hreflang_no_xdefault_findings <- function(
  any_hreflang,
  is_xdefault,
  base,
  i
) {
  if (!(any_hreflang && !any(is_xdefault))) {
    return(list())
  }
  list(protocol_hreflang_set_finding(
    "HREFLANG_XDEFAULT_MISSING",
    "info",
    base,
    i,
    paste0(
      "No x-default hreflang annotation; one is recommended when ",
      "alternate-language links are present."
    )
  ))
}

validate_hreflang <- function(rows, base) {
  alternates <- rows$alternates
  out <- list()

  for (i in seq_len(nrow(rows))) {
    alts <- alternates[[i]]
    if (is.null(alts) || length(alts) == 0L) {
      next
    }

    links <- hreflang_link_findings(alts, base, i)
    out <- c(
      out,
      links$findings,
      hreflang_dup_token_findings(links$token_norm, base, i),
      hreflang_xdefault_dup_findings(links$xdefault_clean, base, i),
      hreflang_no_xdefault_findings(
        links$any_hreflang,
        links$is_xdefault,
        base,
        i
      )
    )
  }

  if (length(out) == 0L) {
    return(empty_protocol_findings())
  }
  do.call(rbind, out)
}

# The human-readable message for one per-token classifier code.
hreflang_token_message <- function(code, raw) {
  switch(
    code,
    HREFLANG_FORMAT_INVALID = sprintf(
      paste0(
        "hreflang '%s' is not an accepted language token (lang, lang-REGION, ",
        "lang-Script, lang-Script-REGION, or x-default)."
      ),
      raw
    ),
    HREFLANG_SEPARATOR_INVALID = sprintf(
      paste0(
        "hreflang '%s' has an invalid separator or structure; subtags must be ",
        "hyphen-separated (e.g. en-US, not en_US)."
      ),
      raw
    ),
    HREFLANG_NONSTANDARD_CASE = sprintf(
      paste0(
        "hreflang '%s' deviates from the conventional casing (lang lowercase, ",
        "Script Title-case, REGION UPPERCASE)."
      ),
      raw
    ),
    HREFLANG_XDEFAULT_INVALID = sprintf(
      "hreflang '%s' is a malformed x-default; it must be exactly 'x-default'.",
      raw
    )
  )
}
