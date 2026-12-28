# The hreflang policy (D.3) is sitemap-specific, NOT generic
# BCP-47/`xs:language` (PRD §17; sitemap-spec.md §5.4): it accepts only `lang`,
# `lang-REGION`, `lang-Script`, `lang-Script-REGION`, and `x-default`, where
# `lang` is ISO 639-1 (2 alpha), `REGION` ISO 3166-1 alpha-2 (2 alpha), and
# `Script` ISO 15924 (4 alpha). No IANA registry snapshot is shipped, so the
# subtags are matched by alpha-length and position, not against a code list. The
# three regions Google names as no countries are the exception (#153). Case
# never makes a value invalid, since "the hreflang value is case-insensitive"
# (Google); casing (lang lowercase, Script Title-case, REGION UPPERCASE,
# `x-default` lowercase) is checked for reporting and the ORIGINAL value is
# always preserved in evidence. The schema layer (XSD) owns structural failures
# of an `xhtml:link` under the generic `SCHEMA_INVALID` code; the eight
# `HREFLANG_*` codes here are purely semantic.

# A 2-/4-alpha subtag test (case-insensitive); the building block of the family
# structure check below.
hreflang_is_alpha2 <- function(s) grepl("^[A-Za-z]{2}$", s)
hreflang_is_alpha4 <- function(s) grepl("^[A-Za-z]{4}$", s)

# Single-subtag family (`lang`): a 2-alpha token, whatever its case. `US` alone
# is read as a language too, as Google does: hreflang_token_message() says so.
hreflang_roles_1 <- function(parts) {
  if (hreflang_is_alpha2(parts[1])) "lang"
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

# `x-default`-like (case-folded, `_`->`-`): `x-default` is clean, in capitals it
# has the wrong case only, and any other near miss is invalid. Returns the code,
# or `NULL` when not `x-default`-like.
hreflang_xdefault_code <- function(raw, trimmed) {
  if (
    !identical(ascii_lower(gsub("_", "-", trimmed, fixed = TRUE)), "x-default")
  ) {
    return(NULL)
  }
  if (identical(raw, "x-default")) {
    "valid-xdefault"
  } else if (hreflang_is_xdefault(raw)) {
    "HREFLANG_NONSTANDARD_CASE"
  } else {
    "HREFLANG_XDEFAULT_INVALID"
  }
}

hreflang_is_xdefault <- function(raw) ascii_lower(raw) == "x-default"

# TRUE when the token uses a disallowed separator: `_`, `--`, an edge `-`, or
# internal whitespace.
hreflang_has_bad_separator <- function(trimmed) {
  grepl("_", trimmed, fixed = TRUE) ||
    grepl("--", trimmed, fixed = TRUE) ||
    grepl("(^-)|(-$)|[[:space:]]", trimmed)
}

# Regions that are no countries: ISO 3166-1 only reserves these codes, and
# "using EU, UN, or UK in hreflang annotations doesn't have an effect on Google
# Search": it "ignores that part of the annotation".
# https://developers.google.com/search/docs/specialty/international/localized-versions # nolint: line_length_linter.
hreflang_reserved_regions <- c("EU", "UN", "UK")

# Classify one ORIGINAL `hreflang` value into a single primary code (precedence
# matters; the first applicable wins): `"valid"`, `"valid-xdefault"`,
# `"reserved-region"` or a finding code. After the `x-default`-like ones: empty
# or whitespace-padded gives `FORMAT_INVALID`; `_`, `--`, an edge `-`, or
# internal whitespace gives `SEPARATOR_INVALID`; a structure outside the
# accepted families gives `FORMAT_INVALID`; a well-structured token with
# off-convention casing gives `NONSTANDARD_CASE`.
classify_hreflang_token <- function(raw) {
  raw <- as.character(raw)
  trimmed <- trim_space(raw)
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
  region <- ascii_upper(parts[roles == "region"])
  if (any(region %in% hreflang_reserved_regions)) {
    return("reserved-region")
  }
  if (!hreflang_case_ok(parts, roles)) {
    return("HREFLANG_NONSTANDARD_CASE")
  }
  "valid"
}

# Hreflang findings on single links, one per element of `i` (ref
# `…#entry:i:link:m`). `i` is the 1-based row/entry index, `m` the 1-based link
# index within that entry.
hreflang_link_findings <- function(
  code,
  severity,
  base,
  i,
  m,
  excerpt,
  message,
  is_strict_only = FALSE
) {
  if (length(i) == 0L) {
    return(empty_findings())
  }
  build_findings(
    layer = "protocol",
    code = code,
    severity = severity,
    subject_type = "entry",
    subject_ref = protocol_ref_fragment(
      base,
      sprintf("#entry:%d:link:%d", i, m)
    ),
    message = message,
    excerpt = excerpt,
    is_strict_only = is_strict_only
  )
}

# Severity for the per-token classifier codes: structural/format failures are
# errors; a casing deviation is only `info`. BCP 47 (RFC 5646 §2.1.1) treats
# language tags as case-insensitive, so an off-case tag (`en-us`) is a fully
# valid, engine-honored tag — a deviation from the RECOMMENDED canonical form,
# not a conformance problem. Aligns with sitemap-validator (SITE reconcile #3).
# With a reserved region the link still counts for its language, so only a hint
# is lost.
hreflang_token_severity <- function(kind) {
  out <- rep("error", length(kind))
  out[kind == "HREFLANG_NONSTANDARD_CASE"] <- "info"
  out[kind == "reserved-region"] <- "warning"
  out
}

# The required-attribute check: `rel="alternate"`, a present `hreflang`, and a
# non-empty `href` with http(s) and a host: "Alternate URLs must be
# fully-qualified, including the transport method (http/https)" (Google). A
# relative one has a code of its own. The message names each attribute problem
# of its link.
hreflang_attr_findings <- function(links, base) {
  rel_absent <- is.na(links$rel)
  rel_wrong <- !rel_absent & links$rel != "alternate"
  no_hreflang <- is.na(links$hreflang)
  no_href <- !hreflang_has_href(links$href)
  bad_href <- !no_href & hreflang_href_unusable(links$href)
  k <- which(rel_absent | rel_wrong | no_hreflang | no_href | bad_href)
  reasons <- paste0(
    ifelse(rel_absent[k], "; rel is absent", ""),
    ifelse(
      rel_wrong[k],
      sprintf("; rel='%s' is not 'alternate'", shown_value(links$rel[k])),
      ""
    ),
    ifelse(no_hreflang[k], "; hreflang is absent", ""),
    ifelse(no_href[k], "; href is absent or empty", ""),
    ifelse(
      bad_href[k],
      sprintf(
        "; href='%s' is not an http/https URL with a valid host",
        shown_value(links$href[k])
      ),
      ""
    )
  )
  findings_at(
    k,
    hreflang_link_findings(
      "HREFLANG_LINK_ATTR_INVALID",
      "error",
      base,
      links$entry[k],
      links$link[k],
      links$hreflang[k],
      sprintf(
        "<xhtml:link> has invalid required attributes: %s.",
        substring(reasons, 3L)
      )
    )
  )
}

hreflang_has_href <- function(href) {
  !is.na(href) & nzchar(trim_space(href))
}

# Whether an address has another scheme than http(s), or no valid host. The same
# few addresses are on every page of a set, so each distinct one is read once.
hreflang_href_unusable <- function(href) {
  urls <- unique(href)
  url <- trim_space(urls)
  absolute <- which(loc_absoluteness(url) != "relative")
  bad <- logical(length(urls))
  bad[absolute] <- nzchar(address_fault(url[absolute]))
  bad[match(href, urls)]
}

# The relative-href check.
hreflang_href_findings <- function(links, base) {
  k <- which(hreflang_has_href(links$href))
  k <- k[loc_absoluteness(links$href[k]) == "relative"]
  findings_at(
    k,
    hreflang_link_findings(
      "HREFLANG_HREF_RELATIVE",
      "warning",
      base,
      links$entry[k],
      links$link[k],
      links$href[k],
      sprintf(
        "hreflang href '%s' is relative; an absolute URL is required.",
        shown_value(links$href[k])
      ),
      is_strict_only = TRUE
    )
  )
}

# Classify the links' `hreflang` values, each distinct value once: a sitemap
# repeats a few tokens on every entry. Per link: the classifier `code` (NA
# without the attribute), whether the value is `x-default` in any case
# (`is_xdefault`) or a near miss of it (`like_xdefault`), and `norm`, the token
# that duplicate detection compares. `norm` is NA for an `x-default` and for a
# blank token, which HREFLANG_FORMAT_INVALID already reports.
hreflang_classify_tokens <- function(raw) {
  tokens <- unique(raw[!is.na(raw)])
  code <- vapply(tokens, classify_hreflang_token, character(1L))
  at <- match(raw, tokens)
  norm <- ascii_lower(trim_space(tokens))
  like_xdefault <- gsub("_", "-", norm, fixed = TRUE) == "x-default"
  norm[like_xdefault | !nzchar(norm)] <- NA_character_
  list(
    code = unname(code)[at],
    norm = norm[at],
    is_xdefault = !is.na(at) & hreflang_is_xdefault(tokens)[at],
    like_xdefault = !is.na(at) & like_xdefault[at]
  )
}

hreflang_token_findings <- function(links, tokens, base) {
  k <- which(!tokens$code %in% c(NA, "valid", "valid-xdefault"))
  kind <- tokens$code[k]
  findings_at(
    k,
    hreflang_link_findings(
      ifelse(kind == "reserved-region", "HREFLANG_FORMAT_INVALID", kind),
      hreflang_token_severity(kind),
      base,
      links$entry[k],
      links$link[k],
      links$hreflang[k],
      hreflang_token_message(kind, links$hreflang[k])
    )
  )
}

# Duplicate non-`x-default` tokens within one `<url>`: each repeat past the
# first occurrence is flagged against its own link, naming the first.
hreflang_duplicate_findings <- function(links, tokens, base) {
  key <- combination_id(links$entry, tokens$norm)
  first <- first_occurrence(key, eligible = !is.na(tokens$norm))
  k <- which(first < seq_along(key))
  findings_at(
    links$entry[k],
    hreflang_link_findings(
      "HREFLANG_DUPLICATE",
      "warning",
      base,
      links$entry[k],
      links$link[k],
      tokens$norm[k],
      sprintf(
        "hreflang '%s' duplicates link %d in this <url>.",
        shown_value(tokens$norm[k]),
        links$link[first[k]]
      )
    )
  )
}

# More than one `x-default` in one `<url>`, in any case, is a duplicate
# (malformed ones are already reported as XDEFAULT_INVALID by the per-token
# classifier).
hreflang_xdefault_dup_findings <- function(links, tokens, base) {
  clean <- which(tokens$is_xdefault)
  k <- clean[duplicated(links$entry[clean])]
  findings_at(
    links$entry[k],
    hreflang_link_findings(
      "HREFLANG_XDEFAULT_INVALID",
      "error",
      base,
      links$entry[k],
      links$link[k],
      "x-default",
      "x-default appears more than once in this <url>; only one is permitted."
    )
  )
}

# `x-default` is recommended whenever any alternate is annotated; "absent" means
# no `x-default`-like value at all (a malformed attempt is reported, not treated
# as missing). An entry-level finding (ref `…#entry:i`). The `unread` entries
# may have one all the same.
hreflang_no_xdefault_findings <- function(links, tokens, base, unread) {
  annotated <- unique(links$entry[!is.na(links$hreflang)])
  i <- setdiff(annotated, c(links$entry[tokens$like_xdefault], unread))
  findings_at(
    i,
    entry_findings(
      "HREFLANG_XDEFAULT_MISSING",
      "info",
      base,
      i,
      NA_character_,
      paste0(
        "No x-default hreflang annotation; one is recommended when ",
        "alternate-language links are present."
      )
    )
  )
}

# Hreflang token policy over the `alternates` list-column. Each row's entry is
# `NULL` (no alternates) or a list of `xml2::as_list()`-converted `<xhtml:link>`
# elements. Per-link checks (attributes, token format/separator/case, relative
# href) and per-`<url>` set checks (duplicate token, duplicate / missing
# `x-default`) are emitted as protocol findings. `unread` are the numbers of the
# rows that may have more links than were read (unread_parts()). Returns a
# (possibly empty) protocol-findings tibble.
validate_hreflang <- function(rows, base, seen = NULL, unread = integer()) {
  links <- hreflang_link_table(rows$alternates)
  note_evidence(seen, hreflang_link_evidence(links))
  if (length(links$entry) == 0L) {
    return(empty_findings())
  }
  tokens <- hreflang_classify_tokens(links$hreflang)
  per_link <- list(
    hreflang_attr_findings(links, base),
    hreflang_token_findings(links, tokens, base),
    hreflang_href_findings(links, base)
  )
  at <- sort(unlist(lapply(per_link, `[[`, "at")))
  bind_findings_at(list(
    findings_at(links$entry[at], bind_findings_at(per_link)),
    hreflang_duplicate_findings(links, tokens, base),
    hreflang_xdefault_dup_findings(links, tokens, base),
    hreflang_no_xdefault_findings(links, tokens, base, unread)
  ))
}

# The human-readable message for each kind of token.
hreflang_token_message <- function(kind, raw) {
  template <- c(
    HREFLANG_FORMAT_INVALID = paste0(
      "hreflang '%s' is not an accepted language token (lang, lang-REGION, ",
      "lang-Script, lang-Script-REGION, or x-default)."
    ),
    HREFLANG_SEPARATOR_INVALID = paste0(
      "hreflang '%s' has an invalid separator or structure; subtags must be ",
      "hyphen-separated (e.g. en-US, not en_US)."
    ),
    HREFLANG_NONSTANDARD_CASE = paste0(
      "hreflang '%s' deviates from the conventional casing (lang lowercase, ",
      "Script Title-case, REGION UPPERCASE, x-default lowercase)."
    ),
    `reserved-region` = paste0(
      "hreflang '%s' has a region that is not a country code in ISO 3166-1, ",
      "so Google ignores that part."
    ),
    HREFLANG_XDEFAULT_INVALID = paste0(
      "hreflang '%s' is a malformed x-default; it must be exactly ",
      "'x-default'."
    )
  )
  out <- unname(sprintf(template[kind], shown_value(raw)))
  # The two mistakes behind these: UK for GB, and a country without a language.
  uk <- kind == "reserved-region" & endsWith(ascii_lower(raw), "-uk")
  out[uk] <- paste(out[uk], "The code of the United Kingdom is GB.")
  lone <- grepl("^[A-Z]{2}$", raw, perl = TRUE)
  out[lone] <- paste(
    out[lone],
    "Two letters alone name a language, never a country."
  )
  out
}
