# Classification-layer diagnostics (D.6; docs/sitemap-spec.md §1, §3;
# docs/findings-contract.md). Internal only.
#
# These finding-producers cover the unsupported-input and encoding-conflict
# diagnostics that are decided from the SOURCE bytes and its classification, not
# from the parsed rows: a document whose root is neither <urlset> nor
# <sitemapindex> (`UNSUPPORTED_ROOT`), an XML document that is not well-formed
# (`UNSUPPORTED_FORMAT`), HTML served where a sitemap was expected
# (`UNSUPPORTED_HTML_MASQUERADE`), a sitemap-index child that points at an
# RSS/Atom feed (`UNSUPPORTED_FEED`, out of scope for v1), and the
# encoding-signal conflicts between the BOM, the XML declaration, and the HTTP
# charset (`ENCODING_CONFLICT`, `ENCODING_BOM_DECLARATION_CONFLICT`).
#
# They are grouped under the classification code-family and so carry
# `layer = "classification"` (findings-contract.md layer vocabulary: byte-level
# format sniffing), NOT `layer = "protocol"`. Like every other producer they
# emit contract-shaped rows only and never assemble: no `mode`, no
# strict-severity adjustment, no dedup/sort. In particular
# `ENCODING_BOM_DECLARATION_CONFLICT` is emitted at its non-strict `info`
# severity with `is_strict_only = FALSE`; Layer F elevates it to `warning` in
# strict mode.
#
# The producers do not re-sniff or re-parse: they read a `source_meta` object
# (see `source_meta()`) that the caller — Layer B classification today, Layer F
# `validate_sitemap()` once it exists — fills from the already-computed
# classification. The encoding fields are filled from the source bytes and the
# HTTP response by R/encoding-facts.R, which `validate_sitemap()` and
# `audit_sitemap()` call once per document source. Until Layer F lands,
# `validate_protocol()` is the interim assembler that surfaces these diagnostics
# alongside its protocol findings (its `source_meta` argument); the cucumber
# feature wiring is deferred to Layer F (SITE-ymzvnlpr) per the slice
# convention.

# Construct the classification-layer findings tibble. Same column contract as
# `protocol_findings()` / `schema_findings()`, but `layer = "classification"`.
classification_findings <- function(
  code = character(0),
  severity = character(0),
  subject_type = character(0),
  subject_ref = character(0),
  message = character(0),
  evidence = list(),
  is_strict_only = logical(0)
) {
  n <- length(code)
  tibble::tibble(
    code = as.character(code),
    severity = as.character(severity),
    layer = rep("classification", n),
    subject_type = as.character(subject_type),
    subject_ref = as.character(subject_ref),
    message = as.character(message),
    evidence = if (length(evidence) > 0L) evidence else vector("list", n),
    is_strict_only = as.logical(is_strict_only)
  )
}

# A zero-row classification-findings tibble (no diagnostic).
empty_classification_findings <- function() {
  classification_findings()
}

#' Bundle a source's classification + encoding signals for Layer D diagnostics
#'
#' The structured input the D.6 classification producers read instead of
#' re-sniffing the bytes. Every field defaults to "no signal", so an all-default
#' call (or a `NULL` `source_meta`) yields no diagnostics. The caller (Layer B
#' classification / Layer F) fills the fields it has determined.
#'
#' @param unsupported_root The root element's local name when it is neither
#'   `urlset` nor `sitemapindex`; `NA` when the root is supported or the source
#'   is not XML. Drives `UNSUPPORTED_ROOT`.
#' @param not_well_formed The XML parser's message when the source is XML that
#'   is not well-formed; `NA` otherwise. Drives `UNSUPPORTED_FORMAT`.
#' @param html_masquerade `TRUE` when the source is HTML served at a URL
#'   expected to serve a sitemap. Drives `UNSUPPORTED_HTML_MASQUERADE`.
#' @param feed_children Character vector of sitemap-index child `<loc>` URLs
#'   that point at an RSS/Atom feed (out of scope for v1). One
#'   `UNSUPPORTED_FEED` is emitted per element, in order.
#' @param bom_encoding,declared_encoding,http_charset The encoding names implied
#'   by the byte-order mark, the XML declaration's `encoding=`, and the HTTP
#'   `Content-Type` charset respectively; `NA` when that signal is absent. Drive
#'   the `ENCODING_*` conflict checks.
#' @param bytes_valid_utf8 `TRUE`/`FALSE` when the source bytes have been tested
#'   for UTF-8 validity, `NA` when they have not. The last tier of the
#'   `ENCODING_NOT_UTF8` cascade, reached only when no encoding signal is
#'   present: bytes that no signal declares are still not UTF-8 if they do not
#'   decode as UTF-8.
#' @return A named list with the fields above.
#' @keywords internal
#' @noRd
source_meta <- function(
  unsupported_root = NA_character_,
  not_well_formed = NA_character_,
  html_masquerade = FALSE,
  feed_children = character(0),
  bom_encoding = NA_character_,
  declared_encoding = NA_character_,
  http_charset = NA_character_,
  bytes_valid_utf8 = NA
) {
  list(
    unsupported_root = as.character(unsupported_root),
    not_well_formed = as.character(not_well_formed),
    html_masquerade = isTRUE(html_masquerade),
    feed_children = as.character(feed_children),
    bom_encoding = as.character(bom_encoding),
    declared_encoding = as.character(declared_encoding),
    http_charset = as.character(http_charset),
    bytes_valid_utf8 = as.logical(bytes_valid_utf8)
  )
}

# Normalize an encoding name for comparison: lower-case and strip every
# non-alphanumeric character, so `UTF-8`, `utf8`, and `utf_8` compare equal and
# `UTF-16BE` stays distinct from `UTF-8`. Absent/empty -> NA.
norm_encoding <- function(x) {
  if (is.null(x) || length(x) == 0L) {
    return(NA_character_)
  }
  x <- trimws(as.character(x[1]))
  if (is.na(x) || !nzchar(x)) {
    return(NA_character_)
  }
  gsub("[^a-z0-9]", "", ascii_lower(x))
}

# One source-level classification finding (`subject_type = "source"`, the
# unfragmented sitemap-URL base).
classification_source_finding <- function(
  code,
  base,
  message,
  excerpt = NA_character_,
  severity = "error",
  is_strict_only = FALSE
) {
  classification_findings(
    code = code,
    severity = severity,
    subject_type = "source",
    subject_ref = if (is.null(base)) NA_character_ else base,
    message = message,
    evidence = list(finding_evidence(excerpt = excerpt)),
    is_strict_only = is_strict_only
  )
}

# One index-child classification finding, scoped to a child `<loc>` via the
# `#index-child:<n>:<url>` subject_ref fragment (findings-contract.md).
#
# `ordinal` is NA here by default and renders as `-`: these findings are derived
# from the traversal problems table (`index_feed_children()`), which records a
# child URL without its position in any particular index -- and the child may
# sit below `base` rather than directly in it. See `index_child_subject_ref()`.
classification_child_finding <- function(
  code,
  base,
  child_url,
  message,
  ordinal = NA_integer_
) {
  classification_findings(
    code = code,
    severity = "error",
    subject_type = "index-child",
    subject_ref = index_child_subject_ref(base, ordinal, child_url),
    message = message,
    evidence = list(finding_evidence(excerpt = child_url)),
    is_strict_only = FALSE
  )
}

classification_root_present <- function(root) {
  length(root) == 1L && !is.na(root) && nzchar(root)
}

classification_html_finding <- function(meta, base) {
  if (!isTRUE(meta$html_masquerade)) {
    return(empty_classification_findings())
  }
  classification_source_finding(
    "UNSUPPORTED_HTML_MASQUERADE",
    base,
    paste0(
      "The document looks like HTML, not a sitemap, at the URL expected to ",
      "serve a sitemap."
    )
  )
}

classification_root_finding <- function(meta, base) {
  root <- meta$unsupported_root
  if (!classification_root_present(root)) {
    return(empty_classification_findings())
  }
  classification_source_finding(
    "UNSUPPORTED_ROOT",
    base,
    sprintf(
      "Root element <%s> is neither <urlset> nor <sitemapindex>.",
      root
    ),
    excerpt = root
  )
}

classification_format_finding <- function(meta, base) {
  detail <- meta$not_well_formed
  if (!classification_root_present(detail)) {
    return(empty_classification_findings())
  }
  classification_source_finding(
    "UNSUPPORTED_FORMAT",
    base,
    sprintf(
      "The document could not be parsed as XML: %s",
      detail
    ),
    excerpt = detail
  )
}

# Run a parts producer for an XML-family source (urlset, index or feed) and turn
# a not-well-formed document into an `UNSUPPORTED_FORMAT` part (SITE-ogrmneaq).
# The fetch succeeded, so it must not reach the per-source failure handler that
# reports `FETCH_FAILED`, and the scalar call must not abort on it.
xml_parts_or_format_finding <- function(expr, base) {
  tryCatch(
    expr,
    sitemapr_xml_parse_error = function(cnd) {
      list(validate_classification(
        source_meta(not_well_formed = xml_parse_detail(cnd)),
        base
      ))
    }
  )
}

# Refuse content whose sniffed format is not one a sitemap can have, with the
# XML parser's reason where it has one. It always aborts: `read_sitemap()`
# refuses such content by its format, so a body libxml2 happens to accept is not
# read by validation either (#64).
refuse_format <- function(bytes, fmt) {
  read_sitemap_xml(bytes)
  rlang::abort(
    sprintf("Unsupported sitemap content (sniffed format: %s).", fmt),
    class = "sitemapr_xml_parse_error"
  )
}

# The parser's own diagnostic, on one line: libxml2's message from the parent
# condition, falling back to the wrapper's message.
xml_parse_detail <- function(cnd) {
  src <- if (is.null(cnd$parent)) cnd else cnd$parent
  msg <- trimws(gsub("\\s+", " ", conditionMessage(src)))
  if (nzchar(msg)) msg else conditionMessage(cnd)
}

classification_feed_finding <- function(child, base) {
  if (is.na(child) || !nzchar(child)) {
    return(empty_classification_findings())
  }
  classification_child_finding(
    "UNSUPPORTED_FEED",
    base,
    child,
    sprintf(
      paste0(
        "Sitemap-index child '%s' is an RSS/Atom feed; feeds are out of ",
        "scope for v1 and are not parsed."
      ),
      child
    )
  )
}

classification_feed_findings <- function(meta, base) {
  rows <- lapply(meta$feed_children, classification_feed_finding, base = base)
  rows <- rows[vapply(rows, nrow, integer(1L)) > 0L]
  if (length(rows) == 0L) {
    return(empty_classification_findings())
  }
  do.call(rbind, rows)
}

# Whether the selected engine ruleset accepts a parsed feed dialect as a
# sitemap. Parse capability is orthogonal to engine acceptance: sitemapr can
# parse RSS 2.0 / Atom 1.0 / Atom 0.3, but a given engine may reject some of
# them (spec 12.3). `variant` is the parsed dialect
# ("rss2.0"/"atom1.0"/"atom0.3"); `ruleset` is the ruleset spec (engine name in
# `ruleset$ruleset`) or NULL. Returns "supported", "unsupported", or
# "not_documented". The baseline (NULL or "sitemaps.org") and any unknown
# engine default to "supported", so we never invent a rejection. The per-engine
# lookups are small named vectors to keep the control flow flat and
# lint-friendly (no long boolean chains).
engine_format_support <- function(variant, ruleset) {
  engine <- if (is.null(ruleset)) "sitemaps.org" else ruleset$ruleset
  yandex <- c(
    rss2.0 = "unsupported",
    atom1.0 = "unsupported",
    atom0.3 = "unsupported"
  )
  google <- c(
    rss2.0 = "supported",
    atom1.0 = "supported",
    atom0.3 = "not_documented"
  )
  lookup <- function(tbl, default) {
    hit <- unname(tbl[variant])
    if (is.na(hit)) default else hit
  }
  switch(
    engine,
    yandex = lookup(yandex, "unsupported"),
    google = lookup(google, "supported"),
    bing = "supported",
    "supported"
  )
}

# Producer for the engine-format-acceptance diagnostic (spec 12.3). When the
# source was parsed as a feed dialect the selected engine does not
# accept, emit one source-level `ENGINE_UNSUPPORTED_SITEMAP_FORMAT`. A NULL /
# baseline ruleset, a "supported" dialect, and a "not_documented" one all yield
# nothing, so the baseline path stays byte-identical. Returns a (possibly
# empty) classification-findings tibble.
validate_engine_format <- function(variant, base, ruleset) {
  support <- engine_format_support(variant, ruleset)
  if (!identical(support, "unsupported")) {
    return(empty_classification_findings())
  }
  classification_source_finding(
    "ENGINE_UNSUPPORTED_SITEMAP_FORMAT",
    base,
    sprintf(
      paste0(
        "Sitemap format '%s' is parsed by sitemapr but not accepted by the ",
        "%s ruleset (spec 12.3)."
      ),
      variant,
      ruleset$ruleset
    ),
    excerpt = variant
  )
}

# Unsupported-input diagnostics from `source_meta`: HTML masquerade, an
# unsupported root element, a not-well-formed XML document, and RSS/Atom feed
# children of a sitemap index.
# `NULL` meta (or all-default fields) yields no findings. Returns a (possibly
# empty) classification-findings tibble.
validate_classification <- function(meta, base) {
  if (is.null(meta)) {
    return(empty_classification_findings())
  }

  out <- list(
    classification_html_finding(meta, base),
    classification_root_finding(meta, base),
    classification_format_finding(meta, base),
    classification_feed_findings(meta, base)
  )
  out <- out[vapply(out, nrow, integer(1L)) > 0L]
  if (length(out) == 0L) {
    return(empty_classification_findings())
  }
  do.call(rbind, out)
}

# Split a normalized encoding label into its family and its byte-order suffix.
# Only UTF-16 and UTF-32 have a byte-order-neutral family name: XML 1.0 §4.3.3
# requires such an entity to begin with a byte-order mark, and it is the MARK,
# not the declaration, that fixes the byte order. `utf16` therefore names the
# family with the order left open (`order = NA`), while `utf16le` pins it. Every
# other label is its own family with no suffix, so `utf8` never splits.
encoding_family <- function(x) {
  if (is.na(x)) {
    return(list(family = NA_character_, order = NA_character_))
  }
  base <- sub("(le|be)$", "", x)
  if (!base %in% c("utf16", "utf32")) {
    return(list(family = x, order = NA_character_))
  }
  order <- substring(x, nchar(base) + 1L)
  list(family = base, order = if (nzchar(order)) order else NA_character_)
}

# TRUE when two normalized encoding labels are both present and disagree.
# The comparison is family-aware rather than string-equal: a byte-order-neutral
# label and a specific one from the same family (`utf16` vs `utf16le`) name the
# same encoding at different specificity and are COMPATIBLE, so the canonical
# `encoding="UTF-16"`-plus-BOM spelling is not reported as a conflict. Two
# different specific orders (`utf16be` against a `utf16le` mark) still disagree.
encoding_conflict <- function(a, b) {
  if (anyNA(c(a, b)) || identical(a, b)) {
    return(FALSE)
  }
  fa <- encoding_family(a)
  fb <- encoding_family(b)
  if (!identical(fa$family, fb$family)) {
    return(TRUE)
  }
  !anyNA(c(fa$order, fb$order))
}

# The resolved encoding by priority BOM > XML declaration > HTTP charset >
# UTF-8: the raw label of the highest-priority present signal, else "UTF-8".
resolve_encoding <- function(bom, decl, http, meta) {
  if (!is.na(bom)) {
    meta$bom_encoding
  } else if (!is.na(decl)) {
    meta$declared_encoding
  } else if (!is.na(http)) {
    meta$http_charset
  } else {
    "UTF-8"
  }
}

# Why the source is NOT the UTF-8 the protocol requires, or NA when it is.
#
# sitemaps.org requires the sitemap FILE to be UTF-8 (sitemap-spec.md §12.5
# baseline, from §2/§4/§7). A UTF-16 document that libxml2 decodes perfectly
# still violates that rule, which is why this is a separate check from the
# parse: reading a document successfully is not the same as it being conformant.
#
# The cascade mirrors the sibling's `getNonUtf8XmlReason()`
# (src/lib/services/parsing/utf8.ts) tier for tier so the two ports agree on
# this input, which is the whole point of activating the code (SITE-kqnnnvyr):
#
#   1. a BOM that is not the UTF-8 BOM
#   2. an XML declaration whose `encoding=` label is not UTF-8
#   3. bytes that do not decode as UTF-8
#
# Deliberately a LABEL test, not a byte test, for tiers 1-2. A pure byte test
# cannot see this at all: a UTF-16LE document of ASCII text is bytes below 0x80
# interleaved with NULs, and every one of those is a valid UTF-8 sequence
# (U+0000 included), so strict UTF-8 decoding accepts it. Only the declaration
# and the mark say what the document claims to be. Conversely the label test
# fires on a declared `ISO-8859-1` file whose bytes happen to be pure ASCII --
# which is correct and is what the sibling does too (`isUtf8EncodingLabel()`
# normalizes the label and compares, it does not test the bytes).
#
# sitemapr checks one signal the sibling does not: the HTTP `Content-Type`
# charset (tier 3 below the declaration). That follows sitemapr's own documented
# resolution priority (§3 / §11.6) and is a superset, not a disagreement -- and
# it is unobservable in the shared fixture corpus, whose cases are local files
# with no response at all.
encoding_not_utf8_reason <- function(bom, decl, http, meta) {
  norm <- c(bom, decl, http)
  spelling <- c(meta$bom_encoding, meta$declared_encoding, meta$http_charset)
  template <- c(
    "the byte-order mark indicates %s",
    "the XML declaration specifies encoding=\"%s\"",
    "the HTTP Content-Type charset is %s"
  )
  hit <- which(!is.na(norm) & norm != "utf8")
  if (length(hit) > 0L) {
    return(sprintf(template[[hit[[1L]]]], spelling[[hit[[1L]]]]))
  }
  if (identical(meta$bytes_valid_utf8, FALSE)) {
    return("the content bytes are not valid UTF-8")
  }
  NA_character_
}

encoding_bom_decl_message <- function(meta, resolution) {
  sprintf(
    paste0(
      "Byte-order mark indicates %s but the XML declaration says ",
      "encoding=\"%s\"; resolved to %s (BOM wins)."
    ),
    meta$bom_encoding,
    meta$declared_encoding,
    resolution
  )
}

encoding_conflict_message <- function(meta, resolution) {
  sprintf(
    paste0(
      "Encoding signals disagree (BOM=%s, XML declaration=%s, HTTP ",
      "charset=%s); resolved to %s by priority (BOM > XML declaration > ",
      "HTTP charset)."
    ),
    encoding_signal_label(meta$bom_encoding),
    encoding_signal_label(meta$declared_encoding),
    encoding_signal_label(meta$http_charset),
    resolution
  )
}

# Encoding-conflict diagnostics from `source_meta`. Resolution priority is
# BOM > XML declaration > HTTP charset > UTF-8 (sitemap-spec.md §3). A
# BOM-vs-XML-declaration disagreement is the specialized
# `ENCODING_BOM_DECLARATION_CONFLICT`; a disagreement involving the HTTP charset
# is the general `ENCODING_CONFLICT`. Both are `info` here; Layer F elevates the
# BOM/declaration one to `warning` in strict mode. The conflict predicate and
# the resolution cascade are factored into `encoding_conflict()` /
# `resolve_encoding()` to keep this function's control flow flat. Returns a
# (possibly empty) classification-findings tibble.
validate_encoding <- function(meta, base) {
  if (is.null(meta)) {
    return(empty_classification_findings())
  }
  bom <- norm_encoding(meta$bom_encoding)
  decl <- norm_encoding(meta$declared_encoding)
  http <- norm_encoding(meta$http_charset)
  out <- list()

  resolution <- resolve_encoding(bom, decl, http, meta)

  not_utf8 <- encoding_not_utf8_reason(bom, decl, http, meta)
  if (!is.na(not_utf8)) {
    out[[length(out) + 1L]] <- classification_source_finding(
      "ENCODING_NOT_UTF8",
      base,
      sprintf(
        "Sitemap file is not UTF-8 encoded: %s. The protocol requires UTF-8.",
        not_utf8
      ),
      excerpt = resolution
    )
  }

  if (!is.na(bom)) {
    out[[length(out) + 1L]] <- classification_source_finding(
      "ENCODING_BOM_DETECTED",
      base,
      sprintf("Byte-order mark (BOM) detected: %s.", meta$bom_encoding),
      excerpt = meta$bom_encoding,
      severity = "info"
    )
  }

  if (encoding_conflict(bom, decl)) {
    out[[length(out) + 1L]] <- classification_source_finding(
      "ENCODING_BOM_DECLARATION_CONFLICT",
      base,
      encoding_bom_decl_message(meta, resolution),
      severity = "info"
    )
  }

  if (encoding_conflict(bom, http) || encoding_conflict(decl, http)) {
    out[[length(out) + 1L]] <- classification_source_finding(
      "ENCODING_CONFLICT",
      base,
      encoding_conflict_message(meta, resolution),
      severity = "info"
    )
  }

  if (length(out) == 0L) {
    return(empty_classification_findings())
  }
  do.call(rbind, out)
}

# Render one encoding signal for a message: the value, or "absent" when missing.
encoding_signal_label <- function(x) {
  if (is.null(x) || length(x) == 0L) {
    return("absent")
  }
  x <- trimws(as.character(x[1]))
  if (is.na(x) || !nzchar(x)) {
    return("absent")
  }
  x
}
