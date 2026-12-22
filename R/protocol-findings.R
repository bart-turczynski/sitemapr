# Construct the protocol-layer findings tibble. The single source of truth for
# the columns this producer emits (a contract-shaped subset; `mode` and
# `remediation_hint` are added by Layer F). Each `evidence` entry is the named
# list `list(excerpt, line, column)` from the findings contract.
protocol_findings <- function(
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
    layer = rep("protocol", n),
    subject_type = as.character(subject_type),
    subject_ref = as.character(subject_ref),
    message = as.character(message),
    evidence = if (length(evidence) > 0L) evidence else vector("list", n),
    is_strict_only = as.logical(is_strict_only)
  )
}

# A zero-row protocol-findings tibble (a fully conformant document).
empty_protocol_findings <- function() {
  protocol_findings()
}

# Append a fragment to a subject_ref base, tolerating an absent base.
protocol_ref_fragment <- function(base, fragment) {
  if (is.null(base) || is.na(base) || !nzchar(base)) {
    return(fragment)
  }
  paste0(base, fragment)
}

# The RFC 3986 §2.3 unreserved set: the only bytes a ref payload keeps as-is.
ref_unreserved_chars <- c(
  LETTERS,
  letters,
  as.character(0:9),
  "-",
  ".",
  "_",
  "~"
)

# Percent-encode one fragment PAYLOAD (findings-contract.md "Subject ref
# format"). Everything outside the unreserved set becomes `%XX` over the UTF-8
# bytes, uppercase hex per RFC 3986 §2.1.
#
# This is what makes a ref parseable back into (base, kind, payload). An
# unencoded payload could not be: a `<loc>` may itself contain `#` (and `:`, and
# `/`), so a raw child URL inside a fragment left the ref ambiguous -- that was
# defect 2 of SITE-koqdjmte. After encoding, the payload contains no delimiter
# the grammar uses, so splitting on the first `#` then the first `:` is exact.
#
# Vectorized over `x`; `NA` in -> `NA` out. Note the encoding is applied even
# when it is a no-op (an XML element name, an ASCII path) so the RULE has one
# definition and no call site has to decide whether its payload "needs" it.
ref_encode_payload <- function(x) {
  vapply(x, ref_encode_one, character(1L), USE.NAMES = FALSE)
}

ref_encode_one <- function(s) {
  if (is.na(s)) {
    return(NA_character_)
  }
  bytes <- charToRaw(enc2utf8(s))
  chars <- rawToChar(bytes, multiple = TRUE)
  keep <- chars %in% ref_unreserved_chars
  chars[!keep] <- sprintf("%%%02X", as.integer(bytes[!keep]))
  paste(chars, collapse = "")
}

# The page-url subject_ref for a per-URL finding: the advertising sitemap's base
# with a `#page-url:<encoded-loc>` fragment (findings-contract.md "Subject ref
# format"), so the finding stays anchored to the document that advertised the
# page. Shared by every layer that reports against a listed URL (page and robots
# alike), so the fragment format has one definition.
page_url_subject_ref <- function(base, loc) {
  protocol_ref_fragment(base, paste0("#page-url:", ref_encode_payload(loc)))
}

# The index-child subject_ref for a finding about a child `<loc>` of a sitemap
# index: `#index-child:<ordinal>:<encoded-child-url>`. ONE definition, used by
# every layer that reports against a child (protocol, classification,
# index-expansion), so the grammar cannot drift between them.
#
# `ordinal` is the child's ONE-BASED position in the document named by `base`.
# It exists because a child URL alone cannot address a duplicate occurrence: an
# index that lists the same `<loc>` twice draws two findings, and without the
# ordinal both carried the same ref (defect 3 of SITE-koqdjmte).
#
# `NA` renders as `-`, meaning "position within this document not established".
# That is not laziness: the traversal problems table records a child that may
# sit arbitrarily deep BELOW `base` (the traversal root), so its position *in
# the base document* does not exist to be recorded. A fixed-arity `-` says so
# explicitly rather than silently emitting a shorter ref that a parser would
# then have to guess at.
index_child_subject_ref <- function(base, ordinal, loc) {
  n <- ifelse(is.na(ordinal), "-", as.character(ordinal))
  protocol_ref_fragment(
    base,
    paste0("#index-child:", n, ":", ref_encode_payload(loc))
  )
}

# The document-level subject_ref base for a sitemap URL: the URL itself, with
# its ACTUAL scheme (findings-contract.md "Subject ref format"), e.g.
# `https://example.com/sitemap.xml`. `NA` in -> `NA` out (fragment-only ref).
#
# The scheme is preserved rather than replaced by a `sitemap://` authority
# form, which was defect 1 of SITE-koqdjmte: stripping it collapsed
# `http://example.com/s.xml` and `https://example.com/s.xml` onto one ref, so
# two genuinely different documents shared one identity.
#
# A local filesystem path has no scheme and is used verbatim. It is
# deliberately NOT dressed up as `file://`: a relative path has no correct
# authority form, and an absolute one would make the ref machine-dependent.
# Local input is not part of the cross-port join, so an opaque base is the
# honest representation.
sitemap_subject_ref <- function(sitemap_url) {
  if (is.null(sitemap_url) || is.na(sitemap_url) || !nzchar(sitemap_url)) {
    return(NA_character_)
  }
  sitemap_url
}

# Build one URL-rule finding row for entry `i`.
protocol_url_finding <- function(
  code,
  severity,
  subject_type,
  base,
  i,
  loc,
  message,
  is_strict_only = FALSE
) {
  protocol_findings(
    code = code,
    severity = severity,
    subject_type = subject_type,
    subject_ref = protocol_ref_fragment(base, paste0("#entry:", i)),
    message = message,
    evidence = list(finding_evidence(excerpt = loc)),
    is_strict_only = is_strict_only
  )
}

# One document-level finding row (`subject_type = "document"`, the unfragmented
# unfragmented sitemap-URL base). Used by the count/size and lastmod rules.
protocol_document_finding <- function(
  code,
  severity,
  base,
  message,
  excerpt = NA_character_,
  is_strict_only = FALSE
) {
  protocol_findings(
    code = code,
    severity = severity,
    subject_type = "document",
    subject_ref = if (is.null(base)) NA_character_ else base,
    message = message,
    evidence = list(finding_evidence(excerpt = excerpt)),
    is_strict_only = is_strict_only
  )
}
