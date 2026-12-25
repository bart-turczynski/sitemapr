# Index-entry `<lastmod>` rules (sitemap-spec §12.7). The SAME two codes the
# urlset path emits — sitemap-validator's validateIndexFields() agrees, so the
# cross-port contract needs no new code — but a distinct subject and distinct
# wording: an index `<lastmod>` dates the CHILD SITEMAP FILE, not any page in
# it, so the page-level phrasing must not be reused verbatim.
#
# Takes the `parse_sitemapindex()` child table (faithful raw `lastmod` since
# ADR-004 was applied to the index path). Purely document-local — the values are
# in the index itself — so this runs whether or not children are ever fetched.
# Refs use the documented `#index-child:<n>:<url>` fragment
# (findings-contract.md), which names the offending child AND its position.
validate_index_lastmod <- function(children, base) {
  lm <- as.character(children$lastmod)
  cls <- classify_lastmod(lm)
  invalid <- which(cls == "invalid")
  date_only <- which(cls == "date-only")

  bind_findings(list(
    index_lastmod_findings(
      "PROTOCOL_LASTMOD_INVALID",
      "warning",
      base,
      invalid,
      children$loc[invalid],
      lm[invalid],
      sprintf(
        "Child sitemap <lastmod> '%s' is not a valid W3C Date-Time value.",
        shown_value(trim_space(lm[invalid]))
      )
    ),
    index_lastmod_findings(
      "PROTOCOL_LASTMOD_DATE_ONLY",
      "info",
      base,
      date_only,
      children$loc[date_only],
      lm[date_only],
      sprintf(
        "Child sitemap <lastmod> '%s' is date-only; including a time is %s",
        trim_space(lm[date_only]),
        "recommended."
      ),
      is_strict_only = TRUE
    )
  ))
}

# Index-child lastmod findings, one per element of `ordinal`. `subject_type`
# stays "entry" (the registry's declared subject for these codes); the ref
# carries which child.
index_lastmod_findings <- function(
  code,
  severity,
  base,
  ordinal,
  loc,
  raw,
  message,
  is_strict_only = FALSE
) {
  if (length(ordinal) == 0L) {
    return(empty_findings())
  }
  build_findings(
    layer = "protocol",
    code = code,
    severity = severity,
    subject_type = "entry",
    subject_ref = index_child_subject_ref(base, ordinal, loc),
    message = message,
    excerpt = raw,
    is_strict_only = is_strict_only
  )
}

# The full `<loc>` rule set applied to a sitemap index's CHILD locs. A sitemap
# index IS a sitemap document, so its `<loc>` values carry the same protocol
# constraints as a urlset's, and `validate_loc_urls()` is reused wholesale
# rather than restated. Purely document-local, like validate_index_lastmod():
# the values are in the index itself, so this runs whether or not children are
# ever fetched. Two deliberate departures from the urlset call:
#
#   * `sitemap_url` is NA, which makes `loc_out_of_scope()` inert by
#     construction (`loc_scope_self()` yields an NA authority). Index-child
#     scope is the SEPARATE sitemap-spec §12.2b axis owned by
#     `index_child_scope_findings()` (INDEX_CHILD_OUT_OF_SCOPE) and is never
#     collapsed into the §12.2 page-scope axis.
#   * refs are re-anchored onto `#index-child:<n>:<url>`, matching
#     `validate_index_lastmod()`, so a finding names the offending child as well
#     as its position.
#
# Runs on the PRE-dedup child table, so a child listed twice is reported
# (PROTOCOL_DUPLICATE_LOC) before `dedup_and_cap_children()` repairs it.
validate_index_locs <- function(
  children,
  base,
  rulesets = ruleset_specs(),
  sink = NULL
) {
  if (is.null(children) || nrow(children) == 0L) {
    record_evidence(sink, base, url_evidence(FALSE, FALSE, FALSE))
    return(empty_findings())
  }
  seen <- new.env(parent = emptyenv())
  out <- validate_loc_urls(
    children,
    sitemap_url = NA_character_,
    base = base,
    rulesets = rulesets,
    scope = seen
  )
  record_evidence(sink, base, seen$evidence)
  if (nrow(out) == 0L) {
    return(out)
  }
  out$subject_ref <- index_child_refs(out$subject_ref, children$loc, base)
  out
}

# Re-anchor `#entry:<i>` refs onto their child `<loc>`. Built as a total lookup
# over every child position rather than parsed back out of the ref string, so
# the mapping cannot drift from how `entry_findings()` composes a ref.
# The entry ordinal IS the child's position, so it carries straight over into
# the index-child fragment rather than being discarded.
index_child_refs <- function(refs, locs, base) {
  i <- seq_along(locs)
  from <- protocol_ref_fragment(base, paste0("#entry:", i))
  to <- index_child_subject_ref(base, i, locs)
  to[match(refs, from)]
}
