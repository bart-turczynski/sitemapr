# Whole-sitemap hreflang reciprocity / self-reference findings (Layer D
# semantic). Internal only.
#
# Layers finding POLICY on top of the pure hreflang graph
# (`build_hreflang_graph()`, R/hreflang-graph.R), which this consumes
# READ-ONLY. It emits three whole-sitemap (cross-URL) findings over the
# alternate relationships the sitemap *declares* — derived offline from the
# sitemap bytes alone, never fetching the target pages. The live cross-page
# hreflang check (does the fetched page actually carry the return link?) is the
# separate, deferred Layer E `PAGE_HREFLANG_MISMATCH`; this producer stays
# strictly on the sitemap-declared graph so the two never overlap.
#
# All three are `layer = "protocol"`, `subject_type = "document"` (whole-sitemap
# / cross-URL): every individual link may be syntactically valid yet a search
# engine can still ignore an incomplete cluster. A missing return link is an
# error, because Google ignores such a link; the other two are warnings.
#
#   * HREFLANG_MISSING_SELF_REFERENCE — a URL declares alternate-language links
#     but none of them points back at its own URL. Google requires every page
#     in an hreflang set to include a self-referencing link; without it the
#     whole set may be disregarded.
#   * HREFLANG_NON_RECIPROCAL — A links to B as an alternate but B does not link
#     back to A. Return links are mandatory; a one-way annotation is ignored.
#   * HREFLANG_INCONSISTENT_LANGUAGE — the same target URL is annotated with two
#     or more conflicting language tokens across the corpus (case-insensitively,
#     so a pure casing difference is left to HREFLANG_NONSTANDARD_CASE). Beside
#     a language, `x-default` and one region or script of it are no conflict.
#
# CORPUS-BOUNDARY POLICY. Reciprocity can only be judged for a target the
# sitemap also submits (an `internal` graph node). When the target lies OUTSIDE
# the audited corpus (an `external` node) the sitemap cannot state B's return
# links, so reciprocity is UNKNOWN — never a violation. Such edges are EXCLUDED
# from the non-reciprocity check rather than flagged, so an alternate pointing
# at another host or another sitemap is not a false positive. Self-reference and
# language-consistency read only the corpus's own declarations, so they apply to
# external targets too.
#
# DETERMINISM. The graph is invariant to input row order; every emission here is
# keyed on canonical URL keys (never the positional input row), sorted by bytes
# before emission, so the finding set is identical across input permutations and
# locales.

# The smallest raw string the graph retained for each node key, its
# deterministic representative, falling back to the key itself.
hreflang_node_raw <- function(nodes, key) {
  i <- match(key, nodes$url_key)
  ifelse(is.na(i), key, nodes$url_raw[i])
}

# HREFLANG_MISSING_SELF_REFERENCE: a source URL that declares href-bearing
# alternates but has no self-edge (an alternate resolving to its own key).
# `open` are the keys of URLs that may have more links than were read.
hreflang_missing_self_findings <- function(graph, base, open) {
  edges <- graph$edges
  self <- edges$source_key[edges$source_key == edges$target_key]
  missing <- setdiff(edges$source_key, c(self, open))
  missing <- missing[byte_order(missing)]
  raw <- hreflang_node_raw(graph$nodes, missing)
  document_findings(
    "HREFLANG_MISSING_SELF_REFERENCE",
    "warning",
    base,
    sprintf(
      paste0(
        "URL %s declares hreflang alternates but none is a ",
        "self-referencing link back to its own URL."
      ),
      raw
    ),
    excerpt = raw
  )
}

# Distinct (source, target) pairs eligible for the reciprocity check: not a
# self-edge, and the target is an internal (submitted) node. Sorted for
# determinism. Returns a two-column data frame (`s`, `t`).
hreflang_reciprocity_pairs <- function(edges, internal_keys) {
  keep <- edges$source_key != edges$target_key &
    edges$target_key %in% internal_keys
  s <- edges$source_key[keep]
  t <- edges$target_key[keep]
  pk <- paste(s, t, sep = "\x1f")
  first <- !duplicated(pk)
  s <- s[first]
  t <- t[first]
  ord <- byte_order(s, t)
  data.frame(s = s[ord], t = t[ord], stringsAsFactors = FALSE)
}

# HREFLANG_NON_RECIPROCAL: an internal-target edge A->B with no matching return
# edge B->A. External targets are excluded upstream (corpus-boundary policy),
# and so are the `open` ones, which may link back all the same.
hreflang_reciprocity_findings <- function(graph, base, open) {
  nodes <- graph$nodes
  edges <- graph$edges
  internal <- nodes$url_key[nodes$node_kind == "internal"]
  internal <- setdiff(internal, open)
  pairs <- hreflang_reciprocity_pairs(edges, internal)
  returned <- paste(pairs$t, pairs$s, sep = "\x1f") %in%
    paste(edges$source_key, edges$target_key, sep = "\x1f")
  a <- hreflang_node_raw(nodes, pairs$s[!returned])
  b <- hreflang_node_raw(nodes, pairs$t[!returned])
  document_findings(
    "HREFLANG_NON_RECIPROCAL",
    "error",
    base,
    sprintf(
      paste0(
        "URL %s links to %s as a hreflang alternate, but %s does not ",
        "declare a reciprocal alternate back to %s."
      ),
      a,
      b,
      b,
      a
    ),
    excerpt = sprintf("%s -> %s", a, b)
  )
}

# HREFLANG_INCONSISTENT_LANGUAGE: a target key referenced with two or more
# distinct language tokens. Blank/absent tokens are ignored (those are per-link
# concerns); comparison is case-insensitive so pure casing variance does not
# count as a language conflict. Two pairs are no conflict to Google:
#   * `x-default` and a language. `x-default` is no language, and may point to
#     the page of one:
#     https://developers.google.com/search/blog/2023/05/x-default
#   * a language and one region of it, `en` and `en-GB`. The page for all users
#     of a language "can be one of the specific pages":
#     https://developers.google.com/search/docs/specialty/international/localized-versions # nolint: line_length_linter.
#     One script of it, `zh` and `zh-Hans`, is the same case (#153).
# Two regions or two scripts, `en-GB` and `en-US`, are not covered there, and
# stay a conflict.
hreflang_inconsistent_findings <- function(graph, base) {
  edges <- graph$edges
  have <- !is.na(edges$hreflang) &
    nzchar(edges$hreflang) &
    ascii_lower(edges$hreflang) != "x-default"
  target <- edges$target_key[have]
  token <- edges$hreflang[have]
  # Each target once per language: one left more than once has several.
  once <- !duplicated(combination_id(target, ascii_lower(token)))
  language <- hreflang_without_catchall(target[once], ascii_lower(token[once]))
  hit <- target %in% language[duplicated(language)]
  target <- target[hit]
  token <- token[hit]
  at <- byte_order(target, token)
  at <- at[!duplicated(combination_id(target[at], token[at]))]
  keys <- unique(target[at])
  raw <- hreflang_node_raw(graph$nodes, keys)
  labeled <- vapply(
    split(token[at], match(target[at], keys)),
    function(x) paste0("'", x, "'", collapse = ", "),
    character(1L),
    USE.NAMES = FALSE
  )
  document_findings(
    "HREFLANG_INCONSISTENT_LANGUAGE",
    "warning",
    base,
    sprintf(
      paste0(
        "Target URL %s is annotated with conflicting hreflang tokens across ",
        "the sitemap: %s."
      ),
      raw,
      labeled
    ),
    excerpt = raw
  )
}

# `target` without those whose `token` covers another one of the same target:
# `zh` covers `zh-hant` and `zh-tw`, and all three cover `zh-hant-tw`.
hreflang_without_catchall <- function(target, token) {
  parts <- "^([a-z]{2,3})(-[a-z]{4})?(-[a-z]{2})?$"
  long <- which(grepl(parts, token) & grepl("-", token, fixed = TRUE))
  wider <- c(
    sub(parts, "\\1", token[long]),
    sub(parts, "\\1\\2", token[long]),
    sub(parts, "\\1\\3", token[long])
  )
  of <- rep(long, 3L)
  other <- wider != token[of]
  own <- seq_along(token)
  id <- combination_id(
    c(target, target[of[other]]),
    c(token, wider[other])
  )
  target[!id[own] %in% id[-own]]
}

# Emit the whole-sitemap hreflang findings for a faithful row tibble.
#
# Consumes `build_hreflang_graph(rows)` read-only and returns a protocol-layer
# findings tibble (the same shape the other Layer D producers emit; `mode` and
# `remediation_hint` are added by Layer F). Zero rows when the corpus declares
# no hreflang alternates or every cluster is complete.
#
# @param rows A faithful row tibble with `loc` and an `alternates` list-column
#   (as consumed by `build_hreflang_graph()`).
# @param base The document-level subject_ref (the sitemap URL) for each finding.
#   `NA` yields fragment-less document refs.
# @param seen Where to note what there was to check (note_evidence()).
# @param unread The numbers of the rows that may have more links than were read
#   (unread_parts()).
# @return A findings tibble (`layer = "protocol"`, `subject_type = "document"`).
# @keywords internal
# @noRd
validate_hreflang_graph <- function(
  rows,
  base = NA_character_,
  seen = NULL,
  unread = integer()
) {
  graph <- build_hreflang_graph(rows)
  open <- hreflang_graph_key(rows$loc[unread])
  note_evidence(seen, hreflang_graph_evidence(graph, open))
  if (nrow(graph$edges) == 0L) {
    return(empty_findings())
  }
  bind_findings(list(
    hreflang_missing_self_findings(graph, base, open),
    hreflang_reciprocity_findings(graph, base, open),
    hreflang_inconsistent_findings(graph, base)
  ))
}
