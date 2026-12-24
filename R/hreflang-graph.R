# Whole-sitemap hreflang graph (pure primitive; Layer D).
#
# Internal only. `build_hreflang_graph()` consumes a `read_sitemap()`-style row
# tibble (the faithful form, `R/parse-rows.R`) and builds a deterministic graph
# of the hreflang alternate relationships declared *inside the sitemap corpus
# itself*. It is a PURE data structure: no network access, no finding/severity/
# remediation policy. R/hreflang-findings.R layers policy on top of this
# structure; keeping the two apart means the graph is testable in isolation and
# re-usable.
#
# What the structure captures:
#   * one directed EDGE per distinct source `<loc>`, target href and hreflang
#     token among the declared `<xhtml:link>`s that carry an href. Repeats of
#     the same three collapse into one edge;
#   * NODES for every URL that participates in an edge, each flagged
#     `"internal"` (its canonical key is a submitted `<loc>`) or `"external"`
#     (the alternate points outside the submitted corpus) — external targets are
#     represented explicitly, never dropped.
#
# Both are built with vectors over all links at once: a large sitemap declares
# hundreds of thousands of them, so nothing here may loop over links (#76).
#
# Identity: every URL (source `<loc>` and target href alike) is keyed through
# the shared sitemapr URL stack (`parse_url_adapter()` + `build_loc_key()`, see
# `R/url.R` / ADR-005) so a hreflang href collides with a `<loc>` exactly when
# every other sitemapr consumer would treat them as the same URL. A node keeps
# one raw spelling alongside its canonical key (ADR-004 posture).

# Treat undecodable endpoints as missing before trimws() runs its regex.
# A bytes-marked string passes validEnc() but forces byte matching for the
# whole vector, including otherwise valid URLs.
hreflang_trim_url <- function(urls) {
  urls[!validEnc(urls) | Encoding(urls) == "bytes"] <- NA_character_
  trimmed <- trim_space(urls)
  trimmed[!nzchar(trimmed)] <- NA_character_
  trimmed
}

# Canonical identity key for a vector of URL strings. Reuses the package URL
# stack so keying matches every other consumer (ADR-005). A URL that does not
# canonicalize to an absolute form (e.g. a relative href, which has no
# scheme/host to key on without a base to resolve against) falls back to its
# trimmed raw bytes, so it still forms a stable, distinct node rather than
# collapsing to a garbage `NA://NA` key. Blank/NA/undecodable input -> NA key.
hreflang_graph_key <- function(urls) {
  urls <- as.character(urls)
  keys <- rep(NA_character_, length(urls))
  trimmed <- hreflang_trim_url(urls)
  keep <- !is.na(trimmed)
  if (!any(keep)) {
    return(keys)
  }
  parsed <- parse_url_adapter(urls[keep])
  canon <- build_loc_key(parsed)
  trimmed <- trimmed[keep]
  absolute <- loc_absoluteness(trimmed) != "relative" &
    url_parse_usable(parsed$parse_status) &
    !is.na(parsed$scheme) &
    nzchar(parsed$scheme) &
    !is.na(parsed$host) &
    nzchar(parsed$host)
  absolute[is.na(absolute)] <- FALSE
  canon[!absolute] <- trimmed[!absolute]
  keys[keep] <- canon
  keys
}

# The declared links that can be an edge, as parallel vectors: the raw and
# canonical URL of each end, and the trimmed hreflang token. An absent token is
# `NA` (distinct from a present-but-empty ""). A link with no usable href, or on
# an entry with no usable loc, is left out. A sitemap repeats the same URLs on
# many entries, so each distinct one is keyed once.
hreflang_graph_links <- function(rows) {
  links <- hreflang_link_table(rows$alternates)
  source <- as.character(rows$loc)[links$entry]
  usable <- which(
    !is.na(hreflang_trim_url(source)) & !is.na(hreflang_trim_url(links$href))
  )
  source <- source[usable]
  target <- links$href[usable]
  urls <- unique(c(source, target))
  keys <- hreflang_graph_key(urls)
  list(
    source_raw = source,
    target_raw = target,
    source_key = keys[match(source, urls)],
    target_key = keys[match(target, urls)],
    hreflang = trim_space(links$hreflang[usable])
  )
}

# Node frame: one row per canonical key that appears in an edge (as source or
# target), sorted by key. `url_raw` is the lexicographically smallest raw string
# seen for that key (a deterministic representative). `node_kind` is
# `"internal"` when the key is a submitted `<loc>`, else `"external"`.
hreflang_graph_nodes <- function(links, corpus_keys) {
  key <- c(links$source_key, links$target_key)
  raw <- c(links$source_raw, links$target_raw)
  spelling <- !duplicated(combination_id(key, raw))
  key <- key[spelling]
  raw <- raw[spelling]
  keys <- sort(unique(key))
  url_raw <- raw[match(keys, key)]
  # Only a key written in several ways has a smallest spelling to look for.
  several <- key %in% key[duplicated(key)]
  if (any(several)) {
    smallest <- vapply(split(raw[several], key[several]), min, character(1L))
    url_raw[match(names(smallest), keys)] <- smallest
  }
  tibble::tibble(
    url_key = keys,
    url_raw = url_raw,
    node_kind = ifelse(keys %in% corpus_keys, "internal", "external")
  )
}

# The distinct edges, ordered by (source_key, target_key, hreflang) with an
# absent token last.
hreflang_graph_edges <- function(links) {
  ends <- links[c("source_key", "target_key", "hreflang")]
  first <- which(!duplicated(do.call(combination_id, unname(ends))))
  edges <- tibble::as_tibble(lapply(ends, `[`, first))
  ord <- order(
    edges$source_key,
    edges$target_key,
    is.na(edges$hreflang),
    edges$hreflang
  )
  edges[ord, , drop = FALSE]
}

# The empty graph (no hreflang alternates in the corpus): the full column set
# with zero rows, so consumers can rely on the shape unconditionally.
hreflang_graph_empty <- function() {
  list(
    nodes = tibble::tibble(
      url_key = character(0),
      url_raw = character(0),
      node_kind = character(0)
    ),
    edges = tibble::tibble(
      source_key = character(0),
      target_key = character(0),
      hreflang = character(0)
    )
  )
}

#' Build the whole-sitemap hreflang graph
#'
#' Pure primitive (no network, no findings). Consumes a `read_sitemap()`-style
#' faithful row tibble and returns the deterministic hreflang alternate graph
#' described in this file's header.
#'
#' @param rows A tibble with at least a `loc` character column and an
#'   `alternates` list-column (per row: `NULL`, or a list of `xml2::as_list()`-
#'   converted `<xhtml:link>` elements carrying `rel`/`hreflang`/`href`
#'   attributes).
#' @return A list of two tibbles:
#'   * `nodes` — `url_key` (canonical), `url_raw` (representative raw string),
#'     `node_kind` (`"internal"`/`"external"`).
#'   * `edges` — `source_key`, `target_key`, `hreflang` (`NA` when the token was
#'     absent).
#'   The result is invariant to input row order.
#' @keywords internal
#' @noRd
build_hreflang_graph <- function(rows) {
  stopifnot(
    is.data.frame(rows),
    "loc" %in% names(rows),
    "alternates" %in% names(rows)
  )
  links <- hreflang_graph_links(rows)
  if (length(links$source_key) == 0L) {
    return(hreflang_graph_empty())
  }
  corpus_keys <- unique(hreflang_graph_key(rows$loc))
  list(
    nodes = hreflang_graph_nodes(links, corpus_keys),
    edges = hreflang_graph_edges(links)
  )
}
