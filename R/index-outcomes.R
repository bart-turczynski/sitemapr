# What happened to each child of a sitemap index (#65).
#
# Index expansion (R/index-expansion.R) records one outcome per event, once, in
# traversal order. Everything else is derived from that list:
#
#   problems   index_outcome_problems()  the code-free parse companion
#   tree rows  index_outcome_tree()      the `discover_sitemaps` rows
#   findings   index_outcome_findings()  R/index-findings.R
#   gaps       R/source-checks.R and R/check-evidence.R, for the run manifest
#
# An outcome is a list of:
#   kind    what happened, from index_outcome_kinds
#   listed  the child's URL as the index lists it (NA for an entry with no loc)
#   final   the URL it was read from, after redirects (NA if it never answered)
#   parent  the index that lists it
#   depth   its depth in the tree
#   link    for a child that is an index, the number of the index that lists it
#           and its own (register_number(), name_cycles()), else NULL
#   detail  a named list of what the kind's message, row or finding needs
#
# A kind says what happened and never names a finding code: the parse API knows
# no findings (architecture.md §3). It is internal. `sitemap_problems()` shows
# neither, and the tree keeps its own `reason` values.
#
# The order of the outcomes is the order of the problems and of the tree rows,
# in sequential and concurrent mode alike (ADR-008 §0).

# One kind: the `category` of its problem (NA: no problem), and the `status` and
# `reason` of its tree row (NA status: no row).
outcome_kind <- function(kind, category, status, reason = NA_character_) {
  data.frame(kind = kind, category = category, status = status, reason = reason)
}

# A test holds this table and index_outcome_rules (R/index-findings.R), which
# gives each kind its finding, to the same kinds.
index_outcome_kinds <- rbind(
  # Read, and its rows handed on.
  outcome_kind("accepted", NA_character_, "accepted"),
  # Another index, read and expanded.
  outcome_kind("nested", "index-expansion", "accepted"),
  # The same, but read in another place: an index before this one lists it, or
  # it is a candidate of the site.
  outcome_kind(
    "nested-elsewhere",
    "index-expansion",
    "accepted",
    "already-read"
  ),
  # Read before in the same call, with its rows there. Nothing is wrong with it.
  outcome_kind("repeat", NA_character_, "accepted", "already-read"),
  # Not followed.
  outcome_kind("cycle", "index-expansion", "rejected", "cycle"),
  outcome_kind(
    "depth-exceeded",
    "index-expansion",
    "rejected",
    "depth-exceeded"
  ),
  # A limit cut an index short. `parent` is that index, and no child is named.
  outcome_kind("child-cap", "index-expansion", NA_character_),
  # An index with more entries than the protocol allows, read in full.
  outcome_kind("too-many-entries", NA_character_, NA_character_),
  # What a limit on the whole call left unread below an index, once.
  outcome_kind("sitemap-budget", "index-expansion", NA_character_),
  outcome_kind("urls-left", "index-expansion", NA_character_),
  # An index whose children were not looked at, as the indexes list too many.
  outcome_kind("listing-budget", "index-expansion", NA_character_),
  # A leaf left out whole, as its rows would pass the URL budget.
  outcome_kind("url-budget", "index-expansion", "rejected", "url-budget"),
  # An entry without a usable <loc>.
  outcome_kind("missing-loc", "fetch", "rejected", "unfetchable"),
  # An entry whose <loc> is inside an XML entity (followed_children()). The
  # document's own problems name it (R/missing-loc.R).
  outcome_kind("hidden-loc", NA_character_, "rejected", "unfetchable"),
  # The fetch policy refused it.
  outcome_kind("refused", "fetch", "rejected", "blocked"),
  # The fetch gave no document.
  outcome_kind("timeout", "fetch", "rejected", "unfetchable"),
  outcome_kind("too-large", "fetch", "rejected", "unfetchable"),
  outcome_kind("redirect-limit", "fetch", "rejected", "unfetchable"),
  outcome_kind("fetch-failed", "fetch", "rejected", "unfetchable"),
  outcome_kind("http-error", "fetch", "rejected", "http-error"),
  # Fetched, but not readable as a sitemap.
  outcome_kind("not-well-formed", "classification", "rejected", "unparseable"),
  outcome_kind("unsupported-root", "classification", "rejected", "unparseable"),
  outcome_kind("other-format", "classification", "rejected", "unparseable"),
  outcome_kind("html-page", "classification", "rejected", "unparseable"),
  outcome_kind("malformed-gzip", "classification", "rejected", "unparseable"),
  outcome_kind("undecodable-text", "classification", "rejected", "unparseable"),
  outcome_kind("inflated-too-big", "classification", "rejected", "unparseable"),
  outcome_kind("unsupported-feed", "feed", "rejected", "unsupported-feed"),
  # Fetched, and not readable for a reason no check covers.
  outcome_kind("unparseable", "classification", "rejected", "unparseable")
)

# Entries that come one at a time, one or more per child of an index. Each is
# kept under its number: adding it to a list in `acc` would copy that list, so
# the time per child would grow with the index (#127).
new_entries <- function() {
  entries <- new.env(parent = emptyenv())
  entries$n <- 0L
  entries
}

add_entry <- function(entries, entry) {
  entries$n <- entries$n + 1L
  assign(as.character(entries$n), entry, envir = entries)
  invisible(NULL)
}

# The entries as a list, in the order they came.
entry_list <- function(entries) {
  unname(mget(as.character(seq_len(entries$n)), envir = entries))
}

# Record one outcome for `child`, the list index_child() makes. `...` is the
# outcome's detail.
record_outcome <- function(acc, kind, child, final = NA_character_, ...) {
  stopifnot(kind %in% index_outcome_kinds$kind)
  add_entry(
    acc$outcomes,
    list(
      kind = kind,
      listed = child$listed,
      final = final,
      parent = child$parent,
      depth = child$depth,
      link = child$link,
      detail = list(...)
    )
  )
}

# `home` is the URL whose origin gets the policy's credentials (child_home()):
# "" is no URL's. `index` is the number of the parent
# (register_number()).
index_child <- function(
  listed,
  parent,
  depth,
  home = "",
  index = NA_real_
) {
  list(
    listed = listed,
    parent = parent,
    depth = depth,
    home = home,
    index = index
  )
}

outcomes_of_kind <- function(outcomes, kinds) {
  outcomes[outcome_field(outcomes, "kind") %in% kinds]
}

# One field of every outcome, as a character vector.
outcome_field <- function(outcomes, field) {
  vapply(outcomes, `[[`, character(1L), field, USE.NAMES = FALSE)
}

# One detail of every outcome, NA where the outcome has none.
outcome_detail <- function(outcomes, name) {
  unlist(lapply(outcomes, function(x) {
    if (is.null(x$detail[[name]])) NA else x$detail[[name]]
  }))
}

# The URL a child goes by: where it was read from, else as listed.
outcome_url <- function(outcomes) {
  final <- outcome_field(outcomes, "final")
  listed <- outcome_field(outcomes, "listed")
  ifelse(is.na(final), listed, final)
}

# The kinds' rows of index_outcome_kinds, one per outcome.
outcome_kind_rows <- function(outcomes) {
  kinds <- outcome_field(outcomes, "kind")
  index_outcome_kinds[match(kinds, index_outcome_kinds$kind), ]
}

# ---- tree rows ---------------------------------------------------------------

# The outcomes that are a row of the tree, in its order.
index_tree_outcomes <- function(outcomes) {
  outcomes[!is.na(outcome_kind_rows(outcomes)$status)]
}

# `provenance` is "child-of-index" for every node expansion reaches.
# `page_count` and `gzip` are NA for a child that was never read.
index_outcome_tree <- function(outcomes) {
  outcomes <- index_tree_outcomes(outcomes)
  if (length(outcomes) == 0L) {
    return(empty_sitemap_tree())
  }
  rows <- outcome_kind_rows(outcomes)
  sitemap_tree_rows(
    depth = vapply(outcomes, function(x) as.integer(x$depth), integer(1L)),
    parent_sitemap = outcome_field(outcomes, "parent"),
    sitemap_url = unread_refs(
      outcome_url(outcomes),
      is.na(outcome_field(outcomes, "final"))
    ),
    page_count = outcome_detail(outcomes, "page_count"),
    gzip = outcome_detail(outcomes, "gzip"),
    status = rows$status,
    reason = rows$reason,
    reason_code = outcome_detail(outcomes, "reason_code"),
    provenance = "child-of-index"
  )
}

# ---- problems ----------------------------------------------------------------

# Every problem is a warning. Its message holds URLs of the sitemap's choosing,
# so nothing may be read back from it (#62).
index_outcome_problems <- function(outcomes) {
  category <- outcome_kind_rows(outcomes)$category
  shown <- !is.na(category)
  if (!any(shown)) {
    return(empty_problems())
  }
  outcomes <- outcomes[shown]
  rows <- parse_problems(
    severity = "warning",
    category = category[shown],
    subject_ref = vapply(outcomes, index_outcome_subject, character(1L)),
    message = vapply(outcomes, index_outcome_message, character(1L)),
    reason_code = outcome_detail(outcomes, "reason_code")
  )
  # Of a failure that several entries lead to, one problem is enough.
  again <- !is.na(outcome_detail(outcomes, "known")) & duplicated(rows)
  rows[!again, ]
}

# The kinds that name no child, only an index that a limit cut short.
index_limit_kinds <- c(
  "child-cap",
  "too-many-entries",
  "sitemap-budget",
  "urls-left",
  "listing-budget"
)

# The URL a problem is about. A limit concerns the index it stopped. A URL that
# was refused, not followed or not readable is shown without credentials.
index_outcome_subject <- function(outcome) {
  if (outcome$kind %in% index_limit_kinds) {
    return(outcome$parent)
  }
  if (outcome$kind %in% c("cycle", "depth-exceeded", "refused")) {
    return(refused_source_ref(outcome$listed))
  }
  refused_source_ref(outcome_url(list(outcome)))
}

index_outcome_message <- function(outcome) {
  write <- index_outcome_messages[[outcome$kind]]
  if (is.null(write)) {
    write <- index_outcome_messages[["unparseable"]]
  }
  write(index_outcome_subject(outcome), outcome, outcome$detail)
}

# How many sitemaps a limit left out. Some that they would have led to may not
# be known.
sitemaps_left_text <- function(url, left) {
  sprintf(
    "%d %s that %s leads to %s left out. To read more, raise it with %s.",
    left,
    if (left == 1L) "sitemap" else "sitemaps",
    url,
    if (left == 1L) "was" else "were",
    "index_limits()"
  )
}

message_not_fetched <- function(url, outcome, detail) {
  if (rlang::is_string(detail$reason_code)) {
    return(sprintf(
      "Child sitemap %s could not be fetched, as %s (%s); skipped.",
      url,
      "its address cannot be read",
      detail$refusal
    ))
  }
  if (rlang::is_string(detail$undecoded)) {
    return(sprintf(
      "Child sitemap %s could not be read, as the answer%s; skipped.",
      url,
      detail$undecoded
    ))
  }
  sprintf("Child sitemap %s could not be fetched; skipped.", url)
}

# The message of each kind, from its subject, the outcome and its detail. A
# fetched child of a kind that is not here has the message of "unparseable".
index_outcome_messages <- list(
  "nested" = function(url, outcome, detail) {
    sprintf(
      "Nested sitemap index at %s; read here, but not allowed by the protocol.",
      url
    )
  },
  "nested-elsewhere" = function(url, outcome, detail) {
    sprintf(
      "Nested sitemap index at %s; read here, but not allowed by the protocol.",
      url
    )
  },
  "cycle" = function(url, outcome, detail) {
    sprintf("Sitemap index cycle: %s already visited; not followed.", url)
  },
  "depth-exceeded" = function(url, outcome, detail) {
    sprintf(
      "Sitemap index depth limit (%d) exceeded at %s; not followed.",
      detail$max_depth,
      url
    )
  },
  "child-cap" = function(url, outcome, detail) {
    sprintf(
      if (isTRUE(detail$unread)) {
        "Sitemap index %s lists %d children, more than the limit of %d."
      } else {
        "Sitemap index %s lists %d children; expanding the first %d (cap)."
      },
      url,
      detail$listed,
      detail$max_children
    )
  },
  "too-many-entries" = function(url, outcome, detail) {
    sprintf(
      "Sitemap index %s has %d entries; the protocol limit is %d.",
      url,
      detail$listed,
      detail$limit
    )
  },
  "sitemap-budget" = function(url, outcome, detail) {
    sprintf(
      paste(
        "The limit on sitemaps was reached: %d sitemaps requested",
        "(max_total_sitemaps = %s). %s"
      ),
      as.integer(detail$fetched),
      format(detail$max_total_sitemaps),
      sitemaps_left_text(url, detail$left)
    )
  },
  "urls-left" = function(url, outcome, detail) {
    sprintf(
      "The limit on URLs was reached (max_total_urls = %s). %s",
      format(detail$max_total_urls),
      sitemaps_left_text(url, detail$left)
    )
  },
  "listing-budget" = function(url, outcome, detail) {
    sprintf(
      paste(
        "The %d sitemaps that %s lists were not looked at, as the indexes list",
        "more than %s together. To read more, raise max_total_sitemaps with",
        "index_limits()."
      ),
      detail$left,
      url,
      format(detail$most_listed, scientific = FALSE)
    )
  },
  "url-budget" = function(url, outcome, detail) {
    sprintf(
      paste0(
        "The limit on URLs was reached: %d URLs gathered, and the %d of %s ",
        "would go over max_total_urls = %s. It was left out."
      ),
      as.integer(detail$gathered),
      detail$page_count,
      url,
      format(detail$max_total_urls)
    )
  },
  "missing-loc" = function(url, outcome, detail) {
    sprintf(
      "Sitemap index %s lists a child with an empty or missing <loc>; %s",
      outcome$parent,
      "skipped."
    )
  },
  "refused" = function(url, outcome, detail) {
    sprintf(
      "Child sitemap %s was refused by the fetch policy (%s); skipped.",
      url,
      detail$refusal
    )
  },
  "timeout" = message_not_fetched,
  "too-large" = message_not_fetched,
  "redirect-limit" = function(url, outcome, detail) {
    sprintf(
      "Child sitemap %s could not be fetched: %s; skipped.",
      url,
      redirect_limit_reason(detail$max_redirects, detail$chain)
    )
  },
  "fetch-failed" = message_not_fetched,
  "http-error" = function(url, outcome, detail) {
    sprintf(
      "Child sitemap %s returned HTTP %s; skipped.",
      url,
      detail$http_status
    )
  },
  "not-well-formed" = function(url, outcome, detail) {
    sprintf(
      "Child sitemap %s could not be parsed as XML: %s; skipped.",
      url,
      detail$cause
    )
  },
  "unsupported-feed" = function(url, outcome, detail) {
    sprintf(
      "Child sitemap %s is an unsupported RSS/Atom feed dialect; skipped.",
      url
    )
  },
  "unparseable" = function(url, outcome, detail) {
    sprintf("Child sitemap %s could not be parsed; skipped.", url)
  }
)
