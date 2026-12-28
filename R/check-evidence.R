# What each stage did with each source: the evidence in the run manifest (#63).
#
# A finding says that a check fired. It cannot say that a check ran and found
# nothing, or that it had nothing to look at, or that something was not read.
# So the code that runs a check records which of these it was, where it happens.
# Nothing here is worked out later from the rows or the source records.
#
# One piece of evidence is a stage (R/check-stages.R), a state and a reason:
#
#   checked        the stage ran on something in the source it applies to
#   excluded       the source proves there is nothing the stage applies to
#   missed         the stage applies, or may, and did not run
#   stopped        the source was not read any further: this stage and every
#                  later one missed it
#   not-requested  the call did not ask for the stage
#
# A source can have several pieces for one stage: `checked` for the part that
# was read and `missed` for the rest. A stage nobody recorded has no evidence,
# and that is not a pass.
#
# `reason` is a finding code when that finding is what got in the way, else a
# few words for the reader. For `not-requested` it is the call that asks for it,
# or why there was nothing to ask.
#
# An index can have 50,000 children, which nearly all have the same evidence. So
# evidence is kept once per distinct set, a profile, and a source names its
# profile:
#   sources   a data frame of `source` and `profile`
#   profiles  the sets, by profile name
#   strict    whether the call was in strict mode

evidence_states <- c(
  "checked",
  "excluded",
  "missed",
  "stopped",
  "not-requested"
)

# ---- pieces ------------------------------------------------------------------

# Evidence for `stages`, which share a state and a reason.
stage_evidence <- function(stages, state, reason = NA_character_) {
  stopifnot(all(stages %in% check_stage_names), state %in% evidence_states)
  n <- length(stages)
  list(stage = stages, state = rep(state, n), reason = rep(reason, n))
}

# Several sets as one. NULL adds nothing.
join_evidence <- function(...) {
  sets <- Filter(Negate(is.null), list(...))
  pick <- function(name) as.character(unlist(lapply(sets, `[[`, name)))
  list(stage = pick("stage"), state = pick("state"), reason = pick("reason"))
}

# `checked` against a limit, which an option can take away.
limit_evidence <- function(stage, limit) {
  if (is.na(limit) || is.infinite(limit)) {
    return(stage_evidence(stage, "not-requested", "No limit is set"))
  }
  stage_evidence(stage, "checked")
}

# `checked` where `applies`, else `excluded` for `reason`.
checked_or_excluded <- function(stages, applies, reason) {
  if (applies) {
    return(stage_evidence(stages, "checked"))
  }
  stage_evidence(stages, "excluded", reason)
}

# ---- recording ---------------------------------------------------------------

# Record evidence for `source`, one name or several with the same evidence.
# `sink` is the source's layer_sink_new(). NULL-safe, like layer_sink_record().
record_evidence <- function(sink, source, ..., ruleset = NULL) {
  if (is.null(sink) || length(source) == 0L) {
    return(invisible(NULL))
  }
  evidence <- join_evidence(...)
  if (length(evidence$stage) == 0L) {
    return(invisible(NULL))
  }
  profile <- rlang::hash(evidence)
  sink$profiles[[profile]] <- evidence
  source <- as.character(source)
  sink_add_record(
    sink,
    list(
      source = source,
      profile = rep(profile, length(source)),
      ruleset = ruleset
    )
  )
}

sink_add_record <- function(sink, record) {
  sink$count <- sink$count + 1L
  sink$by_ruleset <- isTRUE(sink$by_ruleset) || !is.null(record$ruleset)
  assign(as.character(sink$count), record, envir = sink$evidence)
  invisible(NULL)
}

sink_records <- function(sink) {
  as.list(sink$evidence)
}

# A validator that knows what it had to look at notes it on `seen`, an
# environment its caller made, and the caller records it for the source.
note_evidence <- function(seen, ...) {
  if (!is.null(seen)) {
    seen$evidence <- join_evidence(seen$evidence, ...)
  }
  invisible(NULL)
}

# What a sink recorded, in an order that does not depend on when a source was
# visited, and whether the strict-only checks applied. A record with another
# `ruleset` than this one is left out.
sink_evidence <- function(sink, mode, ruleset = NULL) {
  records <- unname(sink_records(sink))
  if (isTRUE(sink$by_ruleset)) {
    records <- Filter(
      function(record) {
        is.null(record$ruleset) || identical(record$ruleset, ruleset)
      },
      records
    )
  }
  if (length(records) == 0L) {
    return(NULL)
  }
  sources <- unique(data.frame(
    source = unlist(lapply(records, `[[`, "source")),
    profile = unlist(lapply(records, `[[`, "profile"))
  ))
  at <- byte_order(sources$source, sources$profile)
  sources <- sources[at, ]
  rownames(sources) <- NULL
  used <- sort(unique(sources$profile), method = "radix")
  list(
    sources = sources,
    profiles = sink$profiles[used],
    strict = !identical(mode, "non-strict")
  )
}

# Evidence of the whole call, under no source.
call_evidence <- function(...) {
  sink <- layer_sink_new()
  record_evidence(sink, NA_character_, ...)
  sink_evidence(sink, "strict")
}

combine_evidence <- function(parts) {
  parts <- Filter(Negate(is.null), parts)
  if (length(parts) == 0L) {
    return(NULL)
  }
  profiles <- unlist(unname(lapply(parts, `[[`, "profiles")), recursive = FALSE)
  list(
    sources = do.call(rbind, lapply(parts, `[[`, "sources")),
    profiles = profiles[!duplicated(names(profiles))],
    strict = all(vapply(parts, `[[`, logical(1L), "strict"))
  )
}

# ---- reading -----------------------------------------------------------------

# One set with every `stopped` written out as the stages it missed.
expand_stopped <- function(set) {
  at <- which(set$state == "stopped")
  if (length(at) == 0L) {
    return(set)
  }
  missed <- lapply(at, function(i) {
    from <- match(set$stage[i], check_source_stages)
    later <- check_source_stages[from:length(check_source_stages)]
    stage_evidence(later, "missed", set$reason[i])
  })
  do.call(join_evidence, c(list(lapply(set, `[`, -at)), missed))
}

# In non-strict mode the strict-only checks do not apply, to a source that was
# not read either. `rows` has a `stage`, a `state` and a `reason`.
exclude_strict_stages <- function(rows, strict) {
  if (strict) {
    return(rows)
  }
  at <- rows$stage %in% check_strict_stages & rows$state != "not-requested"
  rows$state[at] <- "excluded"
  rows$reason[at] <- "Strict mode only"
  rows
}

# Evidence as one row per piece: `source`, `stage`, `state` and `reason`.
# `stages` picks some of the stages.
evidence_rows <- function(evidence, stages = check_stage_names) {
  sets <- lapply(evidence$profiles, function(set) {
    set <- expand_stopped(set)
    lapply(set, `[`, set$stage %in% stages)
  })
  sets <- sets[evidence$sources$profile]
  n <- vapply(sets, function(set) length(set$stage), integer(1L))
  pick <- function(name) {
    as.character(unlist(lapply(sets, `[[`, name), use.names = FALSE))
  }
  data.frame(
    source = rep(as.character(evidence$sources$source), n),
    stage = pick("stage"),
    state = pick("state"),
    reason = pick("reason")
  )
}

# The four page-scope and lastmod checks have their evidence in `source_checks`
# (R/source-checks.R), whose documented rows stay as they are. The same rows as
# evidence. A blocked one repeats a source that stopped early, which `rows`
# has with the finding that stopped it.
source_check_evidence <- function(checks, rows) {
  if (is.null(checks)) {
    return(NULL)
  }
  states <- c(
    passed = "checked",
    fired = "checked",
    `not-applicable` = "excluded",
    `missing-context` = "missed",
    blocked = "missed"
  )
  out <- data.frame(
    source = checks$source,
    stage = check_stages$stage[match(checks$code, check_stages$code)],
    state = unname(states[checks$state]),
    reason = checks$reason
  )
  gaps <- rows[rows$state == "missed", ]
  known <- paste(out$source, out$stage) %in% paste(gaps$source, gaps$stage)
  # A child without a <loc> has no name here, and its index's name in `rows`. A
  # cycle leads to a sitemap that is read elsewhere in the run.
  known <- known |
    is.na(checks$source) |
    (!is.na(checks$reason) & checks$reason == "cycle")
  out[!(known & checks$state == "blocked"), ]
}

# ---- what a kind of document has ---------------------------------------------

evidence_local <- "Local file"
evidence_index <- "Not a sitemap index"
evidence_no_pages <- "No page URLs"
evidence_no_entries <- "No entries"
evidence_no_children <- "The index lists no sitemaps"
evidence_nested <- "The entries of nested indexes are not checked"
evidence_children <- "Not checked in index children"
evidence_members <- "Not checked in archive members"
evidence_in_members <- "Checked in each archive member"
evidence_hidden <- "Elements inside an XML entity are not read"
evidence_unread_member <- "A sitemap in the archive was not read"
evidence_unsafe_member <- "Unsafe archive member path"
evidence_unreadable <- "The file could not be read"
evidence_no_address <- "The index does not list an absolute URL"

# The file as a whole, up to knowing what kind of document it is. `end` is the
# code of the finding that ended the source, NULL for one that was read.
# `child` marks a sitemap an index lists.
opening_evidence <- function(
  is_local,
  gzip,
  end = NULL,
  child = FALSE,
  stop = "root"
) {
  # Only a local file is read as an archive, so a broken one may be one.
  broken <- identical(end, "UNSUPPORTED_MALFORMED_GZIP")
  join_evidence(
    checked_or_excluded("fetch", !is_local, evidence_local),
    checked_or_excluded("gzip", gzip, "Not compressed"),
    if (!(broken && is_local)) {
      stage_evidence("archive", "excluded", "Not an archive")
    },
    if (child) {
      stage_evidence("robots-sitemap", "missed", evidence_children)
    },
    if (broken || stop == "encoding") {
      stage_evidence(if (is_local) "archive" else "encoding", "stopped", end)
    } else {
      join_evidence(
        stage_evidence("encoding", "checked"),
        kind_evidence(end, child)
      )
    }
  )
}

# Telling a sitemap from another document. A source stops at the first question
# its kind leaves open: an HTML page has no sitemap root to look at.
kind_evidence <- function(end, child) {
  format <- stage_evidence("format", "checked")
  if (!is.null(end) && end %in% check_stage_codes("format")) {
    return(join_evidence(format, stage_evidence("root", "stopped", end)))
  }
  join_evidence(
    format,
    stage_evidence("root", "checked"),
    checked_or_excluded("feed-dialect", child, "Not listed by an index"),
    stage_evidence(
      "engine-format",
      if (is.null(end)) "checked" else "stopped",
      if (is.null(end)) NA_character_ else end
    )
  )
}

check_stage_codes <- function(stages) {
  check_stages$code[check_stages$stage %in% stages]
}

# The schema check of a document, from its schema_outcome().
schema_evidence <- function(outcome) {
  join_evidence(
    stage_evidence("namespace", "checked"),
    if (identical(outcome, "checked")) {
      stage_evidence("schema", "checked")
    } else {
      stage_evidence("schema", "missed", outcome)
    }
  )
}

# What the kind of a readable sitemap decides: "urlset", "feed" or "text". The
# schema check of a "urlset" records itself (schema_evidence()).
# `unread` is why the checks of a submitted text did not run on it, NULL for one
# that was submitted, whose text checks record themselves. `entries`
# is whether it lists anything.
document_evidence <- function(kind, unread = NULL, entries = TRUE) {
  xml <- identical(kind, "urlset")
  text <- identical(kind, "text")
  label <- if (text) "Text sitemap" else "Feed"
  schema <- c("namespace", "schema")
  join_evidence(
    if (!xml) stage_evidence(schema, "excluded", label),
    checked_or_excluded(
      "missing-loc",
      !text && entries,
      if (text) label else evidence_no_entries
    ),
    if (!text) {
      stage_evidence(
        check_stage_groups$text,
        "excluded",
        "Not a text sitemap"
      )
    } else if (!is.null(unread)) {
      stage_evidence(check_stage_groups$text, "missed", unread)
    },
    stage_evidence(check_stage_groups$index, "excluded", evidence_index)
  )
}

# A sitemap without entries, or a file that is none.
no_entries_evidence <- function(reason = "No URL entries") {
  stages <- c(
    check_stage_groups$url,
    "url-count",
    "priority",
    "changefreq",
    "tag-limits",
    "images",
    "video",
    "news",
    check_stage_groups$hreflang,
    check_stage_groups$robots,
    check_stage_groups$page
  )
  stage_evidence(stages, "excluded", reason)
}

# The uncompressed size of a document that was read, of any kind.
size_evidence <- function(limits = protocol_limits()) {
  limit_evidence("size", limits$max_uncompressed_bytes)
}

# The values and limits of a document's entries. The validators of URLs and
# hreflang links note their own.
entry_evidence <- function(rows, limits = protocol_limits()) {
  has <- function(stage, applies, what) {
    checked_or_excluded(stage, applies, sprintf("No %s", what))
  }
  join_evidence(
    stage_evidence("tag-limits", "checked"),
    limit_evidence("url-count", limits$max_url_count),
    has("priority", !all(is.na(rows$priority)), "<priority> values"),
    has("changefreq", !all(is.na(rows$changefreq)), "<changefreq> values"),
    has("images", any(lengths(rows$images) > 0L), "image entries"),
    has("video", any(lengths(rows$video) > 0L), "video entries"),
    has("news", any(lengths(rows$news) > 0L), "news entries")
  )
}

# The URL rules, from how many of the locs each applies to.
url_evidence <- function(present, absolute, hosted) {
  join_evidence(
    checked_or_excluded("url-absolute", present, "No URLs"),
    checked_or_excluded("url-host", absolute, "No absolute URLs"),
    checked_or_excluded(
      c("url-length", "url-rules", "url-duplicate"),
      hosted,
      "No URLs with a host"
    )
  )
}

# The hreflang links of a document (hreflang_link_table()).
hreflang_link_evidence <- function(links) {
  if (length(links$entry) == 0L) {
    stages <- setdiff(
      check_stage_groups$hreflang,
      c("hreflang-graph", "hreflang-return")
    )
    return(stage_evidence(stages, "excluded", "No hreflang links"))
  }
  join_evidence(
    stage_evidence("hreflang-attributes", "checked"),
    checked_or_excluded(
      "hreflang-tokens",
      !all(is.na(links$hreflang)),
      "No hreflang values"
    ),
    checked_or_excluded(
      "hreflang-href",
      any(hreflang_has_href(links$href)),
      "No hreflang addresses"
    )
  )
}

# The graph of those links. A page outside the sitemap may link back, but the
# sitemap cannot say so. The same goes for one whose links were not all read, by
# its key in `open`, but that has evidence of its own (hidden_evidence()).
hreflang_graph_evidence <- function(graph, open = character()) {
  edges <- graph$edges
  if (nrow(edges) == 0L) {
    return(stage_evidence(
      c("hreflang-graph", "hreflang-return"),
      "excluded",
      "No hreflang links"
    ))
  }
  nodes <- graph$nodes
  outside <- nodes$url_key[nodes$node_kind == "external"]
  other <- edges$target_key[edges$source_key != edges$target_key]
  judged <- other[!other %in% c(outside, open)]
  join_evidence(
    stage_evidence("hreflang-graph", "checked"),
    if (length(other) == 0L) {
      stage_evidence("hreflang-return", "excluded", "No links to other pages")
    },
    if (length(judged) > 0L) {
      stage_evidence("hreflang-return", "checked")
    },
    if (any(other %in% outside)) {
      stage_evidence(
        "hreflang-return",
        "missed",
        "Links to pages outside the sitemap"
      )
    }
  )
}

# A submitted text sitemap. `lines` and `urls` say whether it has any, and
# `address` is what validate_loc_urls() noted. The scope of its URLs has
# evidence in `source_checks`.
text_evidence <- function(lines, urls, address, limits = protocol_limits()) {
  text <- "Text sitemap"
  size <- address$stage == "url-length"
  join_evidence(
    document_evidence("text"),
    checked_or_excluded("text-blank", lines, "No lines"),
    lapply(address, `[`, !size),
    stage_evidence("text-length", address$state[size], address$reason[size]),
    stage_evidence(
      "url-length",
      "excluded",
      "Text sitemap, see PROTOCOL_TEXT_URL_TOO_LONG"
    ),
    if (urls) {
      limit_evidence("url-count", limits$max_url_count)
    } else {
      stage_evidence("url-count", "excluded", "No URLs")
    },
    stage_evidence(
      c(
        "priority",
        "changefreq",
        "tag-limits",
        "images",
        "video",
        "news",
        check_stage_groups$hreflang
      ),
      "excluded",
      text
    )
  )
}

# ---- sources that ended early ------------------------------------------------

# Name the finding that ended the source in hand, for its opening evidence.
record_end <- function(sink, code) {
  if (!is.null(sink)) {
    sink$end <- code
  }
  invisible(NULL)
}

# Record the opening evidence of a source once its branch is done. An archive
# records its own (archive_evidence()). What a server cut off a gzip stream that
# is corrupt shows as the corruption.
record_opening <- function(src) {
  if (!is.null(src$archive)) {
    return(invisible(NULL))
  }
  sink <- src$layer_sink
  inflated <- !identical(src$decoded$failure, "malformed-gzip")
  cut <- inflated && isTRUE(src$meta$status == 206L)
  record_evidence(
    sink,
    src$base,
    opening_evidence(src$is_local, src$decoded$gzip, sink$end),
    if (cut) cut_evidence(index = isTRUE(sink$index))
  )
}

# A source that raised a condition. How far it got is not known in detail, so it
# counts as stopped as early as the condition allows.
failed_source_evidence <- function(code, is_local) {
  if (is_local) {
    return(join_evidence(
      stage_evidence(c("fetch", "robots-sitemap"), "excluded", evidence_local),
      stage_evidence("gzip", "stopped", code)
    ))
  }
  if (code %in% check_stage_codes("fetch")) {
    return(stage_evidence("fetch", "stopped", code))
  }
  join_evidence(
    stage_evidence("fetch", "checked"),
    stage_evidence("robots-sitemap", "stopped", code)
  )
}

# ---- archives ----------------------------------------------------------------

# What the members of an archive say about its checks, from their records
# (archive_member(), R/parse-archive.R).
archive_member_facts <- function(members) {
  has <- function(name, value) {
    vapply(members, function(m) identical(m[[name]], value), logical(1L))
  }
  read <- has("outcome", "read")
  feed <- !read & has("format", "feed")
  sitemap <- !read & has("maybe_xml_sitemap", TRUE)
  unlooked <- has("encoding", NULL)
  # Text under a sitemap's name. Text under another, a README, is no sitemap.
  list_unread <- has("outcome", "skipped") & has("format", "text") & !unlooked
  list(
    read = any(read),
    skipped = !all(read),
    looked = !all(unlooked),
    feed = any(feed),
    text = any(list_unread),
    index = any(!read & has("format", "xml-sitemapindex")),
    # A sitemap the reader did not read.
    sitemap = any(sitemap),
    # The encoding is looked at only in members named .xml or .txt.
    encoding_unread = any((sitemap | feed) & unlooked)
  )
}

# An archive that was extracted, as the file it is: it has no entries, and its
# members speak for theirs. One that was read has evidence of its own
# (record_read_members()), and so has one that ended early
# (record_member_ends()).
archive_evidence <- function(members) {
  seen <- archive_member_facts(members)
  none <- "No sitemap in the archive"
  kind <- c("root", "engine-format")
  inside <- if (seen$read) evidence_in_members else none
  join_evidence(
    opening_evidence_archive(),
    if (seen$looked) {
      stage_evidence(c("encoding", "format"), "checked")
    } else if (!seen$encoding_unread) {
      stage_evidence(c("encoding", "format"), "excluded", none)
    },
    if (seen$encoding_unread) {
      stage_evidence("encoding", "missed", evidence_unread_member)
    },
    if (length(archive_sized_members(members)) > 0L) {
      size_evidence()
    } else {
      stage_evidence("size", "excluded", none)
    },
    if (seen$read) {
      own <- c(kind, "url-scope", check_stage_lastmod)
      stage_evidence(own, "excluded", inside)
    },
    # A member the extractor passed over is not shown to be anything.
    if (seen$skipped) {
      reason <- "Archive members were skipped"
      stage_evidence(c("format", kind), "missed", reason)
    },
    if (seen$feed) unread_feed_evidence(),
    if (seen$text) unread_text_evidence(),
    stage_evidence(
      c(
        "feed-dialect",
        "namespace",
        "schema",
        "missing-loc",
        check_stage_groups$text,
        check_stage_groups$index
      ),
      "excluded",
      inside
    ),
    no_entries_evidence(inside)
  )
}

# A member that was read, as the file it is. Its rows note the rest
# (validate_protocol()), and the lines of a text file all of it
# (validate_text_lines()).
read_member_evidence <- function(member) {
  join_evidence(
    opening_evidence_member(member$gzip),
    stage_evidence(
      c("encoding", "format", "root", "engine-format"),
      "checked"
    ),
    stage_evidence("feed-dialect", "excluded", "Not listed by an index"),
    size_evidence(),
    if (member$kind != "text") {
      document_evidence(member$kind, evidence_members, member$has_entries)
    },
    if (member$kind == "urlset") {
      schema_evidence(schema_outcome(member$schema))
    }
  )
}

record_read_members <- function(sink, members, base) {
  for (member in archive_members_with(members, "read")) {
    ref <- archive_member_ref(base, member$ref)
    record_evidence(sink, ref, read_member_evidence(member))
    if (!is.null(member$missing_locs)) {
      record_lost_entries(sink, ref, member$missing_locs)
    }
  }
}

opening_evidence_archive <- function() {
  join_evidence(
    stage_evidence(c("fetch", "robots-sitemap"), "excluded", evidence_local),
    stage_evidence(c("gzip", "archive"), "checked")
  )
}

# The same for a member of it, which may be compressed once more. `gzip` is NA,
# for a `reason`, where that is not known.
opening_evidence_member <- function(gzip, reason = NA_character_) {
  join_evidence(
    stage_evidence(c("fetch", "robots-sitemap"), "excluded", evidence_local),
    if (is.na(gzip)) {
      stage_evidence("gzip", "missed", reason)
    } else {
      checked_or_excluded("gzip", gzip, "Not compressed")
    },
    stage_evidence("archive", "excluded", "Not an archive")
  )
}

# A feed is no sitemap the extractor reads, but it lists pages all the same.
unread_feed_evidence <- function() {
  has <- c(
    "missing-loc",
    check_entry_address,
    check_stage_lastmod,
    "url-count",
    "tag-limits"
  )
  none <- c(
    "namespace",
    "schema",
    check_stage_groups$text,
    check_stage_groups$index,
    "priority",
    "changefreq",
    "images",
    "video",
    "news",
    check_stage_groups$hreflang
  )
  join_evidence(
    stage_evidence(has, "missed", "A feed in the archive was not read"),
    stage_evidence(none, "excluded", "Feed")
  )
}

# A text sitemap named .xml, which the extractor does not read (#99).
unread_text_evidence <- function() {
  stage_evidence(
    c(check_entry_address, "url-count", check_stage_groups$text),
    "missed",
    "A text file named .xml in the archive was not read"
  )
}

# The members that were not read, each under its own name.
record_member_ends <- function(sink, members, base) {
  record <- function(member, ...) {
    record_evidence(sink, archive_member_ref(base, member$ref), ...)
  }
  for (member in archive_members_with(members, "malformed-gzip")) {
    code <- "UNSUPPORTED_MALFORMED_GZIP"
    record(member, failed_source_evidence(code, is_local = TRUE))
  }
  # Members whose bytes were not looked at.
  closed <- c(
    "unsafe-name" = evidence_unsafe_member,
    "undecodable-name" = "UNSUPPORTED_MALFORMED_ARCHIVE",
    "sparse-unreadable" = "UNSUPPORTED_FORMAT"
  )
  for (member in archive_members_with(members, names(closed))) {
    reason <- closed[[member$outcome]]
    record(
      member,
      opening_evidence_member(NA, reason),
      stage_evidence("encoding", "stopped", reason)
    )
  }
  broken <- c("not-well-formed", "undecodable-text")
  for (member in archive_members_with(members, broken)) {
    record(
      member,
      opening_evidence_member(member$gzip),
      stage_evidence(c("encoding", "format"), "checked"),
      stage_evidence("root", "stopped", "UNSUPPORTED_FORMAT")
    )
  }
  seen <- archive_member_facts(members)
  if (seen$sitemap) {
    missed <- stage_evidence("namespace", "stopped", evidence_unread_member)
    record_evidence(sink, base, missed)
  }
  if (seen$index) {
    # The sitemaps it lists may well be on a server.
    reason <- "A sitemap index in the archive was not read"
    record_evidence(sink, base, stage_evidence("fetch", "stopped", reason))
  }
}

# ---- indexes -----------------------------------------------------------------

# A sitemap index as a document of its own. Its `<loc>` rules note themselves.
index_document_evidence <- function() {
  join_evidence(
    stage_evidence(
      c(
        "url-count",
        "priority",
        "changefreq",
        "images",
        "video",
        "news",
        check_stage_groups$hreflang,
        check_stage_groups$robots,
        check_stage_groups$page
      ),
      "excluded",
      source_check_index_reason
    ),
    stage_evidence(check_stage_groups$text, "excluded", "Not a text sitemap"),
    stage_evidence(
      "tag-limits",
      "missed",
      "Not checked on sitemap indexes"
    )
  )
}

# Record a submitted index: its own document, and the sitemaps it lists. `ex` is
# expand_index()'s result, NULL for an offline call, which does not expand it.
record_index_evidence <- function(
  sink,
  base,
  children,
  ex = NULL,
  is_local = TRUE
) {
  if (is.null(sink)) {
    return(invisible(NULL))
  }
  stages <- check_stage_groups$index
  sink$index <- TRUE
  record_evidence(sink, base, index_document_evidence())
  if (nrow(children) == 0L) {
    none <- stage_evidence(stages, "excluded", evidence_no_children)
    record_evidence(sink, base, none)
    return(invisible(NULL))
  }
  if (is.null(ex)) {
    code <- "INDEX_CHILDREN_NOT_READ"
    record_evidence(sink, base, stage_evidence("fetch", "stopped", code))
    record_evidence(sink, base, stage_evidence("index-size", "checked"))
    return(invisible(NULL))
  }
  record_evidence(sink, base, expansion_evidence(children, ex, is_local))
  record_child_evidence(sink, ex, base)
  if (!is.null(ex$children_left)) {
    record_evidence(
      sink,
      index_budget_subject_ref(base),
      stage_evidence("fetch", "stopped", ex$children_left)
    )
  }
  for (document in ex$missing_locs) {
    record_lost_entries(sink, document$url, document$entries)
  }
}

# The outcomes that show that the sitemap behind a child was looked at.
index_followed_kinds <- c("accepted", "nested", "cycle", "url-budget")

# Whether a sitemap may be listed by an index depends on the address of the
# index, which one in a file does not say.
expansion_evidence <- function(children, ex, is_local) {
  kinds <- outcome_field(ex$outcomes, "kind")
  absolute <- vapply(children$loc, index_child_absolute, logical(1L))
  join_evidence(
    index_children_evidence(any(kinds %in% index_followed_kinds)),
    traversal_evidence(ex$limits),
    if (is_local && any(absolute)) {
      stage_evidence("index-scope", "missed", "No sitemap origin")
    } else {
      checked_or_excluded("index-scope", any(absolute), "No absolute URLs")
    }
  )
}

index_children_evidence <- function(followed) {
  if (followed) {
    return(stage_evidence("index-children", "checked"))
  }
  reason <- "None of the sitemaps of an index was read"
  stage_evidence("index-children", "missed", reason)
}

# The limits every index with children was held to.
traversal_evidence <- function(limits) {
  join_evidence(
    stage_evidence("index-size", "checked"),
    limit_evidence("index-sitemap-budget", limits$max_total_sitemaps),
    limit_evidence("index-url-budget", limits$max_total_urls)
  )
}

# Record every sitemap below the index, from what happened to it. Children that
# fared alike share their evidence, so it is worked out once for each case.
record_child_evidence <- function(sink, ex, base) {
  kinds <- outcome_field(ex$outcomes, "kind")
  # A cycle leads to a sitemap that is read elsewhere in the run. The index's
  # own evidence says that entries are hidden (hidden_evidence()). Too many
  # entries keep nothing from being checked.
  none <- c("cycle", "hidden-loc", "too-many-entries")
  outcomes <- ex$outcomes[!kinds %in% none]
  if (length(outcomes) == 0L) {
    return(invisible(NULL))
  }
  parents <- outcome_field(ex$outcomes, "parent")
  url <- outcome_url(outcomes)
  # A detail the outcome does not have is NA.
  is <- function(name, value) {
    detail <- outcome_detail(outcomes, name)
    !is.na(detail) & detail == value
  }
  cases <- data.frame(
    kind = outcome_field(outcomes, "kind"),
    gzip = is("gzip", TRUE) | is("compressed", TRUE),
    cut = is("cut", TRUE),
    document = as.character(outcome_detail(outcomes, "document")),
    schema = as.character(outcome_detail(outcomes, "schema")),
    empty = is("page_count", 0L),
    lost = is("lines_lost", TRUE),
    absolute = unname(vapply(url, index_child_absolute, logical(1L))),
    followed = url %in% parents[kinds %in% index_followed_kinds]
  )
  source <- vapply(outcomes, index_outcome_subject, character(1L))
  limit <- cases$kind %in% c("child-cap", "sitemap-budget")
  source[limit] <- index_budget_subject_ref(base)
  no_loc <- cases$kind == "missing-loc"
  source[no_loc] <- outcome_field(outcomes, "parent")[no_loc]
  for (at in split(seq_along(source), do.call(paste, cases))) {
    case <- as.list(cases[at[[1L]], ])
    record_evidence(sink, source[at], child_evidence(case, ex$limits))
  }
}

# One child, by the facts above.
child_evidence <- function(case, limits) {
  kind <- case$kind
  code <- index_outcome_rules$code[match(kind, index_outcome_rules$kind)]
  if (kind %in% c("accepted", "nested", "url-budget")) {
    return(read_child_evidence(case, code, limits))
  }
  if (identical(kind, "unparseable")) {
    return(join_evidence(
      stage_evidence("fetch", "checked"),
      stage_evidence("robots-sitemap", "missed", evidence_children),
      stage_evidence("gzip", "stopped", evidence_unreadable)
    ))
  }
  if (identical(kind, "missing-loc")) {
    code <- "PROTOCOL_LOC_MISSING"
  } else if (
    startsWith(code, "FETCH_") && !case$absolute && kind != "refused"
  ) {
    code <- evidence_no_address
  }
  if (!startsWith(code, "UNSUPPORTED_")) {
    return(stage_evidence("fetch", "stopped", code))
  }
  opening <- if (kind == "undecodable-text") "encoding" else "root"
  opening_evidence(FALSE, case$gzip, code, child = TRUE, stop = opening)
}

# A child that was read, `code` being that of the budget it did not fit.
read_child_evidence <- function(case, code, limits) {
  join_evidence(
    opening_evidence(FALSE, case$gzip, child = TRUE),
    if (case$cut) cut_evidence(index = case$kind == "nested"),
    if (case$kind != "url-budget") size_evidence(),
    if (!is.na(case$schema)) schema_evidence(case$schema),
    switch(
      case$kind,
      accepted = accepted_child_evidence(case$document, case$empty, case$lost),
      nested = nested_index_evidence(case$empty, case$followed, limits),
      # Its document was looked at, and none of its entries.
      `url-budget` = stage_evidence(
        if (is.na(case$schema)) "namespace" else "missing-loc",
        "stopped",
        code
      )
    )
  )
}

accepted_child_evidence <- function(document, empty, lost) {
  join_evidence(
    document_evidence(document, unread = evidence_children, entries = !empty),
    if (empty) no_entries_evidence(),
    if (lost) lost_lines_evidence()
  )
}

# Entries whose address, or all of whose content, was not read
# (R/missing-loc.R): a second <loc>, and an element that looks like an entry and
# is none, such as one outside the sitemap namespace.
# In an index that is a sitemap nobody fetched.
lost_entry_evidence <- function(entries) {
  hidden <- !is.na(entries$hidden)
  join_evidence(
    lost_loc_evidence(entries[!hidden, , drop = FALSE]),
    if (any(hidden)) hidden_evidence(entries[hidden, , drop = FALSE])
  )
}

# Record them for `source`. The page scope and lastmod checks have a record of
# their own, by source (block_hidden_checks()).
record_lost_entries <- function(sink, source, entries) {
  if (is.null(sink)) {
    return(invisible(NULL))
  }
  record_evidence(sink, source, lost_entry_evidence(entries))
  if (!all(is.na(entries$hidden))) {
    address <- any(entries$hides_loc) || isTRUE(sink$hidden[[source]])
    assign(source, address, envir = sink$hidden)
  }
  invisible(NULL)
}

# What needs the fields of an entry: all of it for a `<url>`, the date alone for
# a sitemap of an index and an entry of a feed.
entry_field_stages <- function(tag) {
  if (tag != "url") {
    return(check_stage_lastmod)
  }
  c(
    check_stage_lastmod,
    "priority",
    "changefreq",
    "tag-limits",
    "images",
    "video",
    "news",
    check_stage_groups$hreflang,
    "page-hreflang"
  )
}

# What is inside an XML entity: a whole entry, a `<loc>`, other fields alone, or
# a part of an address.
hidden_evidence <- function(entries) {
  reason <- evidence_hidden
  tag <- entries$tag[[1L]]
  if (tag == "sitemap" && any(entries$hides_loc)) {
    return(stage_evidence("fetch", "stopped", reason))
  }
  stages <- c(
    if (anyNA(entries$within)) entry_field_stages(tag),
    if (anyNA(entries$entry)) "url-count",
    if (any(entries$hides_loc)) c(check_entry_address, "missing-loc")
  )
  stage_evidence(stages, "missed", reason)
}

lost_loc_evidence <- function(entries) {
  child <- entries$tag == "sitemap"
  join_evidence(
    lost_child_evidence(entries[child, , drop = FALSE]),
    lost_page_evidence(entries[!child, , drop = FALSE])
  )
}

lost_loc_codes <- function(entries) {
  c(
    if (anyNA(entries$entry)) "PROTOCOL_LOC_MISSING",
    if (!all(is.na(entries$lost))) "PROTOCOL_LOC_MULTIPLE"
  )
}

lost_child_evidence <- function(entries) {
  codes <- lost_loc_codes(entries)
  parts <- lapply(codes, function(x) stage_evidence("fetch", "stopped", x))
  if (length(parts) > 0L) do.call(join_evidence, parts)
}

lost_page_evidence <- function(entries) {
  codes <- lost_loc_codes(entries)
  if (length(codes) == 0L) {
    return(NULL)
  }
  address <- check_entry_address
  fields <- c("url-count", entry_field_stages(entries$tag[[1L]]))
  join_evidence(
    stage_evidence(address, "missed", codes[[1L]]),
    if (length(codes) > 1L) stage_evidence(address, "missed", codes[[2L]]),
    if (codes[[1L]] == "PROTOCOL_LOC_MISSING") {
      stage_evidence(fields, "missed", codes[[1L]])
    }
  )
}

# A response with only a range of the file (HTTP 206). What is not there may be
# anything, in an index even sitemaps to fetch.
cut_evidence <- function(index) {
  reason <- "The server sent only part of the file"
  stage_evidence(if (index) "fetch" else "encoding", "stopped", reason)
}

# Lines of a text sitemap that are not valid UTF-8 are never read as URLs.
# A submitted text sitemap has no `url-length` of its own to miss.
lost_lines_evidence <- function(submitted = FALSE) {
  stage_evidence(
    c(
      setdiff(check_stage_groups$url, if (submitted) "url-length"),
      "text-length",
      "url-scope",
      "url-count",
      check_stage_groups$robots,
      check_stage_groups$page
    ),
    "missed",
    "Lines that are not valid UTF-8"
  )
}

# An index listed by another one. Only its entries without a loc are looked at.
# `followed` is whether any sitemap it lists was looked at.
nested_index_evidence <- function(empty, followed, limits) {
  index <- check_stage_groups$index
  join_evidence(
    if (empty) {
      stage_evidence(index, "excluded", evidence_no_children)
    } else {
      join_evidence(
        traversal_evidence(limits),
        index_children_evidence(followed),
        stage_evidence("index-scope", "missed", evidence_nested)
      )
    },
    checked_or_excluded("missing-loc", !empty, evidence_no_entries),
    if (empty) {
      stage_evidence(check_stage_groups$url, "excluded", evidence_no_entries)
    } else {
      stage_evidence(check_stage_groups$url, "missed", evidence_nested)
    },
    index_document_evidence()
  )
}

# ---- robots and pages --------------------------------------------------------

# What `make` says of each of `each`, the facts of one source: under the ruleset
# that names them, or under all where there is one.
record_robots_evidence <- function(sink, source, each, make) {
  for (i in seq_along(each)) {
    record_evidence(sink, source, make(each[[i]]), ruleset = names(each)[i])
  }
}

# The URLs one source lists, against robots.txt. `facts` is
# robots_evaluate_facts()'s result.
robots_evidence <- function(locs, facts) {
  stages <- check_stage_groups$robots
  if (length(robots_testable_locs(locs)) == 0L) {
    return(stage_evidence(stages, "excluded", evidence_no_pages))
  }
  allowed <- facts$view$allowed
  if (!robots_facts_consultable(facts) || length(allowed) == 0L) {
    return(stage_evidence(stages, "missed", robots_no_answer(facts)))
  }
  join_evidence(
    if (isTRUE(facts$unasked)) {
      stage_evidence(stages, "missed", robots_no_answer(facts))
    },
    stage_evidence("robots-read", "checked"),
    if (!all(is.na(allowed))) stage_evidence("robots-rules", "checked"),
    if (anyNA(allowed)) {
      stage_evidence("robots-rules", "missed", "ROBOTS_INDETERMINATE")
    }
  )
}

evidence_no_robotstxtr <- function() {
  sprintf("Needs %s: %s", robotstxtr_needed, robotstxtr_install_hint())
}

# Why `facts` has no decision on a URL.
robots_no_answer <- function(facts) {
  if (isTRUE(facts$unasked)) {
    return(evidence_no_robotstxtr())
  }
  "robotstxtr gave no answer"
}

# The sitemap's own URL, against robots.txt.
robots_sitemap_evidence <- function(url, facts) {
  if (length(robots_testable_locs(url)) == 0L) {
    return(stage_evidence("robots-sitemap", "excluded", evidence_local))
  }
  allowed <- facts$view$allowed
  if (!robots_facts_consultable(facts) || length(allowed) == 0L) {
    return(stage_evidence("robots-sitemap", "missed", robots_no_answer(facts)))
  }
  if (all(is.na(allowed))) {
    reason <- sprintf(
      "robots.txt gave no decision (%s)",
      robots_undecided_because(facts$view)[[1L]]
    )
    return(stage_evidence("robots-sitemap", "missed", reason))
  }
  stage_evidence("robots-sitemap", "checked")
}

# What page inspection learned from the pages of each sitemap. `run` is
# page_inspection_run()'s, `subjects` the URLs with the sitemap that lists them.
page_evidence <- function(run, subjects) {
  sink <- layer_sink_new()
  stages <- check_stage_groups$page
  if (length(run$artifacts) == 0L && nrow(run$unread) == 0L) {
    none <- stage_evidence(stages, "excluded", evidence_no_pages)
    return(call_evidence(none))
  }
  declares <- lengths(subjects$alt) > 0L
  declares[declares] <- lengths(Map(
    page_hreflang_declared_set,
    subjects$alt[declares],
    subjects$loc[declares]
  )) >
    0L
  for (reason in unique(run$unread$reason)) {
    unread <- subjects$loc %in% run$unread$loc[run$unread$reason == reason]
    for (declared in c(TRUE, FALSE)) {
      record_evidence(
        sink,
        unique(subjects$base[unread & declares == declared]),
        page_missed_evidence(stages, reason, declared)
      )
    }
  }
  advertised <- lapply(run$artifacts, `[[`, "advertised")
  owner <- rep(seq_along(advertised), lengths(advertised))
  page <- owner[match(subjects$loc, unlist(advertised))]
  # One group per page and the sitemap that lists it.
  known <- which(!is.na(page))
  groups <- split(known, combination_id(page[known], subjects$base[known]))
  for (at in unname(groups)) {
    record_evidence(
      sink,
      subjects$base[[at[[1L]]]],
      page_artifact_evidence(
        run$artifacts[[page[[at[[1L]]]]]]$artifact,
        any(declares[at])
      )
    )
  }
  # Neither inspected nor left out: no URL of these can be a page.
  recorded <- unlist(lapply(sink_records(sink), `[[`, "source"))
  record_evidence(
    sink,
    setdiff(subjects$base, recorded),
    stage_evidence(stages, "excluded", evidence_no_pages)
  )
  sink_evidence(sink, "strict")
}

page_no_hreflang_evidence <- function() {
  reason <- "No hreflang links in the sitemap"
  stage_evidence("page-hreflang", "excluded", reason)
}

# A page that was not read. `stages` missed it, but without hreflang links in
# the sitemap (`declared`) there was nothing to compare.
page_missed_evidence <- function(stages, reason, declared) {
  if (declared) {
    return(stage_evidence(stages, "missed", reason))
  }
  join_evidence(
    stage_evidence(setdiff(stages, "page-hreflang"), "missed", reason),
    page_no_hreflang_evidence()
  )
}

page_meta_evidence <- function(art, html, cut = NULL) {
  stage <- "page-meta-robots"
  meta <- length(page_meta_robots_facts(art$body)) > 0L
  if (!meta && !html) {
    return(stage_evidence(stage, "excluded", page_evidence_other))
  }
  join_evidence(
    if (meta || is.null(cut)) stage_evidence(stage, "checked"),
    # The rest of the page may have more of them.
    if (!is.null(cut)) stage_evidence(stage, "missed", cut)
  )
}

# One page. `declared` is whether the sitemap gives it hreflang links.
page_artifact_evidence <- function(art, declared) {
  stages <- check_stage_groups$page
  if (!art$outcome %in% c("usable_body", "partial")) {
    code <- page_outcome_code(art)
    reason <- if (is.na(code)) "The page has no body" else code
    if (!identical(art$outcome, "http_status")) {
      return(page_missed_evidence(stages, reason, declared))
    }
    return(join_evidence(
      stage_evidence("page-fetch", "checked"),
      page_missed_evidence(setdiff(stages, "page-fetch"), reason, declared)
    ))
  }
  html <- page_content_is_html(art)
  cut <- page_cut_reason(art)
  # What is absent from a part may be in the rest.
  seen <- function(facts) {
    absent <- !is.null(cut) && identical(facts$status, "absent")
    if (absent) "unknown" else facts$status
  }
  join_evidence(
    stage_evidence(c("page-fetch", "page-xrobots"), "checked"),
    page_canonical_evidence(seen(page_canonical_extract(art)), cut),
    page_meta_evidence(art, html, cut),
    page_hreflang_evidence(seen(page_hreflang_extract(art)), declared, cut)
  )
}

page_evidence_cut <- "The page was cut off at the size limit"
page_evidence_other <- "Not an HTML page"

# Why the end of a page was not read, NULL for a whole one.
page_cut_reason <- function(art) {
  if (identical(art$outcome, "partial")) {
    return(page_evidence_cut)
  }
  if (isTRUE(page_terminal_status(art) == 206L)) {
    return("The server sent only part of the page")
  }
  NULL
}

# `cut` is page_cut_reason()'s: one canonical link proves that the page has one,
# but the rest of it may have others.
page_canonical_evidence <- function(status, cut = NULL) {
  target <- "page-canonical-target"
  both <- c("page-canonical", target)
  switch(
    status,
    observed = join_evidence(
      stage_evidence(both, "checked"),
      if (!is.null(cut)) stage_evidence(target, "missed", cut)
    ),
    absent = join_evidence(
      stage_evidence("page-canonical", "checked"),
      stage_evidence(target, "excluded", "No canonical link on the page")
    ),
    unknown = stage_evidence(both, "missed", cut),
    stage_evidence(both, "excluded", page_evidence_other)
  )
}

page_hreflang_evidence <- function(status, declared, cut = NULL) {
  if (!declared) {
    return(page_no_hreflang_evidence())
  }
  switch(
    status,
    observed = stage_evidence("page-hreflang", "checked"),
    unknown = stage_evidence("page-hreflang", "missed", cut),
    absent = stage_evidence(
      "page-hreflang",
      "excluded",
      "No hreflang links on the page"
    ),
    stage_evidence("page-hreflang", "excluded", page_evidence_other)
  )
}

# ---- the call ----------------------------------------------------------------

# Add evidence to the manifest of a finished table, under every ruleset.
add_call_evidence <- function(findings, evidence) {
  manifest <- findings_manifest(findings)
  if (is.null(manifest)) {
    return(findings)
  }
  for (name in names(manifest$rulesets)) {
    manifest$rulesets[[name]]$evidence <- combine_evidence(
      list(manifest$rulesets[[name]]$evidence, evidence)
    )
  }
  attr(findings, "run_manifest") <- manifest
  findings
}

# The optional stages, in a call that left them out. `robots` and `pages` say
# whether the call asked for them, `root` whether it started from a site root.
# The reason is the call that adds the stage, the same in an audit and in a
# validation: an audit can add most of them. A robots.txt check that was asked
# for is `skipped` without a robotstxtr that can make it.
option_evidence <- function(robots, pages, root, skipped = FALSE) {
  not_asked <- function(stages, how) {
    stage_evidence(stages, "not-requested", how)
  }
  join_evidence(
    if (!robots || skipped) {
      not_asked(
        c("robots-sitemap", check_stage_groups$robots),
        if (skipped) {
          evidence_no_robotstxtr()
        } else {
          audit_checks_call("robots")
        }
      )
    },
    if (!pages) {
      not_asked(
        check_stage_groups$page,
        "validate_sitemap(inspect_pages = TRUE)"
      )
    },
    if (!root) {
      not_asked("discovery", "audit_sitemap(from = \"root\")")
    },
    if (is.finite(findings_per_code_cap())) {
      stage_evidence("report", "checked")
    } else {
      not_asked("report", "No limit is set")
    }
  )
}

# ---- discovery ---------------------------------------------------------------

# What root discovery checked itself. `robots` is what became of robots.txt:
# "read" for one that was read or supplied, "cut" for one the server sent only
# part of, "absent", "failed", or "off" for a call that did not look at it, and
# also "skipped" if it names a sitemap by an unusable URL. If it was not read in
# full, it may name sitemaps the run knows nothing of. `declared` is whether it
# names a usable one, and `rejected` the declared sitemaps that were not read,
# with the `codes` of their findings. `unanswered` are the usual addresses that
# gave no answer, so there may be a sitemap there. `unread` is the code of the
# finding that says why nothing was read, if there is one.
discovery_evidence <- function(
  origin,
  robots,
  declared,
  full,
  empty,
  rejected,
  codes,
  unanswered = character(0),
  unread = NULL
) {
  sink <- layer_sink_new()
  record <- function(source, ...) record_evidence(sink, source, ...)
  gaps <- c(
    cut = "The server sent only part of robots.txt",
    failed = "robots.txt could not be read",
    skipped = "robots.txt names a sitemap by an unusable URL"
  )
  gaps <- c(
    unname(gaps[names(gaps) %in% robots]),
    if (full) "Discovery reached its limit of candidates"
  )
  none <- "robots.txt names no sitemap"
  record(
    NA_character_,
    switch(
      robots[[1L]],
      off = stage_evidence(
        "discovery",
        "not-requested",
        "audit_sitemap(use_robots = TRUE)"
      ),
      absent = stage_evidence("discovery", "excluded", "No robots.txt"),
      failed = NULL,
      if (declared || length(gaps) == 0L) {
        checked_or_excluded("discovery", declared, none)
      }
    )
  )
  for (gap in gaps) {
    record(NA_character_, stage_evidence("discovery", "missed", gap))
    record(origin, stage_evidence("fetch", "stopped", gap))
  }
  if (empty) {
    why <- if (is.null(unread)) "No sitemap was found" else unread
    record(origin, stage_evidence("fetch", "stopped", why))
  }
  for (i in seq_along(rejected)) {
    record(rejected[[i]], stage_evidence("fetch", "stopped", codes[[i]]))
  }
  reason <- "A usual sitemap address gave no answer that can be read"
  record(unanswered, stage_evidence("fetch", "stopped", reason))
  sink_evidence(sink, "strict")
}
