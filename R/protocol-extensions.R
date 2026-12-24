# The extension rules (D.4) read the `images`/`video`/`news` list-columns,
# whose entries are `xml2::as_list()` conversions of the extension elements
# (child text in `[[1]]`, repeated children as repeated names, XML attributes as
# R attributes). Only the value/cap rules XSD cannot express are checked here:
# per-`<url>` image count, per-file news count, the bounded `<video:*>`
# optionals (duration/rating/tag-count/description/enums/relationship), and the
# `<news:language>`/`<news:publication_date>` value formats. Required-child
# presence and structural one-of constraints remain the schema layer's job.

# --- Extension field rules (D.4): image / video / news ---------------------

# Fixed value ranges for the bounded `<video:*>` optionals (sitemap-spec.md
# §5.3). These are value constraints, not size limits (cf. the priority range
# and changefreq enum), so unlike the per-extension count caps in
# `protocol_limits()` they are not configurable.
protocol_video_duration_range <- c(1L, 28800L)
protocol_video_rating_range <- c(0, 5)
protocol_video_description_max <- 2048L
protocol_video_bool_values <- c("yes", "no")
protocol_video_rel_values <- c("allow", "deny")

# `<news:language>` exceptions: the two region-qualified codes Google accepts in
# addition to the bare ISO 639 2-/3-letter codes (sitemap-spec.md §5.2).
protocol_news_lang_exceptions <- c("zh-cn", "zh-tw")

# Read the trimmed text of an extension element's first `name` child, or `NA`
# when the child is absent or empty. Children of an `as_list()` element are
# named list members (namespace prefix stripped); a leaf's text sits in `[[1]]`.
ext_child_text <- function(el, name) {
  idx <- which(names(el) == name)
  if (length(idx) == 0L) {
    return(NA_character_)
  }
  child <- el[[idx[1]]]
  if (length(child) == 0L || !is.character(child[[1]])) {
    return(NA_character_)
  }
  trimws(child[[1]])
}

# How many `name` children the element has (repeated elements repeat the name).
ext_child_count <- function(el, name) sum(names(el) == name)

# TRUE when the element has at least one `name` child.
ext_has_child <- function(el, name) any(names(el) == name)

# An attribute of the element's first `name` child, or `NULL` when absent.
ext_child_attr <- function(el, name, attrname) {
  idx <- which(names(el) == name)
  if (length(idx) == 0L) {
    return(NULL)
  }
  attr(el[[idx[1]]], attrname, exact = TRUE)
}

# Findings on members of entries, one per element of `i` (ref
# `…#entry:i:kind:m`, e.g. `…#entry:3:video:1`).
extension_member_findings <- function(code, base, i, kind, m, message) {
  if (length(i) == 0L) {
    return(empty_findings())
  }
  build_findings(
    layer = "protocol",
    code = code,
    severity = "error",
    subject_type = "entry",
    subject_ref = protocol_ref_fragment(
      base,
      sprintf("#entry:%d:%s:%d", i, kind, m)
    ),
    message = message
  )
}

# `<news:language>` is valid when it is a bare ISO 639 2-/3-letter code or one
# of the region-qualified exceptions. (Case-sensitive: Google emits lowercase.)
news_language_ok <- function(lang) {
  grepl("^[a-z]{2,3}$", lang) || lang %in% protocol_news_lang_exceptions
}

# Value-rule violations for one `<news:news>` element, as a character vector of
# messages (empty = clean). Required-child presence is the schema layer's job;
# here only the value formats XSD cannot express are checked.
validate_news_element <- function(n) {
  msgs <- character(0)

  pub_idx <- which(names(n) == "publication")
  if (length(pub_idx) > 0L) {
    lang <- ext_child_text(n[[pub_idx[1]]], "language")
    if (!is.na(lang) && !news_language_ok(lang)) {
      msgs <- c(
        msgs,
        sprintf(
          "<news:language> '%s' is not a valid ISO 639 language code.",
          lang
        )
      )
    }
  }

  pdate <- ext_child_text(n, "publication_date")
  if (!is.na(pdate) && is.na(parse_lastmod(pdate))) {
    msgs <- c(
      msgs,
      sprintf(
        "<news:publication_date> '%s' is not a valid W3C date-time value.",
        pdate
      )
    )
  }

  msgs
}

# Value-rule violations for one `<video:video>` element, as a character vector
# of messages (empty = clean). Covers the bounded optionals (sitemap-spec.md
# §5.3) plus the content_loc/player_loc one-of rule. Required-child presence is
# structural and IS enforced by the schema layer; the one-of rule is NOT, and
# cannot be — it is not expressible in XSD 1.0 (see the note in
# inst/schemas/sitemap-video.xsd), which is why it lives here.
# `<video:duration>` must be an integer within the protocol range.
video_duration_msgs <- function(v) {
  dur <- ext_child_text(v, "duration")
  if (is.na(dur)) {
    return(character(0))
  }
  d <- suppressWarnings(as.numeric(dur))
  rng <- protocol_video_duration_range
  if (is.na(d) || d != round(d) || d < rng[1] || d > rng[2]) {
    return(sprintf(
      "<video:duration> '%s' must be an integer between %d and %d seconds.",
      dur,
      rng[1],
      rng[2]
    ))
  }
  character(0)
}

# `<video:rating>` must be a number within the protocol range.
video_rating_msgs <- function(v) {
  rat <- ext_child_text(v, "rating")
  if (is.na(rat)) {
    return(character(0))
  }
  r <- suppressWarnings(as.numeric(rat))
  rng <- protocol_video_rating_range
  if (is.na(r) || r < rng[1] || r > rng[2]) {
    return(sprintf(
      "<video:rating> '%s' must be a number between %.1f and %.1f.",
      rat,
      rng[1],
      rng[2]
    ))
  }
  character(0)
}

# Per-video `<video:tag>` count cap.
video_tag_count_msgs <- function(v, max_tags) {
  ntag <- ext_child_count(v, "tag")
  if (ntag > max_tags) {
    return(sprintf(
      "<video:tag> count %d exceeds the limit of %d per video.",
      ntag,
      max_tags
    ))
  }
  character(0)
}

# `<video:description>` length cap.
video_description_msgs <- function(v) {
  desc <- ext_child_text(v, "description")
  if (!is.na(desc) && nchar(desc) > protocol_video_description_max) {
    return(sprintf(
      "<video:description> is %d characters; the limit is %d.",
      nchar(desc),
      protocol_video_description_max
    ))
  }
  character(0)
}

# yes/no enum fields: family_friendly, requires_subscription, live.
video_enum_msgs <- function(v) {
  msgs <- character(0)
  for (enum in c("family_friendly", "requires_subscription", "live")) {
    val <- ext_child_text(v, enum)
    if (!is.na(val) && !val %in% protocol_video_bool_values) {
      msgs <- c(
        msgs,
        sprintf("<video:%s> '%s' must be 'yes' or 'no'.", enum, val)
      )
    }
  }
  msgs
}

# restriction/platform require a relationship="allow"|"deny" attribute.
video_relationship_msgs <- function(v) {
  msgs <- character(0)
  for (rel in c("restriction", "platform")) {
    if (ext_has_child(v, rel)) {
      a <- ext_child_attr(v, rel, "relationship")
      if (is.null(a) || !as.character(a) %in% protocol_video_rel_values) {
        msgs <- c(
          msgs,
          sprintf(
            '<video:%s> requires a relationship="allow" or "deny" attribute.',
            rel
          )
        )
      }
    }
  }
  msgs
}

# At least one of `<video:player_loc>` / `<video:content_loc>` must be present
# (sitemap-spec.md §5.3). Each is individually optional in the XSD — the
# alternation is not expressible in XSD 1.0 — so this is the only layer that
# can catch a `<video:video>` carrying neither.
video_one_of_loc_msgs <- function(v) {
  if (ext_has_child(v, "player_loc") || ext_has_child(v, "content_loc")) {
    return(character(0))
  }
  paste0(
    "<video:video> has neither <video:player_loc> nor <video:content_loc>; ",
    "at least one is required."
  )
}

validate_video_element <- function(v, max_tags) {
  c(
    video_one_of_loc_msgs(v),
    video_duration_msgs(v),
    video_rating_msgs(v),
    video_tag_count_msgs(v, max_tags),
    video_description_msgs(v),
    video_enum_msgs(v),
    video_relationship_msgs(v)
  )
}

# The entries `i`, each over the per-`<url>` image-count cap.
extension_image_findings <- function(images, base, i, limits) {
  entry_findings(
    "PROTOCOL_IMAGE_COUNT_EXCEEDED",
    "error",
    base,
    i,
    NA_character_,
    sprintf(
      "<url> has %d <image:image> entries; the limit is %d per URL.",
      lengths(images[i]),
      limits$max_images_per_url
    )
  )
}

# One finding per message `check` returns for a member of the entries' `kind`
# lists. `at` is the entry of each finding, for `bind_findings_at()`.
extension_field_findings <- function(members, code, base, kind, check) {
  sizes <- lengths(members)
  msgs <- lapply(do.call(c, unname(as.list(members[sizes > 0L]))), check)
  hits <- lengths(msgs)
  at <- rep(rep(seq_along(sizes), sizes), hits)
  m <- rep(sequence(sizes), hits)
  findings_at(
    at,
    extension_member_findings(code, base, at, kind, m, unlist(msgs))
  )
}

# Extension field/count rules over the `images`/`video`/`news` list-columns.
# Per-`<url>` image count and per-video/per-news value rules are entry-scoped;
# the news count is per-FILE and document-scoped. Returns a (possibly empty)
# protocol-findings tibble.
validate_extensions <- function(rows, base, limits) {
  crowded <- which(lengths(rows$images) > limits$max_images_per_url)
  video <- extension_field_findings(
    rows$video,
    "PROTOCOL_VIDEO_FIELD_INVALID",
    base,
    "video",
    function(v) validate_video_element(v, limits$max_video_tags)
  )
  news <- extension_field_findings(
    rows$news,
    "PROTOCOL_NEWS_FIELD_INVALID",
    base,
    "news",
    validate_news_element
  )
  images <- findings_at(
    crowded,
    extension_image_findings(rows$images, base, crowded, limits)
  )
  entries <- bind_findings_at(list(images, video, news))
  total_news <- sum(lengths(rows$news))
  if (total_news <= limits$max_news_per_file) {
    return(entries)
  }
  bind_findings(list(
    entries,
    document_findings(
      "PROTOCOL_NEWS_COUNT_EXCEEDED",
      "error",
      base,
      sprintf(
        "Sitemap has %d <news:news> entries; the limit is %d per file.",
        total_news,
        limits$max_news_per_file
      )
    )
  ))
}
