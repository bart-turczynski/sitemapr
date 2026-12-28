# The extension rules (D.4) read the `images`/`video`/`news` list-columns,
# whose entries are `xml2::as_list()` conversions of the extension elements
# (child text in `[[1]]`, repeated children as repeated names, XML attributes as
# R attributes). Checked here are the per-`<url>` image count, the per-file news
# count, the required children of all three, the addresses of images and videos,
# the bounded `<video:*>` optionals (duration/rating/tag-count/description/
# uploader/enums/relationship), and the
# `<news:language>`/`<news:publication_date>` value formats. The schema also
# reports a missing child, but by the element after the gap and with no entry,
# so its finding cannot tell a lost image, video or news entry from a wrong
# order (#78).

# --- Extension field rules (D.4): image / video / news ---------------------

# Fixed value ranges for the bounded `<video:*>` optionals (sitemap-spec.md
# §5.3). These are value constraints, not size limits (cf. the priority range
# and changefreq enum), so unlike the per-extension count caps in
# `protocol_limits()` they are not configurable.
protocol_video_duration_range <- c(1L, 28800L)
protocol_video_rating_range <- c(0, 5)
protocol_video_description_max <- 2048L
protocol_video_uploader_max <- 255L
# Google's page writes "yes" and "no"; its schema lists all six.
protocol_video_bool_values <- c("yes", "Yes", "YES", "no", "No", "NO")
protocol_video_rel_values <- c("allow", "deny")

# `<news:language>` exceptions: the two region-qualified codes Google accepts in
# addition to the bare ISO 639 2-/3-letter codes (sitemap-spec.md §5.2).
protocol_news_lang_exceptions <- c("zh-cn", "zh-tw")

# Read the trimmed text of an extension element's first `name` child, or `NA`
# when the child is absent or empty. Children of an `as_list()` element are
# named list members (namespace prefix stripped).
ext_child_text <- function(el, name) {
  text <- ext_child_raw(el, name)
  if (is.na(text)) text else trim_space(text)
}

# The same text, not trimmed: trimws() on one string at a time is slow, so a
# caller with many elements trims their texts together.
ext_child_raw <- function(el, name) {
  idx <- which(names(el) == name)
  if (length(idx) == 0L) {
    return(NA_character_)
  }
  ext_leaf_text(el[[idx[1]]])
}

# The whole text of a leaf. as_list() gives one unnamed piece per text node or
# CDATA section, and a stand-in for a comment or a processing instruction.
# Named members are child elements, not text.
ext_stand_ins <- c("[ comment ]", "[ pi ]")

ext_leaf_text <- function(child) {
  if (!is.null(names(child))) {
    child <- child[!nzchar(names(child))]
  }
  text <- unlist(child, use.names = FALSE)
  text <- text[!text %in% ext_stand_ins]
  if (length(text) == 0L || !is.character(text)) {
    return(NA_character_)
  }
  paste(text, collapse = "")
}

# The `children` the element does not have, or whose first one is blank.
ext_lacking <- function(el, children) {
  at <- match(children, names(el))
  has <- !is.na(at)
  text <- vapply(unclass(el)[at[has]], ext_leaf_text, character(1L))
  has[has] <- grepl("[^ \t\r\n]", text)
  children[!has]
}

# One message per required child of `<tag>` that is `lacking`. `prefix` is the
# usual prefix of its namespace.
ext_required_msgs <- function(prefix, tag, lacking) {
  if (length(lacking) == 0L) {
    return(character(0))
  }
  sprintf(
    "<%s:%s> has an empty or missing <%s:%s>, which is required.",
    prefix,
    tag,
    prefix,
    lacking
  )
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
extension_member_findings <- function(
  code,
  base,
  i,
  kind,
  m,
  message,
  severity = "error"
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

# Violations in one `<news:news>` element, as a character vector of messages
# (empty = clean): a missing required child, or a bad value. A missing
# `<news:publication>` is one message, not one per child it would hold.
validate_news_element <- function(n) {
  pub_idx <- which(names(n) == "publication")
  pub_msgs <- if (length(pub_idx) == 0L) {
    ext_required_msgs("news", "news", "publication")
  } else {
    news_publication_msgs(n[[pub_idx[1]]])
  }
  lacking <- ext_lacking(n, c("publication_date", "title"))
  c(
    pub_msgs,
    ext_required_msgs("news", "news", lacking),
    if (!"publication_date" %in% lacking) news_date_msgs(n)
  )
}

news_publication_msgs <- function(pub) {
  lacking <- ext_lacking(pub, c("name", "language"))
  msgs <- ext_required_msgs("news", "publication", lacking)
  if ("language" %in% lacking) {
    return(msgs)
  }
  lang <- ext_child_text(pub, "language")
  if (!news_language_ok(lang)) {
    msgs <- c(
      msgs,
      sprintf(
        "<news:language> '%s' is not a valid ISO 639 language code.",
        shown_value(lang)
      )
    )
  }
  msgs
}

# Google lists the W3C forms from the complete date on, so a year or a month
# alone, which a `<lastmod>` may be, is not enough (#153).
news_date_msgs <- function(n) {
  pdate <- ext_child_text(n, "publication_date")
  if (!is.na(parse_lastmod(pdate))) {
    if (nchar(pdate) >= nchar("YYYY-MM-DD")) {
      return(character(0))
    }
    return(sprintf(
      "<news:publication_date> '%s' has no day; Google needs one (YYYY-MM-DD).",
      shown_value(pdate)
    ))
  }
  sprintf(
    "<news:publication_date> '%s' is not a valid W3C date-time value.",
    shown_value(pdate)
  )
}

# The rules for one `<video:video>` element each return a character vector of
# messages (empty = clean): the bounded optionals (sitemap-spec.md §5.3) and the
# required children, of which the content_loc/player_loc one-of rule is not
# expressible in XSD 1.0 (see the note in inst/schemas/sitemap-video.xsd).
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
      shown_value(dur),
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
      shown_value(rat),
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

# Length cap of a text field.
video_length_msgs <- function(v, field, max) {
  text <- ext_child_text(v, field)
  if (!is.na(text) && nchar(text) > max) {
    return(sprintf(
      "<video:%s> is %d characters; the limit is %d.",
      field,
      nchar(text),
      max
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
        sprintf(
          "<video:%s> '%s' must be 'yes' or 'no'.",
          enum,
          shown_value(val)
        )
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

# The three required children, and at least one of `<video:player_loc>` /
# `<video:content_loc>`, must be present and not blank (sitemap-spec.md §5.3).
# Each of the two is individually optional in the XSD — the alternation is not
# expressible in XSD 1.0 — so this is the only layer that can catch a
# `<video:video>` carrying neither.
video_required_msgs <- function(v) {
  required <- c("thumbnail_loc", "title", "description")
  one_of <- c("player_loc", "content_loc")
  lacking <- ext_lacking(v, c(required, one_of))
  c(
    ext_required_msgs("video", "video", lacking[lacking %in% required]),
    if (all(one_of %in% lacking)) {
      paste0(
        "<video:video> has neither <video:player_loc> nor <video:content_loc>",
        "; at least one is required."
      )
    }
  )
}

# Every message on one video, named by its severity: a bad required field loses
# the video, a bad optional one only a hint.
validate_video_element <- function(v, max_tags) {
  required <- c(
    video_required_msgs(v),
    video_length_msgs(v, "description", protocol_video_description_max)
  )
  optional <- c(
    video_length_msgs(v, "uploader", protocol_video_uploader_max),
    video_duration_msgs(v),
    video_rating_msgs(v),
    video_tag_count_msgs(v, max_tags),
    video_enum_msgs(v),
    video_relationship_msgs(v)
  )
  names(required) <- rep("error", length(required))
  names(optional) <- rep("warning", length(optional))
  c(required, optional)
}

# What keeps each address from being fetched: "scheme" where it is not absolute
# with a scheme of the pattern `schemes`, "host" where it has no valid host and
# port, "" where nothing does. A plain host name needs no parsing. Of the others
# each distinct site is parsed once, up to its host and port: that takes up to a
# millisecond, and a few sites have all the files of a sitemap. The parser takes
# http(s) only, and the rules for the host are the same for ftp.
address_fault <- function(url, schemes = "https?") {
  out <- rep("", length(url))
  absolute <- sprintf("^(%s)://", schemes)
  fetchable <- grepl(absolute, url, ignore.case = TRUE)
  out[!fetchable] <- "scheme"
  plain <- "([a-z0-9]([a-z0-9-]*[a-z0-9])?[.])+[a-z]+([/?#]|$)"
  known <- grepl(paste0(absolute, plain), url, ignore.case = TRUE)
  parse <- which(fetchable & !known)
  if (length(parse) > 0L) {
    end <- "^[a-z]+(:/+[^/?#]*).*"
    site <- sub(end, "http\\1", url[parse], ignore.case = TRUE)
    sites <- unique(site)
    host <- as.character(parse_url_adapter(sites)$host)
    bad <- site %in% sites[is.na(host) | !nzchar(host)]
    out[parse[bad]] <- "host"
  }
  out
}

# What is wrong with each address of the field `<tag>`, "" where it is usable.
# `url` has no blank one, and `allowed` names the schemes.
ext_address_msgs <- function(tag, url, allowed, schemes = "https?") {
  fault <- address_fault(url, schemes)
  out <- rep("", length(url))
  scheme <- fault == "scheme"
  out[scheme] <- sprintf(
    "<%s> '%s' is not an absolute %s URL.",
    tag,
    shown_value(url[scheme]),
    allowed
  )
  host <- fault == "host"
  out[host] <- sprintf(
    "<%s> '%s' has no valid host and port.",
    tag,
    shown_value(url[host])
  )
  out
}

# What is wrong with each image address, "" where it is usable.
image_loc_problems <- function(loc) {
  out <- rep("", length(loc))
  blank <- is.na(loc) | !nzchar(loc)
  out[blank] <- paste(
    "<image:image> has an empty or missing <image:loc>,",
    "which is required."
  )
  out[!blank] <- ext_address_msgs("image:loc", loc[!blank], "http/https")
  out
}

# What is wrong with the addresses in one field of the videos, "" for a usable
# or a blank one. Google takes a video's files over "HTTP and FTP":
# https://developers.google.com/search/docs/crawling-indexing/sitemaps/video-sitemaps # nolint: line_length_linter.
video_address_msgs <- function(field, url) {
  out <- rep("", length(url))
  given <- !is.na(url) & nzchar(url)
  out[given] <- ext_address_msgs(
    paste0("video:", field),
    url[given],
    "http/https/ftp",
    "https?|ftp"
  )
  out
}

# How bad an address of `field` is, per video. Without its thumbnail a video is
# lost, and so it is without the only address of its file or player. With the
# other one left a rule is broken, and the video is still there.
video_address_level <- function(field, usable) {
  other <- c(content_loc = "player_loc", player_loc = "content_loc")
  if (!field %in% names(other)) {
    return(rep("error", length(usable[[1L]])))
  }
  ifelse(usable[[other[[field]]]], "warning", "error")
}

# One finding per address of a video that cannot be used, or that is the page's
# own ("Must not be the same as the URL in the parent <loc> tag"). Google does
# not say what follows from that, so it is a warning. All videos are checked
# together, as images are.
extension_video_address_findings <- function(video, page, base) {
  sizes <- lengths(video)
  members <- do.call(c, unname(as.list(video[sizes > 0L])))
  entry <- rep(seq_along(sizes), sizes)
  page <- trim_space(as.character(page))[entry]
  fields <- c("thumbnail_loc", "content_loc", "player_loc")
  names(fields) <- fields
  url <- lapply(fields, function(field) {
    trim_space(vapply(members, ext_child_raw, character(1L), name = field))
  })
  msg <- Map(video_address_msgs, fields, url)
  usable <- Map(function(u, x) !is.na(u) & nzchar(u) & !nzchar(x), url, msg)
  level <- lapply(fields, video_address_level, usable)
  for (field in fields[-1L]) {
    own <- which(usable[[field]] & url[[field]] == page)
    msg[[field]][own] <- sprintf(
      "<video:%s> is the <loc> of its page, which Google doesn't allow.",
      field
    )
    level[[field]][own] <- "warning"
  }
  msg <- unlist(msg, use.names = FALSE)
  bad <- which(nzchar(msg))
  at <- rep(entry, length(fields))[bad]
  findings_at(
    at,
    extension_member_findings(
      "PROTOCOL_VIDEO_FIELD_INVALID",
      base,
      at,
      "video",
      rep(sequence(sizes), length(fields))[bad],
      msg[bad],
      unlist(level, use.names = FALSE)[bad]
    )
  )
}

# One finding per image without a usable address. An image has only this field,
# so all of them are checked together rather than one by one.
extension_image_loc_findings <- function(images, base) {
  sizes <- lengths(images)
  members <- do.call(c, unname(as.list(images[sizes > 0L])))
  loc <- vapply(members, ext_child_raw, character(1L), name = "loc")
  problems <- image_loc_problems(trim_space(loc))
  bad <- which(nzchar(problems))
  at <- rep(seq_along(sizes), sizes)[bad]
  findings_at(
    at,
    extension_member_findings(
      "PROTOCOL_IMAGE_FIELD_INVALID",
      base,
      at,
      "image",
      sequence(sizes)[bad],
      problems[bad]
    )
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
# lists. A message may have its severity as its name. `at` is the entry of each
# finding, for `bind_findings_at()`.
extension_field_findings <- function(members, code, base, kind, check) {
  sizes <- lengths(members)
  msgs <- lapply(do.call(c, unname(as.list(members[sizes > 0L]))), check)
  hits <- lengths(msgs)
  at <- rep(rep(seq_along(sizes), sizes), hits)
  m <- rep(sequence(sizes), hits)
  msgs <- unlist(msgs)
  severity <- names(msgs)
  if (is.null(severity)) {
    severity <- "error"
  }
  findings_at(
    at,
    extension_member_findings(
      code,
      base,
      at,
      kind,
      m,
      unname(msgs),
      severity
    )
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
  image_locs <- extension_image_loc_findings(rows$images, base)
  video_locs <- extension_video_address_findings(rows$video, rows$loc, base)
  entries <- bind_findings_at(list(images, image_locs, video, video_locs, news))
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
