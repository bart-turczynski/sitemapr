# Which stage of a run carries out each check (#63).
#
# A stage is a step whose checks always share one fate: they all ran on a
# source, or none did. Each stage records what it did with a source
# (R/check-evidence.R), and this table says which finding codes that speaks for.
# It is the only place that maps codes to stages. A test holds it to the active
# codes of the registry, and a code that is not here has no evidence, so it can
# never be reported as passed.
#
# The table stays out of docs/findings-registry.csv: the stages are how THIS
# package is built, and the registry is shared with another validator.
#
# Some checks belong to one ruleset. Their stage is recorded in every run, as it
# is the same step, and check_verdicts() looks at the ruleset first: a check
# that the run's ruleset does not have is not run, whatever its stage did.
#
#   stage     the step
#   code      a finding code the step can report
#   per       "source": every source goes through the stage, in table order, so
#             a source that stops at one stage missed all the later ones.
#             "call": the stage belongs to the call as a whole.
check_stage <- function(stage, code, per = "source") {
  data.frame(stage = stage, code = code, per = per)
}

check_stages <- rbind(
  # The file, before anything in it is read.
  check_stage(
    "fetch",
    c(
      "FETCH_FAILED",
      "FETCH_TIMEOUT",
      "FETCH_SSRF_BLOCKED",
      "FETCH_BODY_CEILING_EXCEEDED",
      "FETCH_REDIRECT_LIMIT",
      "FETCH_HEADER_HELD_BACK"
    )
  ),
  check_stage("robots-sitemap", "ROBOTS_SITEMAP_DISALLOWED"),
  check_stage("gzip", "UNSUPPORTED_MALFORMED_GZIP"),
  check_stage(
    "archive",
    c(
      "UNSUPPORTED_MALFORMED_ARCHIVE",
      "DECOMPRESS_TOO_MANY_FILES",
      "DECOMPRESS_NOT_SITEMAP"
    )
  ),
  check_stage(
    "encoding",
    c(
      "ENCODING_CONFLICT",
      "ENCODING_BOM_DECLARATION_CONFLICT",
      "ENCODING_BOM_DETECTED",
      "ENCODING_NOT_UTF8"
    )
  ),
  # What kind of document it is.
  check_stage("format", c("UNSUPPORTED_HTML_MASQUERADE", "UNSUPPORTED_FORMAT")),
  check_stage("root", "UNSUPPORTED_ROOT"),
  check_stage("feed-dialect", "UNSUPPORTED_FEED"),
  check_stage("engine-format", "ENGINE_UNSUPPORTED_SITEMAP_FORMAT"),
  # The document.
  check_stage("namespace", "SCHEMA_UNKNOWN_NAMESPACE"),
  check_stage("schema", "SCHEMA_INVALID"),
  check_stage(
    "missing-loc",
    c("PROTOCOL_LOC_MISSING", "PROTOCOL_LOC_MULTIPLE")
  ),
  # The URLs it lists.
  check_stage("url-absolute", "PROTOCOL_URL_NOT_ABSOLUTE"),
  check_stage("url-host", c("PROTOCOL_URL_NO_HOST", "PROTOCOL_URL_BAD_PORT")),
  check_stage("url-length", "PROTOCOL_URL_TOO_LONG"),
  check_stage(
    "url-rules",
    c(
      "PROTOCOL_URL_INVALID_ESCAPE",
      "PROTOCOL_URL_NOT_ESCAPED",
      "PROTOCOL_URL_FRAGMENT",
      "PROTOCOL_URL_USERINFO",
      "PROTOCOL_URL_EQUIVALENT",
      "PROTOCOL_URL_DECODED_TOO_LONG"
    )
  ),
  check_stage("url-duplicate", "PROTOCOL_DUPLICATE_LOC"),
  # These four keep their own evidence, the documented `source_checks`
  # (R/source-checks.R). A source that stops early misses them too.
  check_stage("url-scope", "PROTOCOL_URL_OUT_OF_SCOPE"),
  check_stage("lastmod-format", "PROTOCOL_LASTMOD_INVALID"),
  check_stage("lastmod-time", "PROTOCOL_LASTMOD_DATE_ONLY"),
  check_stage("lastmod-identical", "PROTOCOL_LASTMOD_ALL_IDENTICAL"),
  # The other values and limits.
  check_stage("url-count", "PROTOCOL_URL_COUNT_EXCEEDED"),
  check_stage("size", "PROTOCOL_SIZE_EXCEEDED"),
  check_stage("priority", "PROTOCOL_PRIORITY_OUT_OF_RANGE"),
  check_stage("changefreq", "PROTOCOL_CHANGEFREQ_INVALID"),
  check_stage("tag-limits", "PROTOCOL_TAG_DATA_LIMIT_EXCEEDED"),
  check_stage(
    "images",
    c("PROTOCOL_IMAGE_COUNT_EXCEEDED", "PROTOCOL_IMAGE_FIELD_INVALID")
  ),
  check_stage("video", "PROTOCOL_VIDEO_FIELD_INVALID"),
  check_stage(
    "news",
    c("PROTOCOL_NEWS_FIELD_INVALID", "PROTOCOL_NEWS_COUNT_EXCEEDED")
  ),
  check_stage("hreflang-attributes", "HREFLANG_LINK_ATTR_INVALID"),
  check_stage(
    "hreflang-tokens",
    c(
      "HREFLANG_FORMAT_INVALID",
      "HREFLANG_SEPARATOR_INVALID",
      "HREFLANG_NONSTANDARD_CASE",
      "HREFLANG_XDEFAULT_INVALID",
      "HREFLANG_XDEFAULT_MISSING",
      "HREFLANG_DUPLICATE"
    )
  ),
  check_stage("hreflang-href", "HREFLANG_HREF_RELATIVE"),
  check_stage(
    "hreflang-graph",
    c("HREFLANG_MISSING_SELF_REFERENCE", "HREFLANG_INCONSISTENT_LANGUAGE")
  ),
  check_stage("hreflang-return", "HREFLANG_NON_RECIPROCAL"),
  check_stage("text-blank", "PROTOCOL_TEXT_BLANK_LINE"),
  check_stage("text-length", "PROTOCOL_TEXT_URL_TOO_LONG"),
  # The sitemaps an index lists.
  check_stage(
    "index-children",
    c(
      "INDEX_CYCLE_DETECTED",
      "INDEX_DEPTH_EXCEEDED",
      "SITEMAP_INDEX_NESTED",
      "INDEX_CHILDREN_NOT_READ"
    )
  ),
  check_stage("index-size", "INDEX_CHILD_COUNT_EXCEEDED"),
  check_stage("index-scope", "INDEX_CHILD_OUT_OF_SCOPE"),
  check_stage("index-sitemap-budget", "INDEX_TOTAL_SITEMAPS_EXCEEDED"),
  check_stage("index-url-budget", "INDEX_TOTAL_URLS_EXCEEDED"),
  # The pages it lists.
  check_stage(
    "robots-read",
    c("ROBOTS_INDETERMINATE", "ROBOTS_HEADER_HELD_BACK")
  ),
  check_stage("robots-rules", "ROBOTS_DISALLOWED"),
  check_stage(
    "page-fetch",
    c(
      "PAGE_FETCH_FAILED",
      "PAGE_SSRF_BLOCKED",
      "PAGE_STATUS_ERROR",
      "PAGE_STATUS_REDIRECT",
      "PAGE_REDIRECT_CHAIN"
    )
  ),
  check_stage("page-canonical", "PAGE_CANONICAL_MISSING"),
  check_stage(
    "page-canonical-target",
    c("PAGE_CANONICAL_MISMATCH", "PAGE_CANONICAL_RELATIVE")
  ),
  check_stage("page-meta-robots", "PAGE_META_ROBOTS_NOINDEX"),
  check_stage("page-xrobots", "PAGE_XROBOTSTAG_NOINDEX"),
  check_stage("page-hreflang", "PAGE_HREFLANG_MISMATCH"),
  # The call.
  check_stage("discovery", "DISCOVERY_ROBOTS_SITEMAP_CROSS_HOST", "call"),
  check_stage(
    "page-limits",
    c("INSPECTION_SAMPLE_CAP_HIT", "INSPECTION_FULL_CAP_HIT"),
    "call"
  ),
  check_stage("report", "REPORT_TRUNCATED", "call")
)

# The stages in order, and those every source goes through.
check_stage_names <- unique(check_stages$stage)
check_source_stages <- unique(check_stages$stage[check_stages$per == "source"])

# Groups of stages that a kind of document has, or lacks, together.
check_stage_groups <- list(
  url = c(
    "url-absolute",
    "url-host",
    "url-length",
    "url-rules",
    "url-duplicate"
  ),
  hreflang = c(
    "hreflang-attributes",
    "hreflang-tokens",
    "hreflang-href",
    "hreflang-graph",
    "hreflang-return"
  ),
  text = c("text-blank", "text-length"),
  index = c(
    "index-children",
    "index-size",
    "index-scope",
    "index-sitemap-budget",
    "index-url-budget"
  ),
  robots = c("robots-read", "robots-rules"),
  page = c(
    "page-fetch",
    "page-canonical",
    "page-canonical-target",
    "page-meta-robots",
    "page-xrobots",
    "page-hreflang"
  )
)

# What needs the address of an entry, and what needs its date.
check_entry_address <- c(
  check_stage_groups$url,
  "url-scope",
  check_stage_groups$robots,
  check_stage_groups$page
)
check_stage_lastmod <- check_stages$stage[startsWith(
  check_stages$stage,
  "lastmod-"
)]

# Stages whose only code is reported in strict mode alone.
check_strict_stages <- c("hreflang-href", "text-blank", "lastmod-time")
