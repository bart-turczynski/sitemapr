# The two nested-index fixtures share a good leaf and an unfetchable entry.
# Compare every finding column, including the full evidence list. Only the
# source checks describe the whole traversal and are checked separately.
nested_loc_rows <- function(f, schema_only = TRUE) {
  nested <- sitemap_subject_ref("https://ex.com/nested.xml")
  hit <- startsWith(f$subject_ref, nested)
  if (schema_only) {
    hit <- hit & f$code == "SCHEMA_INVALID"
  }
  rows <- as.data.frame(f[hit, ])
  attr(rows, "source_checks") <- NULL
  rows
}

expect_nested_checks <- function(f, submitted, dated = FALSE) {
  checks <- function(source, state, reason) {
    data.frame(
      source = source,
      code = c(
        "PROTOCOL_URL_OUT_OF_SCOPE",
        "PROTOCOL_LASTMOD_INVALID",
        "PROTOCOL_LASTMOD_DATE_ONLY",
        "PROTOCOL_LASTMOD_ALL_IDENTICAL",
        "PROTOCOL_LASTMOD_LOOKS_GENERATED"
      ),
      state = state,
      reason = reason,
      complete = state != "blocked"
    )
  }
  index <- "Index lists sitemaps, not pages"
  absent <- c("No lastmod values", "No valid dates")
  root <- checks(
    "https://ex.com/index.xml",
    "not-applicable",
    c(index, absent, index, index)
  )
  nested <- "https://ex.com/nested.xml"
  direct <- root
  direct$source <- nested
  if (dated) {
    # The missing-loc entry can still carry a valid date-only lastmod.
    direct$state[2:3] <- c("passed", "fired")
    direct$reason[2:3] <- NA_character_
  }
  blocked <- "Nested index dates were not validated"
  via_root <- checks(
    nested,
    c(
      "not-applicable",
      "blocked",
      "blocked",
      "not-applicable",
      "not-applicable"
    ),
    c(index, blocked, blocked, index, index)
  )
  leaf <- checks(
    "https://ex.com/ok.xml",
    c("passed", rep("not-applicable", 4L)),
    c(NA_character_, absent, rep("Fewer than two valid dates", 2L))
  )
  missing <- checks(NA_character_, "blocked", "unfetchable")
  traversal <- rbind(root, via_root, leaf, missing)
  standalone <- rbind(direct, leaf, missing)
  expected <- switch(
    submitted,
    root = traversal,
    nested = standalone,
    both = rbind(traversal, standalone)
  )
  expect_identical(attr(f, "source_checks", exact = TRUE), expected)
}
