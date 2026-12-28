# What a run knows of its own URLs, findings and sitemaps (#155).
#
# An empty table does not say why it is empty: nothing was there, nothing was
# read, no check ran, or the rows were handed on. The report, print() and
# summary() ask here before they give a zero.

# The evidence of the first ruleset (R/check-evidence.R). Which sitemaps were
# read is the same under each. NULL where nothing was recorded.
findings_first_evidence <- function(findings) {
  ruleset <- findings_first_ruleset(findings)
  findings_manifest_ruleset(findings, ruleset)$evidence
}

# ---- URLs --------------------------------------------------------------------

# How many URLs an audit found, as far as its table tells. A streamed one kept
# none, but has their number.
urls_total <- function(urls) {
  if (!urls_streamed(urls)) {
    return(nrow(urls))
  }
  n <- attr(urls, "streamed_row_count", exact = TRUE)
  if (n <= .Machine$integer.max) as.integer(n) else n
}

# The same, or NA for a zero that nothing proves: no sitemap was read, or not
# all of one, or of what an index lists. `unread` is sitemaps_unread().
urls_known_total <- function(urls, sources, findings, unread) {
  n <- urls_total(urls)
  if (n > 0L || urls_none_proven(sources, findings, unread)) n else NA_integer_
}

urls_none_proven <- function(sources, findings, unread) {
  evidence <- findings_first_evidence(findings)
  if (is.null(evidence)) {
    # An index alone may list sitemaps that nobody read, and a compressed file
    # may be one.
    format <- report_source_formats(sources)
    return(
      nrow(unread) == 0L &&
        !any(format %in% c("gzip", "tar")) &&
        !all(format == "xml-sitemapindex")
    )
  }
  # The stage that counts the entries misses whatever was not read. Where it ran
  # there were some, so this table is not the one that they were in.
  states <- unlist(lapply(evidence$profiles, function(set) {
    set <- expand_stopped(set)
    set$state[set$stage == "url-count"]
  }))
  length(states) > 0L && all(states == "excluded")
}

# ---- findings ----------------------------------------------------------------

# Why a table without findings does not show that there are none, NULL where it
# does.
findings_gap <- function(findings) {
  if (is.null(findings_first_evidence(findings))) {
    return("no check is on record")
  }
  if (!findings_unchanged(findings)) {
    return("the findings were changed after the run")
  }
  verdicts <- check_verdicts(findings)
  # The report's own code passes in a run that read nothing.
  ran <- verdicts$verdict %in%
    c("fired", "passed", "partial") &
    !is_cut_note(verdicts$code)
  if (!any(ran)) "no sitemap was checked"
}

# How many problems a run found at each severity, the ones that the cap left out
# included. NA for none that nothing proves.
findings_known_counts <- function(findings) {
  counts <- report_severity_counts(findings)
  if (nrow(findings) == 0L && !is.null(findings_gap(findings))) {
    counts[] <- NA_integer_
  }
  counts
}

# ---- sitemaps ----------------------------------------------------------------

# The stages that lead up to a readable sitemap. One that stopped here was not
# read, unless the evidence says elsewhere that its root element was.
reading_stages <- c("fetch", "gzip", "encoding", "archive", "format", "root")

# The sitemaps that a run did not read: a data frame of the `source` and the
# `reason`, a finding code or a few words. Those of `sources` and `problems`
# where `findings` has no evidence.
sitemaps_unread <- function(findings, sources = NULL, problems = NULL) {
  evidence <- findings_first_evidence(findings)
  if (is.null(evidence)) {
    return(sitemaps_unread_problems(sources, problems))
  }
  # An index can have 50,000 sitemaps, which share a few profiles.
  why <- lapply(evidence$profiles, unread_reasons)
  at <- match(evidence$sources$profile, names(why))
  pick <- function(name, none) vapply(why, `[[`, none, name)[at]
  source <- evidence$sources$source
  read <- source %in% source[pick("read", NA)]
  reason <- pick("left_out", "")
  early <- !read & is.na(reason)
  reason[early] <- pick("reason", "")[early]
  sitemaps_unread_table(source, unname(reason))
}

# Of one set of evidence: whether it shows that the root element was `read`, the
# `reason` it was not, and why a sitemap was `left_out` after that.
unread_reasons <- function(set) {
  # Other words are about a site or an index, and not about one sitemap.
  words <- c(evidence_unreadable, evidence_unsafe_member, evidence_no_address)
  stopped <- set$state == "stopped"
  code <- set$reason %in% check_stages$code
  early <- stopped & set$stage %in% reading_stages
  late <- stopped &
    set$stage %in% c("engine-format", "namespace", "missing-loc") &
    code
  list(
    read = any(set$stage == "root" & set$state == "checked"),
    reason = set$reason[early & (code | set$reason %in% words)][1L],
    left_out = set$reason[late][1L]
  )
}

sitemaps_unread_table <- function(source, reason) {
  at <- which(!is.na(source) & !is.na(reason))
  at <- at[!duplicated(source[at])]
  data.frame(source = source[at], reason = reason[at])
}

# The same from what read_sitemap() gives: a problem of its own for a sitemap it
# could not read, and the answer of the server.
sitemaps_unread_problems <- function(sources, problems) {
  lost <- problems[
    problems$severity == "warning" &
      problems$category %in% c("fetch", "classification") &
      !grepl("#line:|/robots[.]txt$", problems$subject_ref),
  ]
  bad <- sources[
    !is.na(sources$error_class) |
      sources$status %in% 400:599 |
      report_source_formats(sources) == "html",
  ]
  status <- ifelse(
    bad$status %in% 400:599,
    sprintf("HTTP %d", as.integer(bad$status)),
    evidence_unreadable
  )
  sitemaps_unread_table(
    c(report_source_keys(bad), lost$subject_ref),
    c(status, rep(evidence_unreadable, NROW(lost)))
  )
}
