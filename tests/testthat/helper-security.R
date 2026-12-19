# Allow-list and helpers for the OSS Index dependency audit in
# test-security.R. The list lives here rather than in a test file because
# two files read it: the offline tests in test-security-allowlist.R and the
# network audit itself in test-security.R.
#
# Narrowing the audit to hard dependencies cleared five of the seven repos in
# this fleet. It does NOT clear sitemapr: `curl` is a genuine hard dependency
# here, reached through ssrfr, and no local change makes the audit clean.
# Suppressing the whole gate to get past the advisories would retire it for
# every OTHER dependency too, so each advisory is allow-listed BY PACKAGE AND
# ID with the reason it is permitted (SITE-epezowxs, deciding SEOR-feqgnbwt
# route (a)).
#
# Most reasons cite the CVE's section in seor's
# design/oss-index-advisories.md, which holds the libcurl facts shared across
# the fleet (weakness, affected range, prerequisites, why R's curl can or cannot
# reach it); the others cite curl.se. Each argues only sitemapr's own route to
# curl: every fetch goes through ssrfr's ssrf_fetch() (R/fetch.R, ADR-013),
# which builds each transfer from its own fixed option list (ssrfr
# R/transport.R) and takes no curl option from its caller.
#
# WHICH curl. The audit reads the installed curl, and that differs by place:
# CI's `security-audit` job installs from the dated CRAN snapshot its image
# froze (fleet-ci's pin), which lags CRAN, and a developer's library may hold
# CRAN's current release. Sonatype reports by version, so the two can get
# different advisories. Measured 2026-12-13 (SITE-ttfaegim):
#
#     curl 8.1.0 (CI's snapshot, 2026-10-28)   7 advisories
#     curl 8.2.0                               those and CVE-2026-87863
#     curl 8.3.0 (CRAN's current release)      those and CVE-2026-125700
#
# A row for an advisory that starts at a later curl carries `reported_from`,
# the first version of its package Sonatype reports it on. Below that version
# the row does not apply: oss_index_rows_at() leaves it out before rules A and
# B run, so it is not stale there, and it excuses nothing there either. From
# that version on it is an ordinary row, and stale once it is not reported.
# Set it only from a measurement on both sides of the boundary.
#
# Three rules keep the list honest. test-security.R enforces them against the
# live audit, and test-security-allowlist.R tests them offline. Each matches a
# row to a reported advisory on the pair (`package`, `id`), never on the id
# alone, so a row covers its CVE in its own package and nowhere else:
#
#   A  UNEXPECTED  an advisory reported and not allow-listed FAILS. This is
#                  the gate still doing its job: a new vulnerability in httr2,
#                  xml2 or anything else stops the push.
#   B  STALE       an allow-listed advisory NO LONGER reported FAILS. An
#                  allow-list may not over-permit; a row that has outlived its
#                  justification is deleted, not left to widen the exemption
#                  silently. Same rule as C0 in rurl's tools/curl-zero-gate.R.
#   C  DRIFT       past its review date, or audited at a package version later
#                  than `version_seen`, a row WARNS. Deliberately not a
#                  failure: a calendar date that turns every push red is how a
#                  gate teaches people to reach for --no-verify. The warning
#                  is visible in the testthat summary and in CI logs.
#
# Adding a row is a decision, not a formality. Rule B is what keeps it one.

oss_index_allowlist <- list(
  list(
    id = "CVE-2026-18924",
    package = "curl",
    version_seen = "8.3.0",
    review = as.Date("2027-03-01"),
    reason = paste(
      "libcurl facts: seor design/oss-index-advisories.md#cve-2026-18924.",
      "sitemapr reaches curl only through ssrfr's ssrf_fetch(), which runs",
      "each transfer on its own multi pool with forbid_reuse set. Like any R",
      "caller it cannot set CURLMOPT_PUSHFUNCTION, and request_policy() takes",
      "no curl option, so server push stays off. Re-check the record's two",
      "curl calls before renewing this row."
    )
  ),
  list(
    id = "CVE-2026-3783",
    package = "curl",
    version_seen = "8.3.0",
    review = as.Date("2027-03-01"),
    reason = paste(
      "libcurl facts: seor design/oss-index-advisories.md#cve-2026-3783.",
      "The leak is in libcurl's own redirect following, which sitemapr",
      "never uses: ssrfr sets followlocation = 0 on every transfer (its",
      "fixed_transport_options, R/transport.R), and sitemapr follows",
      "redirects hop by hop through ssrf_prepare_hop(), which drops the",
      "credentials on a hop to another origin and never restores them",
      "(ADR-013 §6). request_policy() takes no curl option. Re-check ssrfr's",
      "fixed options before renewing this row."
    )
  ),
  list(
    id = "CVE-2026-86410",
    package = "curl",
    version_seen = "8.3.0",
    review = as.Date("2027-03-01"),
    reason = paste(
      "libcurl facts: seor design/oss-index-advisories.md#cve-2026-86410.",
      "The flaw is in the curl command-line tool. sitemapr drives libcurl",
      "through ssrfr and never runs the tool: R/ has no system2() or",
      "processx call. Re-check that sitemapr still shells out to no curl",
      "binary before renewing this row."
    )
  ),
  list(
    id = "CVE-2026-87865",
    package = "curl",
    version_seen = "8.3.0",
    review = as.Date("2027-03-01"),
    reason = paste(
      "libcurl facts: seor design/oss-index-advisories.md#cve-2026-87865.",
      "sitemapr sets no curl option at all, and ssrfr restricts every",
      "transfer to http and https (protocols_str, R/transport.R) and refuses",
      "any other scheme before connecting. The SSH key callback cannot be set",
      "from R. Re-check the record's handle_setopt() rejection before",
      "renewing this row."
    )
  ),
  list(
    id = "CVE-2026-86414",
    package = "curl",
    version_seen = "8.3.0",
    review = as.Date("2027-03-01"),
    reason = paste(
      "libcurl facts: seor design/oss-index-advisories.md#cve-2026-86414.",
      "sitemapr's own auth does not reach it: request_auth_basic() and",
      "request_auth_bearer() become a plain Authorization header in the",
      "ssrfr request plan (R/fetch.R). ssrfr sets netrc = 0 and proxy = \"\"",
      "on every transfer, and refuses a URL with userinfo, so no",
      "libcurl-level credential and no proxy is in play. Re-check ssrfr's",
      "fixed options before renewing this row."
    )
  ),
  list(
    id = "CVE-2026-87864",
    package = "curl",
    version_seen = "8.3.0",
    review = as.Date("2027-03-01"),
    reason = paste(
      "libcurl facts: seor design/oss-index-advisories.md#cve-2026-87864.",
      "sitemapr neither uploads nor sets crlf: it sets no curl option, and",
      "ssrfr restricts every transfer to http and https and refuses any other",
      "scheme before connecting, so no imap:// request is made. Re-check",
      "that ssrfr still refuses every non-http(s) scheme, and that neither",
      "package adds an upload or crlf option, before renewing this row."
    )
  ),
  list(
    id = "CVE-2026-87863",
    package = "curl",
    reported_from = "8.2.0",
    version_seen = "8.3.0",
    review = as.Date("2027-03-01"),
    reason = paste(
      "libcurl facts: seor design/oss-index-advisories.md#cve-2026-87863.",
      "The flaw needs an HSTS cache file (CURLOPT_HSTS), which libcurl",
      "never writes by default. sitemapr sets no curl option, and ssrfr",
      "lists hsts and hsts_ctrl among the options it never sets",
      "(never_set_options, R/transport.R); request_policy() has no field",
      "that reaches curl. Re-check ssrfr's never-set list before renewing",
      "this row."
    )
  ),
  list(
    id = "CVE-2026-111482",
    package = "curl",
    version_seen = "8.3.0",
    review = as.Date("2027-03-01"),
    reason = paste(
      "libcurl facts: https://curl.se/docs/CVE-2026-111482.html. A prefix",
      "match in the known hosts file picks the wrong SSH host-key type; it",
      "concerns only SFTP and SCP transfers with libssh2. sitemapr fetches",
      "only through ssrfr, which restricts every transfer to http and https",
      "(protocols_str, R/transport.R) and refuses any other scheme before",
      "connecting, and sitemapr sets no curl option, so no SSH one. Re-check",
      "that ssrfr still refuses every non-http(s) scheme before renewing",
      "this row."
    )
  ),
  list(
    id = "CVE-2026-125700",
    package = "curl",
    reported_from = "8.3.0",
    version_seen = "8.3.0",
    review = as.Date("2027-03-01"),
    reason = paste(
      "libcurl facts: https://curl.se/docs/CVE-2026-125700.html. The",
      "use-after-free needs a mail sent over SMTP or IMAP with",
      "CURLOPT_MIMEPOST and then curl_easy_duphandle(). sitemapr sends no",
      "mail: it fetches only through ssrfr, which restricts every transfer",
      "to http and https (R/transport.R) and makes a new handle for each",
      "attempt (dep_curl_transfer(), R/dependencies.R). R curl 8.3.0's",
      "sources call neither the MIME API nor curl_easy_duphandle(). Re-check",
      "those two ssrfr files, and curl's src/ for duphandle, before renewing",
      "this row."
    )
  )
)

# The fields every allow-list row carries, in the order they are documented.
oss_index_allowlist_fields <- c(
  "id",
  "package",
  "version_seen",
  "review",
  "reason"
)

# The field a row may also carry: the first version of `package` the advisory
# is reported on (the header, "WHICH curl").
oss_index_allowlist_optional <- "reported_from"

# A well-formed allow-list row for the offline tests, which must not depend on
# what the live list happens to hold.
oss_index_fixture_row <- function(id, package = "curl") {
  list(
    id = id,
    package = package,
    version_seen = "8.1.0",
    review = as.Date("2026-12-01"),
    reason = paste(
      "A fixture rationale long enough to be an argument rather than a",
      "placeholder, so that the validator accepts the row."
    )
  )
}

# Whether `x` is one version string. package_version(NA) parses, so NA is
# refused before it is tried.
oss_index_is_version <- function(x) {
  is.character(x) &&
    length(x) == 1L &&
    !is.na(x) &&
    tryCatch(
      {
        package_version(x)
        TRUE
      },
      error = function(e) FALSE,
      warning = function(w) FALSE
    )
}

# Problems with a set of allow-list rows, as a character vector; empty when the
# set is well formed. Written as a function returning findings rather than as a
# block of expectations so that it can be exercised against fixtures. The loop
# of expectations it replaces checked only the rows that happened to exist:
# nothing proved it would reject a malformed one, and with the list emptied it
# would assert nothing at all and still report as a passing test.
oss_index_allowlist_violations <- function(rows) {
  out <- character()

  for (i in seq_along(rows)) {
    row <- rows[[i]]
    label <- sprintf("row %d", i)

    absent <- setdiff(oss_index_allowlist_fields, names(row))
    unknown <- setdiff(
      names(row),
      c(oss_index_allowlist_fields, oss_index_allowlist_optional)
    )
    if (length(absent) > 0) {
      out <- c(
        out,
        sprintf("%s: missing field(s): %s", label, toString(absent))
      )
    }
    if (length(unknown) > 0) {
      out <- c(
        out,
        sprintf("%s: unknown field(s): %s", label, toString(unknown))
      )
    }
    if (length(absent) > 0) {
      next
    }

    label <- sprintf("row %d (%s)", i, paste(row$id, collapse = " "))
    if (
      !is.character(row$id) ||
        length(row$id) != 1L ||
        !grepl("^CVE-[0-9]{4}-[0-9]+$", row$id)
    ) {
      out <- c(out, sprintf("%s: `id` is not a single CVE identifier", label))
    }
    if (!oss_index_is_package_name(row$package)) {
      out <- c(
        out,
        sprintf("%s: `package` is not a single package name", label)
      )
    }
    if (!oss_index_is_version(row$version_seen)) {
      out <- c(
        out,
        sprintf("%s: `version_seen` is not a parseable version", label)
      )
    }
    if ("reported_from" %in% names(row)) {
      if (!oss_index_is_version(row$reported_from)) {
        out <- c(
          out,
          sprintf("%s: `reported_from` is not a parseable version", label)
        )
      } else if (
        oss_index_is_version(row$version_seen) &&
          package_version(row$reported_from) > package_version(row$version_seen)
      ) {
        # The row would claim a start nobody has measured.
        out <- c(
          out,
          sprintf("%s: `reported_from` is later than `version_seen`", label)
        )
      }
    }
    if (
      !inherits(row$review, "Date") ||
        length(row$review) != 1L ||
        anyNA(row$review)
    ) {
      out <- c(out, sprintf("%s: `review` is not a single Date", label))
    }
    # A reason long enough to be an argument rather than a placeholder.
    if (
      !is.character(row$reason) ||
        length(row$reason) != 1L ||
        nchar(row$reason) <= 80
    ) {
      out <- c(
        out,
        sprintf("%s: `reason` is missing or too short to be an argument", label)
      )
    }
  }

  duplicates <- oss_index_allowlist_duplicates(rows)
  if (length(duplicates) > 0) {
    out <- c(
      out,
      sprintf("duplicate allow-list row(s): %s", toString(duplicates))
    )
  }

  out
}

# An advisory is keyed by the pair (package, id), never by id alone: a row
# argues one package's exposure, so the same CVE reported against a second
# package (another libcurl binding, say) needs a row of its own
# (SEOR-hzjslawq). A space appears in neither a package name nor a CVE id.
oss_index_key <- function(package, id) {
  paste(package, id)
}

# A single R package name: no NA, and no space for the key to trip on.
oss_index_is_package_name <- function(x) {
  is.character(x) &&
    length(x) == 1L &&
    !is.na(x) &&
    grepl("^[A-Za-z][A-Za-z0-9.]*$", x)
}

# An allow-list row's key, or NA for a row whose `package` or `id` is
# malformed; the validator reports such a row.
oss_index_row_key <- function(row) {
  id_ok <- is.character(row$id) && length(row$id) == 1L && !is.na(row$id)
  if (id_ok && oss_index_is_package_name(row$package)) {
    oss_index_key(row$package, row$id)
  } else {
    NA_character_
  }
}

# The keys that more than one allow-list row carries.
oss_index_allowlist_duplicates <- function(rows) {
  keys <- vapply(rows, oss_index_row_key, character(1))
  unique(keys[duplicated(keys) & !is.na(keys)])
}

# The rows of `rows` that apply to the versions in `audit`, a data frame with
# `package` and `version` such as guide_audit_description() returns: all but
# those whose `reported_from` is later than the audited version of their
# package. A package the audit does not cover, or covers with no version,
# leaves its rows in, where rule B reports them.
oss_index_rows_at <- function(rows, audit) {
  applies <- function(row) {
    if (is.null(row$reported_from)) {
      return(TRUE)
    }
    version <- audit$version[which(audit$package == row$package)]
    version <- version[!is.na(version)]
    length(version) == 0L ||
      any(package_version(version) >= package_version(row$reported_from))
  }
  Filter(applies, rows)
}

# Rules A and B of the header, as findings rather than expectations, so that
# they can be exercised against fixtures. `found` is shaped like
# oss_index_reported(), `rows` like `oss_index_allowlist`. Returns the keys
# reported and not allow-listed (`unexpected`, rule A) and the keys
# allow-listed and not reported (`stale`, rule B), each sorted. A reported
# advisory with a missing package or id matches no row, even one whose
# package or id is the string "NA"; a malformed row is stale as NA.
oss_index_rule_findings <- function(found, rows) {
  allowed <- vapply(rows, oss_index_row_key, character(1))
  reported <- oss_index_key(found$package, found$id)
  known <- !is.na(found$package) & !is.na(found$id)
  # Radix sorting is in C-locale order, so findings read the same everywhere.
  list(
    unexpected = sort(
      unique(reported[!(known & reported %in% allowed)]),
      method = "radix"
    ),
    stale = sort(
      setdiff(allowed, reported[known]),
      na.last = TRUE,
      method = "radix"
    )
  )
}

# Rule C of the header: a row past its review date, or reported at a version
# later than `version_seen`, warns. Never fails. A reported version that is
# missing is no evidence of drift, so it neither warns nor errors.
oss_index_warn_drift <- function(found, rows, today = Sys.Date()) {
  for (row in rows) {
    if (today > row$review) {
      warning(
        sprintf(
          "OSS Index allow-list row %s is past its %s review date.",
          row$id,
          format(row$review)
        ),
        call. = FALSE
      )
    }
    hit <- found[which(found$package == row$package & found$id == row$id), ]
    if (
      nrow(hit) > 0 &&
        !is.na(hit$version[1]) &&
        package_version(hit$version[1]) > package_version(row$version_seen)
    ) {
      warning(
        sprintf(
          paste(
            "OSS Index allow-list row %s was written against %s %s;",
            "the audit now reports %s. Re-read the advisory."
          ),
          row$id,
          row$package,
          row$version_seen,
          hit$version[1]
        ),
        call. = FALSE
      )
    }
  }
  invisible(NULL)
}

# Flatten a guide_audit_description() result (helper-guide.R; the shape
# oysteR::audit_description() returned) to one row per reported advisory.
# The `vulnerabilities` column is a list of per-package lists, empty for a
# clean package, so the zero-advisory case has to survive unlist().
oss_index_reported <- function(audit) {
  ids <- lapply(audit$vulnerabilities, function(v) {
    if (length(v) == 0) {
      return(character())
    }
    vapply(v, function(x) as.character(x$id), character(1))
  })
  data.frame(
    package = rep(as.character(audit$package), lengths(ids)),
    version = rep(as.character(audit$version), lengths(ids)),
    id = as.character(unlist(ids, use.names = FALSE)),
    stringsAsFactors = FALSE
  )
}
