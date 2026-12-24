# Unit tests for the Layer F findings assembler core (SITE-qwiygfas). Direct
# tests over synthetic producer finding tibbles (the 8-column shape), built with
# the producer constructors where convenient.

contract_cols <- c(
  "code",
  "severity",
  "layer",
  "subject_type",
  "subject_ref",
  "message",
  "evidence",
  "mode",
  "is_strict_only",
  "remediation_hint"
)

test_that("empty input yields a zero-row 10-column contract tibble", {
  out <- assemble_findings(list(), "strict")

  expect_s3_class(out, "tbl_df")
  expect_identical(nrow(out), 0L)
  expect_named(out, contract_cols)
})

test_that("a list of only zero-row parts also yields the empty contract", {
  out <- assemble_findings(
    list(empty_findings(), empty_findings()),
    "strict"
  )
  expect_identical(nrow(out), 0L)
  expect_named(out, contract_cols)
})

test_that("column set and types match the contract exactly", {
  parts <- list(
    build_findings(
      layer = "schema",
      code = "SCHEMA_INVALID",
      severity = "error",
      subject_type = "document",
      subject_ref = "https://e.com/s.xml",
      message = "bad",
      excerpt = "x",
      is_strict_only = FALSE
    )
  )
  out <- assemble_findings(parts, "strict")

  expect_named(out, contract_cols)
  expect_type(out$code, "character")
  expect_type(out$severity, "character")
  expect_type(out$layer, "character")
  expect_type(out$subject_type, "character")
  expect_type(out$subject_ref, "character")
  expect_type(out$message, "character")
  expect_type(out$evidence, "list")
  expect_type(out$mode, "character")
  expect_type(out$is_strict_only, "logical")
  expect_type(out$remediation_hint, "character")
  expect_true(all(is.na(out$remediation_hint)))
  expect_identical(unique(out$mode), "strict")
})

test_that("non-strict drops is_strict_only rows; strict keeps them", {
  parts <- list(
    build_findings(
      layer = "protocol",
      code = "PROTOCOL_LASTMOD_DATE_ONLY",
      severity = "info",
      subject_type = "entry",
      subject_ref = "https://e.com/s.xml#entry:1",
      message = "date-only",
      excerpt = "2024-01-01",
      is_strict_only = TRUE
    )
  )

  strict <- assemble_findings(parts, "strict")
  expect_identical(nrow(strict), 1L)
  expect_identical(strict$code, "PROTOCOL_LASTMOD_DATE_ONLY")

  non_strict <- assemble_findings(parts, "non-strict")
  expect_identical(nrow(non_strict), 0L)
})

test_that("neither mode changes the level of a schema finding", {
  parts <- list(
    build_findings(
      layer = "schema",
      code = "SCHEMA_INVALID",
      severity = c("warning", "info"),
      subject_type = "field",
      subject_ref = "https://e.com/s.xml#field:priority",
      message = c("structure", "value")
    )
  )

  for (mode in c("strict", "non-strict")) {
    expect_identical(
      assemble_findings(parts, mode)$severity,
      c("warning", "info")
    )
  }
})

test_that("strict elevates info->warning codes; non-strict keeps info", {
  parts <- list(
    build_findings(
      layer = "classification",
      code = "ENCODING_BOM_DECLARATION_CONFLICT",
      severity = "info",
      subject_type = "source",
      subject_ref = "https://e.com/s.xml",
      message = "bom",
      is_strict_only = FALSE
    )
  )

  strict <- assemble_findings(parts, "strict")
  expect_true(all(strict$severity == "warning"))

  non_strict <- assemble_findings(parts, "non-strict")
  expect_true(all(non_strict$severity == "info"))
})

test_that("mixed-layer, mixed-severity fixture sorts in exact contract order", {
  # Built deliberately out of order. Expected order: layer-vocabulary order
  # (classification < schema < protocol), then severity descending, then
  # subject_ref, then code.
  parts <- list(
    build_findings(
      layer = "protocol",
      code = "PROTOCOL_URL_FRAGMENT",
      severity = "info",
      subject_type = "entry",
      subject_ref = "https://e.com/s.xml#entry:9",
      message = "frag",
      is_strict_only = FALSE
    ),
    build_findings(
      layer = "protocol",
      code = "PROTOCOL_DUPLICATE_LOC",
      severity = "warning",
      subject_type = "entry",
      subject_ref = "https://e.com/s.xml#entry:2",
      message = "dup",
      is_strict_only = FALSE
    ),
    build_findings(
      layer = "schema",
      code = "SCHEMA_INVALID",
      severity = "error",
      subject_type = "document",
      subject_ref = "https://e.com/s.xml",
      message = "schema",
      is_strict_only = FALSE
    ),
    build_findings(
      layer = "classification",
      code = "UNSUPPORTED_ROOT",
      severity = "error",
      subject_type = "source",
      subject_ref = "https://e.com/s.xml",
      message = "root",
      is_strict_only = FALSE
    )
  )

  out <- assemble_findings(parts, "strict")

  expect_identical(
    out$layer,
    c("classification", "schema", "protocol", "protocol")
  )
  expect_identical(
    out$code,
    c(
      "UNSUPPORTED_ROOT",
      "SCHEMA_INVALID",
      "PROTOCOL_DUPLICATE_LOC",
      "PROTOCOL_URL_FRAGMENT"
    )
  )
  expect_identical(
    out$severity,
    c("error", "error", "warning", "info")
  )
})

test_that("severity ties break by subject_ref then code", {
  parts <- list(
    build_findings(
      layer = "protocol",
      code = "PROTOCOL_URL_NO_HOST",
      severity = "error",
      subject_type = "entry",
      subject_ref = "https://e.com/s.xml#entry:2",
      message = "b",
      is_strict_only = FALSE
    ),
    build_findings(
      layer = "protocol",
      code = "PROTOCOL_URL_NOT_ABSOLUTE",
      severity = "error",
      subject_type = "entry",
      subject_ref = "https://e.com/s.xml#entry:1",
      message = "a",
      is_strict_only = FALSE
    )
  )
  out <- assemble_findings(parts, "strict")
  expect_identical(
    out$subject_ref,
    c("https://e.com/s.xml#entry:1", "https://e.com/s.xml#entry:2")
  )
})

test_that("exact-duplicate rows are de-duplicated, first kept", {
  one <- build_findings(
    layer = "protocol",
    code = "PROTOCOL_URL_FRAGMENT",
    severity = "info",
    subject_type = "entry",
    subject_ref = "https://e.com/s.xml#entry:1",
    message = "frag",
    excerpt = "a",
    is_strict_only = FALSE
  )
  out <- assemble_findings(list(one, one), "strict")
  expect_identical(nrow(out), 1L)
})

test_that("assembling the same parts twice is row-for-row identical", {
  parts <- list(
    build_findings(
      layer = "protocol",
      code = "PROTOCOL_DUPLICATE_LOC",
      severity = "warning",
      subject_type = "entry",
      subject_ref = "https://e.com/s.xml#entry:2",
      message = "dup",
      is_strict_only = FALSE
    ),
    build_findings(
      layer = "schema",
      code = "SCHEMA_INVALID",
      severity = "error",
      subject_type = "document",
      subject_ref = "https://e.com/s.xml",
      message = "schema",
      is_strict_only = FALSE
    )
  )
  expect_identical(
    assemble_findings(parts, "strict"),
    assemble_findings(parts, "strict")
  )
})

# --- Per-engine provenance (§12.2a) ----------------------------------------

test_that("findings_provenance_for maps §12.2a page-scope per engine", {
  codes <- c("PROTOCOL_URL_OUT_OF_SCOPE", "PROTOCOL_DUPLICATE_LOC")
  expect_identical(
    findings_provenance_for(codes, "google"),
    c("documented", "inherited_protocol")
  )
  expect_identical(
    findings_provenance_for(codes, "yandex"),
    c("documented", "inherited_protocol")
  )
  expect_identical(
    findings_provenance_for(codes, "bing"),
    c("inherited_protocol", "inherited_protocol")
  )
})

test_that("yandex decoded-URL-length is an application_choice", {
  expect_identical(
    findings_provenance_for("PROTOCOL_URL_DECODED_TOO_LONG", "yandex"),
    "application_choice"
  )
})

test_that("yandex per-tag data limit is an advisory", {
  expect_identical(
    findings_provenance_for("PROTOCOL_TAG_DATA_LIMIT_EXCEEDED", "yandex"),
    "advisory"
  )
})

test_that("yandex sitemap-format acceptance is documented", {
  expect_identical(
    findings_provenance_for("ENGINE_UNSUPPORTED_SITEMAP_FORMAT", "yandex"),
    "documented"
  )
})

test_that("findings_provenance_for defaults unknown codes to inherited", {
  expect_identical(
    findings_provenance_for("PROTOCOL_URL_FRAGMENT", "google"),
    "inherited_protocol"
  )
})

test_that("assemble_findings stamps per-code provenance under an engine", {
  parts <- list(
    build_findings(
      layer = "protocol",
      code = "PROTOCOL_URL_OUT_OF_SCOPE",
      severity = "warning",
      subject_type = "entry",
      subject_ref = "https://e.com/s.xml#entry:1",
      message = "out of scope",
      is_strict_only = FALSE
    ),
    build_findings(
      layer = "protocol",
      code = "PROTOCOL_DUPLICATE_LOC",
      severity = "warning",
      subject_type = "entry",
      subject_ref = "https://e.com/s.xml#entry:2",
      message = "dup",
      is_strict_only = FALSE
    )
  )
  out <- assemble_findings(
    parts,
    "strict",
    ruleset = findings_ruleset_spec("google", ruleset_context())
  )
  scope <- out$provenance[out$code == "PROTOCOL_URL_OUT_OF_SCOPE"]
  other <- out$provenance[out$code == "PROTOCOL_DUPLICATE_LOC"]
  expect_identical(scope, "documented")
  expect_identical(other, "inherited_protocol")
})

# --- Inherited file-limit provenance (§12.6) -------------------------------

test_that("§12.6 file-limit caps are documented under every engine", {
  for (engine in c("google", "bing", "yandex")) {
    expect_identical(
      findings_provenance_for("PROTOCOL_URL_COUNT_EXCEEDED", engine),
      "documented"
    )
  }
  expect_identical(
    findings_provenance_for("INDEX_CHILD_COUNT_EXCEEDED", "yandex"),
    "documented"
  )
  expect_identical(
    findings_provenance_for("PROTOCOL_SIZE_EXCEEDED", "yandex"),
    "documented"
  )
})

# --- Yandex raw-IRI acceptance (§12.5) -------------------------------------

test_that("yandex raw-IRI <loc> is an inherited_protocol record", {
  expect_identical(
    findings_provenance_for("PROTOCOL_URL_NOT_ESCAPED", "yandex"),
    "inherited_protocol"
  )
})

# --- Engine levels (findings-contract.md "Severity levels", rule 3) ---------

test_that("only yandex has levels of its own, for a bad priority", {
  base <- "https://e.com/s#field:priority/x.xml"
  code <- c(
    "PROTOCOL_LASTMOD_INVALID",
    "PROTOCOL_CHANGEFREQ_INVALID",
    "PROTOCOL_PRIORITY_OUT_OF_RANGE",
    "SCHEMA_INVALID",
    "SCHEMA_INVALID",
    "SCHEMA_INVALID"
  )
  ref <- paste0(
    base,
    c(rep("#entry:1", 3), "#field:priority", "#field:changefreq", "")
  )
  level <- function(ruleset) {
    findings_severity_for(code, ruleset, rep("info", 6), ref)
  }
  expect_named(findings_severity_overrides(), "yandex")
  expect_identical(level("google"), rep("info", 6))
  expect_identical(
    level("yandex"),
    c("info", "info", "warning", "warning", "info", "info")
  )
})

test_that("§12.7 yandex documents two of the three metadata codes", {
  codes <- c(
    "PROTOCOL_LASTMOD_INVALID",
    "PROTOCOL_CHANGEFREQ_INVALID",
    "PROTOCOL_PRIORITY_OUT_OF_RANGE"
  )
  # Yandex's error dictionary lists lastmod and priority, not changefreq (#79).
  expect_identical(
    findings_provenance_for(codes, "yandex"),
    c("documented", "advisory", "documented")
  )
})

test_that("§12.7 google documents the invalid date, not the ignored tags", {
  codes <- c(
    "PROTOCOL_LASTMOD_INVALID",
    "PROTOCOL_CHANGEFREQ_INVALID",
    "PROTOCOL_PRIORITY_OUT_OF_RANGE"
  )
  expect_identical(
    findings_provenance_for(codes, "google"),
    c("documented", "inherited_protocol", "inherited_protocol")
  )
  expect_identical(
    findings_provenance_for(codes, "bing"),
    rep("inherited_protocol", 3)
  )
})

test_that("§12.7 metadata provenance reaches the validation result", {
  path <- withr::local_tempfile(fileext = ".xml")
  writeLines(
    c(
      '<?xml version="1.0" encoding="UTF-8"?>',
      '<urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">',
      "<url><loc>https://example.com/a</loc><lastmod>nope</lastmod>",
      "<changefreq>sometimes</changefreq></url>",
      "</urlset>"
    ),
    path
  )
  tag <- function(engine, code) {
    out <- validate_sitemap_ruleset(path, engine)
    out$provenance[out$code == code]
  }
  expect_identical(tag("google", "PROTOCOL_LASTMOD_INVALID"), "documented")
  expect_identical(tag("yandex", "PROTOCOL_LASTMOD_INVALID"), "documented")
  expect_identical(tag("yandex", "PROTOCOL_CHANGEFREQ_INVALID"), "advisory")
})

# --- NULL-ruleset byte-identical guard --------------------------------------

test_that("NULL ruleset leaves the baseline path byte-identical", {
  parts <- list(
    build_findings(
      layer = "protocol",
      code = "PROTOCOL_LASTMOD_INVALID",
      severity = "error",
      subject_type = "entry",
      subject_ref = "https://e.com/s.xml#entry:1",
      message = "bad lastmod",
      is_strict_only = FALSE
    )
  )
  out <- assemble_findings(parts, "strict", ruleset = NULL)
  expect_identical(out$severity, "error")
  expect_named(out, contract_cols)
  expect_false("provenance" %in% names(out))
  expect_false("ruleset" %in% names(out))
})

test_that("findings_stamp_ruleset returns input unchanged for NULL", {
  small <- build_findings(
    layer = "protocol",
    code = "PROTOCOL_LASTMOD_INVALID",
    severity = "error",
    subject_type = "entry",
    subject_ref = "https://e.com/s.xml#entry:1",
    message = "bad lastmod",
    is_strict_only = FALSE
  )
  expect_identical(findings_stamp_ruleset(small, NULL), small)
})

test_that("yandex overlay raises a bad priority to warning end-to-end", {
  parts <- list(
    build_findings(
      layer = "protocol",
      code = "PROTOCOL_PRIORITY_OUT_OF_RANGE",
      severity = "info",
      subject_type = "entry",
      subject_ref = "https://e.com/s.xml#entry:1",
      message = "bad priority",
      is_strict_only = FALSE
    )
  )
  out <- assemble_findings(
    parts,
    "strict",
    ruleset = findings_ruleset_spec("yandex", ruleset_context())
  )
  row <- out[out$code == "PROTOCOL_PRIORITY_OUT_OF_RANGE", , drop = FALSE]
  expect_identical(row$severity, "warning")
  expect_identical(row$provenance, "documented")
})

# --- Producer-supplied page-level metadata (SITE-qvdjvwwy) ------------------

# A single-row protocol part carrying an optional producer column, used to
# exercise the per-finding merge / override / pass-through seams.
page_part <- function(code = "PROTOCOL_URL_OUT_OF_SCOPE", ...) {
  p <- build_findings(
    layer = "protocol",
    code = code,
    severity = "warning",
    subject_type = "entry",
    subject_ref = "https://e.com/s.xml#entry:1",
    message = "page finding",
    is_strict_only = FALSE
  )
  extra <- list(...)
  for (nm in names(extra)) {
    p[[nm]] <- extra[[nm]]
  }
  p
}

test_that("producer per-finding context merges over the uniform stamp", {
  parts <- list(page_part(
    context = list(list(
      status_code = 404L,
      submission_channel = "sitemap_ping"
    ))
  ))
  out <- assemble_findings(
    parts,
    "strict",
    ruleset = findings_ruleset_spec("google", ruleset_context())
  )
  ctx <- out$context[[1L]]
  # producer-only key is added
  expect_identical(ctx$status_code, 404L)
  # producer key WINS on collision with the uniform ruleset stamp
  expect_identical(ctx$submission_channel, "sitemap_ping")
  # uniform ruleset axes the producer did not touch are preserved
  expect_identical(ctx$discovery_provenance, "organic")
})

test_that("a finding with no context contribution keeps the uniform stamp", {
  # one page finding contributes context, a plain protocol finding does not;
  # the plain finding must still carry the uniform ruleset context unchanged.
  parts <- list(
    page_part(context = list(list(status_code = 404L))),
    build_findings(
      layer = "protocol",
      code = "PROTOCOL_DUPLICATE_LOC",
      severity = "warning",
      subject_type = "entry",
      subject_ref = "https://e.com/s.xml#entry:2",
      message = "dup",
      is_strict_only = FALSE
    )
  )
  out <- assemble_findings(
    parts,
    "strict",
    ruleset = findings_ruleset_spec("google", ruleset_context())
  )
  plain <- out$context[out$code == "PROTOCOL_DUPLICATE_LOC"][[1L]]
  expect_identical(plain, unclass(ruleset_context()))
  expect_false("status_code" %in% names(plain))
})

test_that("producer-supplied remediation_hint passes through", {
  parts <- list(page_part(remediation_hint = "Remove the noindex directive."))
  out <- assemble_findings(
    parts,
    "strict",
    ruleset = findings_ruleset_spec("google", ruleset_context())
  )
  expect_identical(out$remediation_hint, "Remove the noindex directive.")
})

test_that("producer remediation_hint passes through on the baseline path too", {
  # remediation_hint is a pinned column, so pass-through does not require a
  # ruleset; a producer hint survives with ruleset = NULL and no v2 columns.
  parts <- list(page_part(remediation_hint = "Fix it."))
  out <- assemble_findings(parts, "strict", ruleset = NULL)
  expect_identical(out$remediation_hint, "Fix it.")
  expect_named(out, contract_cols)
  expect_false("context" %in% names(out))
  expect_false("provenance" %in% names(out))
})

test_that("producer-supplied provenance overrides the (code,ruleset) default", {
  # PROTOCOL_URL_OUT_OF_SCOPE defaults to "documented" under google; a producer
  # verdict of "inferred" (the cross-channel fold, §0.10) overrides it.
  parts <- list(page_part(provenance = "inferred"))
  out <- assemble_findings(
    parts,
    "strict",
    ruleset = findings_ruleset_spec("google", ruleset_context())
  )
  expect_identical(out$provenance, "inferred")
})

test_that("an NA producer provenance keeps the (code,ruleset) default", {
  # a producer that attaches the column but leaves a row NA must not clobber the
  # per-code default; PROTOCOL_URL_OUT_OF_SCOPE stays "documented" under google.
  parts <- list(page_part(provenance = NA_character_))
  out <- assemble_findings(
    parts,
    "strict",
    ruleset = findings_ruleset_spec("google", ruleset_context())
  )
  expect_identical(out$provenance, "documented")
})

test_that("producer optional columns do not leak into the baseline schema", {
  # context / provenance are v2-additive; on the NULL baseline path a producer
  # that attaches them must still yield the frozen 10-column contract.
  parts <- list(page_part(
    context = list(list(status_code = 404L)),
    provenance = "inferred"
  ))
  out <- assemble_findings(parts, "strict", ruleset = NULL)
  expect_named(out, contract_cols)
  expect_false("context" %in% names(out))
  expect_false("provenance" %in% names(out))
})

test_that("defaults are byte-identical whether or not a producer opts in", {
  # the same logical part with vs. without the (empty) optional columns must
  # assemble to an identical tibble -- padding + merge collapse to the stamp.
  base <- build_findings(
    layer = "protocol",
    code = "PROTOCOL_URL_OUT_OF_SCOPE",
    severity = "warning",
    subject_type = "entry",
    subject_ref = "https://e.com/s.xml#entry:1",
    message = "page finding",
    is_strict_only = FALSE
  )
  spec <- findings_ruleset_spec("google", ruleset_context())
  plain <- assemble_findings(list(base), "strict", ruleset = spec)
  opted <- assemble_findings(
    list(page_part(
      context = vector("list", 1L),
      provenance = NA_character_,
      remediation_hint = NA_character_
    )),
    "strict",
    ruleset = spec
  )
  expect_identical(plain, opted)
})

# ---- per-code finding cap (SITE-wlmodqza) ------------------------------------

# `n` synthetic robots findings under one code, one per distinct URL, matching
# the shape a blanket `Disallow: /` produces over a large sitemap.
cap_part <- function(n, code = "ROBOTS_DISALLOWED", severity = "warning") {
  loc <- sprintf("https://e.com/p/%04d", seq_len(n))
  build_findings(
    layer = "robots",
    subject_type = "page-url",
    code = rep(code, n),
    severity = rep(severity, n),
    subject_ref = paste0("https://e.com/s.xml#page-url:", loc),
    message = paste("disallowed:", loc),
    excerpt = loc,
    is_strict_only = rep(FALSE, n)
  )
}

# The assembled findings as a call returns them: capped last, once.
assemble_capped <- function(parts, mode, ruleset = NULL) {
  findings_cap_per_code(assemble_findings(parts, mode, ruleset), ruleset)
}

test_that("a code under the cap is untouched and adds no rollup", {
  out <- assemble_capped(list(cap_part(100L)), "strict")

  expect_identical(nrow(out), 100L)
  expect_false("REPORT_TRUNCATED" %in% out$code)
})

test_that("a code over the cap keeps 100 rows plus one rollup", {
  out <- assemble_capped(list(cap_part(5000L)), "strict")

  expect_identical(nrow(out), 101L)
  expect_identical(sum(out$code == "ROBOTS_DISALLOWED"), 100L)

  roll <- out[out$code == "REPORT_TRUNCATED", ]
  expect_identical(nrow(roll), 1L)
  expect_identical(roll$severity, "info")
  expect_identical(roll$layer, "report")
  expect_identical(roll$subject_type, "report")
  expect_identical(roll$subject_ref, "#report:finding-cap")
  expect_false(roll$is_strict_only)
  # The omitted count must be exact, and name the code it belongs to.
  expect_match(roll$message, "4900 row(s) omitted", fixed = TRUE)
  expect_match(roll$message, "ROBOTS_DISALLOWED: 4900", fixed = TRUE)
})

test_that("the cap is per code, not per report", {
  out <- assemble_capped(
    list(cap_part(300L), cap_part(250L, "ROBOTS_INDETERMINATE", "info")),
    "strict"
  )

  expect_identical(sum(out$code == "ROBOTS_DISALLOWED"), 100L)
  expect_identical(sum(out$code == "ROBOTS_INDETERMINATE"), 100L)
  # One rollup for the whole report, accounting for both codes.
  roll <- out[out$code == "REPORT_TRUNCATED", ]
  expect_identical(nrow(roll), 1L)
  expect_match(roll$message, "2 finding code(s)", fixed = TRUE)
  expect_match(roll$message, "350 row(s) omitted", fixed = TRUE)
  expect_match(roll$message, "ROBOTS_DISALLOWED: 200", fixed = TRUE)
  expect_match(roll$message, "ROBOTS_INDETERMINATE: 150", fixed = TRUE)
})

test_that("the surviving rows are the first in contract order, and stable", {
  out <- assemble_capped(list(cap_part(5000L)), "strict")
  kept <- out$subject_ref[out$code == "ROBOTS_DISALLOWED"]

  expect_identical(kept, sort(kept))
  # Deterministic across runs: same input, same survivors.
  again <- assemble_capped(list(cap_part(5000L)), "strict")
  expect_identical(out, again)
})

test_that("the rollup sorts last and leaves the contract shape intact", {
  out <- assemble_capped(list(cap_part(5000L)), "strict")

  expect_named(out, contract_cols)
  # layer "report" ranks last, so the rollup is the final row.
  expect_identical(out$code[nrow(out)], "REPORT_TRUNCATED")
})

test_that("Inf opts out of the cap entirely", {
  withr::local_options(list(sitemapr.max_findings_per_code = Inf))
  out <- assemble_capped(list(cap_part(500L)), "strict")

  expect_identical(nrow(out), 500L)
  expect_false("REPORT_TRUNCATED" %in% out$code)
})

test_that("a cap below 1 is refused before anything is fetched (#89)", {
  # A code without rows would read as a check that passed.
  httr2::local_mocked_responses(function(req) stop("fetched"))
  url <- "https://example.com/sitemap.xml"
  calls <- list(
    function() read_sitemap(url),
    function() validate_sitemap(url),
    function() validate_sitemaps(c(url, url)),
    function() audit_sitemap(url),
    function() audit_sitemap("https://example.com", from = "root"),
    function() sitemap_tree("https://example.com"),
    function() sitemap_tree_from_bytes("<urlset/>", source_url = url),
    function() probe_url(url)
  )
  for (cap in list(0L, 0.5, -1, NA_real_, "100", c(1L, 2L))) {
    withr::local_options(list(sitemapr.max_findings_per_code = cap))
    for (call in calls) {
      expect_error(
        call(),
        "`sitemapr.max_findings_per_code` must be a single number of at",
        fixed = TRUE,
        class = "sitemapr_invalid_limits"
      )
    }
  }
})

test_that("capped codes come in one order in every locale (#89)", {
  # "_" sorts after "A" in the C locale and before it in the others.
  parts <- list(cap_part(5L, "AB_C"), cap_part(4L, "ABA_C"))
  withr::local_options(list(sitemapr.max_findings_per_code = 2L))
  for (locale in c("C", "en_US.UTF-8", "tr_TR.UTF-8")) {
    suppressWarnings(withr::local_locale(c(LC_COLLATE = locale)))
    out <- assemble_capped(parts, "strict")
    expect_identical(findings_precap_totals(out), c(ABA_C = 4L, AB_C = 5L))
    expect_match(
      out$message[out$code == "REPORT_TRUNCATED"],
      "(ABA_C: 2; AB_C: 3)",
      fixed = TRUE
    )
  }
})

test_that("the cap is configurable via option", {
  withr::local_options(list(sitemapr.max_findings_per_code = 10L))
  out <- assemble_capped(list(cap_part(50L)), "strict")

  expect_identical(sum(out$code == "ROBOTS_DISALLOWED"), 10L)
  expect_match(
    out$message[out$code == "REPORT_TRUNCATED"],
    "40 row(s) omitted",
    fixed = TRUE
  )
})

# ---- the pre-cap tally (SITE-tudzmegl) ---------------------------------------

test_that("the pre-cap total of every capped code survives assembly", {
  # The row set alone cannot answer "how often did this fire" once capped, so
  # the
  # real tally rides an attribute — the findings tibble is the public 10-column
  # contract, and a column would be a contract migration.
  out <- assemble_capped(list(cap_part(5000L)), "strict")

  expect_identical(
    findings_precap_totals(out),
    stats::setNames(5000L, "ROBOTS_DISALLOWED")
  )
  # The rows themselves are still capped, and still 10 columns.
  expect_identical(sum(out$code == "ROBOTS_DISALLOWED"), 100L)
  expect_identical(ncol(out), 10L)
})

test_that("only CAPPED codes are recorded, so nrow() stays authoritative", {
  out <- assemble_capped(
    list(cap_part(5000L), cap_part(7L, "ROBOTS_INDETERMINATE", "info")),
    "strict"
  )
  totals <- findings_precap_totals(out)
  expect_named(totals, "ROBOTS_DISALLOWED")
  expect_identical(totals[["ROBOTS_DISALLOWED"]], 5000L)
})

test_that("an uncapped report carries no tally at all", {
  out <- assemble_capped(list(cap_part(100L)), "strict")
  expect_length(findings_precap_totals(out), 0L)
})

test_that("the tally is exact for several capped codes at once", {
  withr::local_options(list(sitemapr.max_findings_per_code = 10L))
  out <- assemble_capped(
    list(cap_part(50L), cap_part(31L, "ROBOTS_INDETERMINATE", "info")),
    "strict"
  )
  expect_identical(
    findings_precap_totals(out),
    stats::setNames(c(50L, 31L), c("ROBOTS_DISALLOWED", "ROBOTS_INDETERMINATE"))
  )
})

test_that("the rollup carries the additive columns under a ruleset overlay", {
  spec <- findings_ruleset_spec("google", ruleset_context())
  out <- assemble_capped(list(cap_part(200L)), "strict", ruleset = spec)

  roll <- out[out$code == "REPORT_TRUNCATED", ]
  expect_identical(nrow(roll), 1L)
  expect_true(all(findings_additive_cols() %in% names(out)))
  expect_identical(roll$ruleset, "google")
  expect_identical(roll$context, list(unclass(spec$context)))
  expect_identical(roll$provenance, "inherited_protocol")
})

test_that("the rollup pads producer-supplied context and provenance", {
  # When a producer opts into the optional columns every part is padded, so the
  # rollup row must carry them too or the rbind would not match by name.
  n <- 150L
  part <- cap_part(n)
  part$context <- rep(list(list(status_code = 404L)), n)
  part$provenance <- rep("fetched", n)
  part$remediation_hint <- rep("unblock the URL", n)

  out <- assemble_capped(list(part), "strict")

  roll <- out[out$code == "REPORT_TRUNCATED", ]
  expect_identical(nrow(roll), 1L)
  # The rollup is not attributed to any producer's context or provenance.
  expect_true(is.na(roll$remediation_hint))
  expect_identical(sum(out$code == "ROBOTS_DISALLOWED"), 100L)
  expect_match(roll$message, "50 row(s) omitted", fixed = TRUE)
})

# ---- one cap per call (#63) --------------------------------------------------

# A sitemap with `n` out-of-range priorities on `host`.
priority_file <- function(n, host, env = parent.frame()) {
  path <- withr::local_tempfile(fileext = ".xml", .local_envir = env)
  entry <- "<url><loc>https://%s/p%04d</loc><priority>7.5</priority></url>"
  writeLines(
    c(
      '<urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">',
      sprintf(entry, host, seq_len(n)),
      "</urlset>"
    ),
    path
  )
  path
}

expect_priority_total <- function(paths, total) {
  results <- list(
    validate_sitemaps(paths),
    validate_sitemaps_ruleset(paths, sitemap_ruleset = "google"),
    audit_findings(audit_sitemap(paths))
  )
  code <- "PROTOCOL_PRIORITY_OUT_OF_RANGE"
  for (out in results) {
    shown <- sum(out$code == code)
    expect_identical(shown, min(total, 100L))
    expect_identical(findings_precap_totals(out)[[code]], total)
    expect_identical(sum(out$code == "REPORT_TRUNCATED"), 1L)
  }
  results
}

test_that("a capped code's total does not depend on the source order", {
  many <- priority_file(205L, "a.example")
  one <- priority_file(1L, "b.example")
  first <- expect_priority_total(c(many, one), 206L)
  last <- expect_priority_total(c(one, many), 206L)
  for (i in seq_along(first)) {
    # The rows alone: `source_checks` lists the sources as submitted.
    expect_true(all(mapply(identical, first[[i]], last[[i]])))
    expect_identical(
      report_real_total(first[[i]], findings_precap_levels(first[[i]])),
      report_real_total(last[[i]], findings_precap_levels(last[[i]]))
    )
  }
})

test_that("two sources over the cap add up, and one read twice does not", {
  a <- priority_file(205L, "a.example")
  b <- priority_file(150L, "b.example")
  expect_priority_total(c(a, b), 355L)
  expect_priority_total(c(a, a), 205L)
})

test_that("sources under the cap on their own are capped together", {
  a <- priority_file(60L, "a.example")
  b <- priority_file(70L, "b.example")
  expect_priority_total(c(a, b), 130L)
})

test_that("the cap keeps what the run recorded about itself", {
  path <- priority_file(150L, "a.example")
  capped <- validate_sitemap(path)
  withr::local_options(sitemapr.max_findings_per_code = Inf)
  whole <- validate_sitemap(path)
  expect_identical(nrow(capped), nrow(whole) - 49L)
  expect_identical(findings_precap_totals(capped)[[1L]], 150L)
  expect_identical(attr(capped, "source_checks"), attr(whole, "source_checks"))
  # Only the cap itself is a check that one of the two runs did not have.
  shared <- function(findings) {
    manifest <- run_manifest_combine(list(findings_manifest(findings)))
    manifest$rulesets[[1L]]["evidence"] <- list(NULL)
    rows <- findings_evidence(findings)
    list(manifest, rows[rows$stage != "report", ])
  }
  expect_equal(shared(capped), shared(whole), ignore_attr = TRUE)
})

test_that("a cap of 1 keeps one row, and the report still says it fired", {
  withr::local_options(list(sitemapr.max_findings_per_code = 1L))
  path <- priority_file(3L, "a.example")
  audit <- audit_sitemap(path)
  code <- "PROTOCOL_PRIORITY_OUT_OF_RANGE"
  expect_identical(sum(audit_findings(audit)$code == code), 1L)
  states <- report_check_states(
    audit_urls(audit),
    audit_sources(audit),
    audit_findings(audit)
  )
  expect_identical(states$state[states$code == code], "fired")
})
