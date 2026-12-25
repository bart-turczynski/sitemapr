# report_sitemap(): a self-contained HTML report (Layer F reporting surface).
#
# sitemapr's public functions return tidy tibbles (read_sitemap()) and the
# findings contract (validate_sitemap()) — machine shapes. report_sitemap() is
# the human-readable surface: it CONSUMES those existing shapes (it does not
# re-implement any validation) and renders a single self-contained HTML file,
# modeled section-for-section on the sitemap-validator reference renderer
# (src/lib/report-html/index.ts). Everything is inlined — CSS, JavaScript, and
# data — so the file works offline with no CDN, network, or companion assets.
#
# Sections (mirroring the reference):
#   1. hero            — source, overall status, URL / index / sitemap counts
#   2. sitemap table   — per-source format, status, URL count, and
#                        LM/Pri/CF presence
#   3. lastmod         — coverage stat cards + a by-month histogram
#   4. URL tree        — collapsible folder tree grouped by path segment
#   5. severity board  — fatal/error/warning/info counts (canonical colors)
#   6. findings        — grouped by layer, deduped by code, with evidence
#   7. URL table       — searchable + sortable + CSV-export
#
# Beyond the light-only reference, the report ships a dark variant: the palette
# is driven by CSS custom properties that default to the viewer's
# prefers-color-scheme, and a toggle stamps `data-theme` on the root element so
# both directions (force-light on a dark OS, force-dark on a light OS) win.

# ---- constants ---------------------------------------------------------------

# Cap the interactive URL table (kept small so the file stays lightweight and
# the DOM-based search/sort stay responsive); the folder tree is capped higher.
report_url_table_cap <- 1000L
report_tree_cap <- 10000L

# Severity levels, most serious first. Their colors are the `--sev-*` variables
# in `report_css`: the light values are shared with the validator reference
# renderer, the dark ones are lighter so that the text keeps a contrast of
# 4.5:1 (WCAG 2.2, 1.4.3).
report_severity_levels <- c("fatal", "error", "warning", "info")

# The layer display order. This is the canonical findings-contract vocabulary,
# aliased directly from findings_layer_order (R/findings-assemble.R) so the two
# cannot drift: report_findings_section() filters findings to this order, so any
# layer omitted here is silently dropped (SITE-lwvktkte). Aliasing rather than
# re-listing keeps `page` and `robots` in lockstep. Files are sourced
# alphabetically, so findings-assemble.R binds the object before report.R.
report_layer_order <- findings_layer_order

# ---- small helpers -----------------------------------------------------------

# Human label for a sniffed/source format string.
report_format_label <- function(format) {
  switch(
    as.character(format),
    "xml-sitemapindex" = "Index",
    "xml-urlset" = "XML",
    "xml" = "XML",
    "text" = "Text",
    "feed" = "RSS/Atom",
    "gzip" = "gzip",
    as.character(format)
  )
}

# The path portion of a URL (scheme + host stripped, query/fragment dropped),
# split into non-empty segments. Deterministic and dependency-light.
report_path_segments <- function(loc) {
  p <- sub("^[a-zA-Z][a-zA-Z0-9+.-]*://[^/]+", "", loc)
  p <- sub("[?#].*$", "", p)
  segs <- strsplit(p, "/", fixed = TRUE)[[1]]
  segs[nzchar(segs)]
}

# A count badge span (pill).
report_count_badge <- function(n) {
  htmltools::tags$span(class = "smr-badge", format(n, big.mark = ","))
}

# ---- section: hero -----------------------------------------------------------

report_source_counts <- function(urls, sources) {
  if (!is.null(sources)) {
    return(list(
      index = sum(sources$format == "xml-sitemapindex", na.rm = TRUE),
      sitemap = sum(
        sources$format %in% c("xml-urlset", "xml", "text", "feed"),
        na.rm = TRUE
      )
    ))
  }
  list(
    index = 0L,
    sitemap = length(unique(stats::na.omit(urls$source_sitemap)))
  )
}

report_count_parts <- function(counts) {
  out <- character(0)
  if (counts$index > 0L) {
    out <- c(
      out,
      sprintf(
        "%d index%s",
        counts$index,
        if (counts$index != 1L) "es" else ""
      )
    )
  }
  if (counts$sitemap > 0L) {
    out <- c(
      out,
      sprintf(
        "%d sitemap%s",
        counts$sitemap,
        if (counts$sitemap != 1L) "s" else ""
      )
    )
  }
  out
}

# "No errors" rather than "Valid": what is left may still break a rule, so the
# label says how much there is.
report_status <- function(findings) {
  counts <- report_severity_counts(findings)
  if (sum(counts[c("fatal", "error")]) > 0L) {
    under <- report_error_rules(findings)
    return(list(
      icon = "\u26a0\ufe0f",
      label = paste0("Issues found", under)
    ))
  }
  count <- function(severity, noun) {
    n <- counts[[severity]]
    paste(format(n, big.mark = ","), if (n == 1L) noun else paste0(noun, "s"))
  }
  list(
    icon = "\u2705",
    label = sprintf(
      "No errors (%s, %s)",
      count("warning", "warning"),
      count("info", "info")
    )
  )
}

report_hero <- function(source_label, urls, sources, findings, mode) {
  n_urls <- nrow(urls)
  status <- report_status(findings)
  count_parts <- report_count_parts(report_source_counts(urls, sources))

  htmltools::tags$section(
    class = "smr-hero",
    htmltools::tags$div(
      class = "smr-hero-row",
      htmltools::tags$div(
        htmltools::tags$h1(class = "smr-hero-title", "Sitemap report"),
        htmltools::tags$p(class = "smr-hero-source", source_label),
        htmltools::tags$div(
          class = "smr-hero-stats",
          htmltools::tags$span(paste0(status$icon, " ", status$label)),
          htmltools::tags$span(
            htmltools::tags$strong(format(n_urls, big.mark = ",")),
            " URLs"
          ),
          if (length(count_parts) > 0L) {
            htmltools::tags$span(toString(count_parts))
          },
          htmltools::tags$span(class = "smr-hero-mode", paste0(mode, " mode")),
          report_hero_rules(findings)
        )
      ),
      htmltools::tags$button(
        id = "smr-theme-toggle",
        class = "smr-theme-toggle",
        type = "button",
        "Toggle theme"
      )
    )
  )
}

# ---- section: sitemap table --------------------------------------------------

# Per-source metadata presence (any URL from that source carries the field).
report_node_meta <- function(urls_for_node) {
  list(
    has_lastmod = !all(is.na(urls_for_node$lastmod)),
    has_priority = !all(is.na(urls_for_node$priority)),
    has_changefreq = !all(is.na(urls_for_node$changefreq))
  )
}

report_check_cell <- function(present) {
  if (isTRUE(present)) {
    htmltools::tags$td(class = "smr-c smr-yes", "\u2713")
  } else {
    htmltools::tags$td(class = "smr-c smr-no", "\u2717")
  }
}

report_source_key <- function(sources, i) {
  fu <- sources$final_url[i]
  if (is.na(fu) || !nzchar(fu)) sources$requested_url[i] else fu
}

report_source_meta_cells <- function(is_index, node_urls) {
  if (is_index) {
    return(list(htmltools::tags$td(
      class = "smr-c smr-dim",
      colspan = "3",
      "-"
    )))
  }
  meta <- report_node_meta(node_urls)
  list(
    report_check_cell(meta$has_lastmod),
    report_check_cell(meta$has_priority),
    report_check_cell(meta$has_changefreq)
  )
}

report_source_row <- function(urls, sources, i) {
  key <- report_source_key(sources, i)
  fmt <- as.character(sources$format[i])
  is_index <- identical(fmt, "xml-sitemapindex")
  node_urls <- urls[
    !is.na(urls$source_sitemap) & urls$source_sitemap == key,
    ,
    drop = FALSE
  ]
  ok <- is.na(sources$error_class[i])
  status_txt <- if (!is.na(sources$status[i])) {
    as.character(sources$status[i])
  } else {
    "local"
  }
  size_kb <- if (!is.na(sources$bytes[i])) {
    sprintf("%.1f", sources$bytes[i] / 1024)
  } else {
    "-"
  }
  time_ms <- if (!is.na(sources$timing[i])) {
    as.character(round(sources$timing[i] * 1000))
  } else {
    "-"
  }

  htmltools::tags$tr(
    htmltools::tags$td(
      htmltools::tags$span(
        class = paste0("smr-dot ", if (ok) "smr-dot-ok" else "smr-dot-bad")
      ),
      htmltools::tags$span(class = "smr-url", key)
    ),
    htmltools::tags$td(class = "smr-dim", report_format_label(fmt)),
    htmltools::tags$td(class = "smr-num", status_txt),
    htmltools::tags$td(
      class = "smr-num",
      if (is_index) {
        "-"
      } else {
        format(
          nrow(node_urls),
          big.mark = ","
        )
      }
    ),
    htmltools::tags$td(class = "smr-num", size_kb),
    htmltools::tags$td(class = "smr-num", time_ms),
    report_source_meta_cells(is_index, node_urls)
  )
}

report_sitemap_table <- function(urls, sources) {
  if (is.null(sources) || nrow(sources) == 0L) {
    return(NULL)
  }

  rows <- lapply(seq_len(nrow(sources)), function(i) {
    report_source_row(urls, sources, i)
  })

  htmltools::tags$section(
    class = "smr-section",
    htmltools::tags$h2("Sitemaps"),
    htmltools::tags$div(
      class = "smr-tablewrap",
      htmltools::tags$table(
        class = "smr-table",
        htmltools::tags$thead(htmltools::tags$tr(
          htmltools::tags$th("Source"),
          htmltools::tags$th("Type"),
          htmltools::tags$th(class = "smr-num", "Status"),
          htmltools::tags$th(class = "smr-num", "URLs"),
          htmltools::tags$th(class = "smr-num", "Size (KB)"),
          htmltools::tags$th(class = "smr-num", "Time (ms)"),
          htmltools::tags$th(class = "smr-c", title = "Last modified", "LM"),
          htmltools::tags$th(class = "smr-c", title = "Priority", "Pri"),
          htmltools::tags$th(class = "smr-c", title = "Change frequency", "CF")
        )),
        htmltools::tags$tbody(rows)
      )
    )
  )
}

# ---- section: lastmod --------------------------------------------------------

report_lastmod_cards <- function(n_total, n_with) {
  coverage <- if (n_total > 0L) round(100 * n_with / n_total) else 0L
  cov_class <- if (coverage >= 80L) {
    "smr-good"
  } else if (coverage >= 50L) {
    "smr-warn"
  } else {
    "smr-bad"
  }

  htmltools::tags$div(
    class = "smr-cards",
    htmltools::tags$div(
      class = "smr-card",
      htmltools::tags$div(
        class = "smr-card-num",
        format(n_total, big.mark = ",")
      ),
      htmltools::tags$div(class = "smr-card-lbl", "Total URLs")
    ),
    htmltools::tags$div(
      class = "smr-card",
      htmltools::tags$div(
        class = "smr-card-num",
        format(n_with, big.mark = ",")
      ),
      htmltools::tags$div(class = "smr-card-lbl", "With lastmod")
    ),
    htmltools::tags$div(
      class = "smr-card",
      htmltools::tags$div(
        class = paste0("smr-card-num ", cov_class),
        paste0(coverage, "%")
      ),
      htmltools::tags$div(class = "smr-card-lbl", "Coverage")
    )
  )
}

report_lastmod_bar <- function(tab, i, max_count) {
  count <- as.integer(tab[i])
  pct <- max(1, round(100 * count / max_count))
  htmltools::tags$div(
    class = "smr-bar-row",
    htmltools::tags$span(class = "smr-bar-lbl", names(tab)[i]),
    htmltools::tags$div(
      class = "smr-bar-track",
      htmltools::tags$div(
        class = "smr-bar-fill",
        style = htmltools::css(width = paste0(pct, "%"))
      )
    ),
    htmltools::tags$span(
      class = "smr-bar-count",
      format(count, big.mark = ",")
    )
  )
}

report_lastmod_chart <- function(lm, has) {
  if (!any(has)) {
    return(NULL)
  }
  months <- format(lm[has], "%Y-%m")
  tab <- sort(table(months))
  tab <- tab[order(names(tab))]
  max_count <- max(as.integer(tab))
  bars <- lapply(seq_along(tab), function(i) {
    report_lastmod_bar(tab, i, max_count)
  })
  htmltools::tagList(
    htmltools::tags$h3("Distribution by month"),
    htmltools::tags$div(class = "smr-chart", bars)
  )
}

report_lastmod_section <- function(urls) {
  n_total <- nrow(urls)
  lm <- urls$lastmod
  has <- !is.na(lm)
  n_with <- sum(has)

  htmltools::tags$section(
    class = "smr-section",
    htmltools::tags$h2("lastmod"),
    report_lastmod_cards(n_total, n_with),
    report_lastmod_chart(lm, has)
  )
}

# ---- section: URL folder tree ------------------------------------------------

# Build a reference-semantic folder tree (environments) so insertion is O(depth)
# even for large corpora, then render it depth-first to nested <details>.
report_build_tree <- function(locs) {
  new_node <- function() {
    e <- new.env(parent = emptyenv())
    e$count <- 0L
    e$children <- list()
    e
  }
  root <- new_node()
  for (loc in locs) {
    segs <- report_path_segments(loc)
    cur <- root
    cur$count <- cur$count + 1L
    for (s in segs) {
      child <- cur$children[[s]]
      if (is.null(child)) {
        child <- new_node()
        cur$children[[s]] <- child
      }
      child$count <- child$count + 1L
      cur <- child
    }
  }
  root
}

report_render_tree_node <- function(node, depth) {
  names_ <- names(node$children)
  if (length(names_) == 0L) {
    return(NULL)
  }
  counts <- vapply(names_, function(nm) node$children[[nm]]$count, integer(1))
  ord <- order(-counts, names_)
  indent <- htmltools::css(`margin-left` = paste0(depth * 16, "px"))

  lapply(ord, function(k) {
    nm <- names_[k]
    child <- node$children[[nm]]
    label <- paste0("/", nm)
    if (length(child$children) > 0L) {
      htmltools::tags$details(
        class = "smr-tree-node",
        style = indent,
        htmltools::tags$summary(
          htmltools::tags$span(class = "smr-tree-toggle", "[+]"),
          htmltools::tags$span(class = "smr-tree-name", label),
          report_count_badge(child$count)
        ),
        report_render_tree_node(child, depth + 1L)
      )
    } else {
      htmltools::tags$div(
        class = "smr-tree-leaf",
        style = indent,
        htmltools::tags$span(class = "smr-tree-name", label),
        report_count_badge(child$count)
      )
    }
  })
}

report_url_tree <- function(urls) {
  locs <- urls$loc[!is.na(urls$loc)]
  if (length(locs) == 0L) {
    return(NULL)
  }
  capped <- length(locs) > report_tree_cap
  if (capped) {
    locs <- locs[seq_len(report_tree_cap)]
  }
  tree <- report_build_tree(locs)
  if (length(tree$children) == 0L) {
    return(NULL)
  }
  htmltools::tags$section(
    class = "smr-section",
    htmltools::tags$h2("URL structure"),
    if (capped) {
      htmltools::tags$p(
        class = "smr-note",
        sprintf(
          "Tree built from the first %s of %s URLs.",
          format(report_tree_cap, big.mark = ","),
          format(length(urls$loc), big.mark = ",")
        )
      )
    },
    htmltools::tags$div(
      class = "smr-tree",
      report_render_tree_node(tree, 0L)
    )
  )
}

# ---- section: severity dashboard ---------------------------------------------

# How often each code and severity in `findings` really occurred, in a table of
# several rulesets under each set of them: its rows, or the cap's pre-cap tally
# while the rows the cap kept are all there. `problems` counts those that have
# their most serious rating here, so that adding up counts each problem once.
# The one place the report takes a count from, so the headline, the dashboard
# and the findings section agree. `[` keeps the attribute with the tally, so a
# filtered table still has one that no longer fits it.
report_level_counts <- function(findings, levels) {
  keys <- findings_level_key(findings)
  first <- !duplicated(keys)
  key <- keys[first]
  number <- function(rows) tabulate(match(keys[rows], key), length(key))
  out <- data.frame(
    key = key,
    code = findings$code[first],
    severity = findings$severity[first],
    rulesets = findings_row_rulesets(findings)[first],
    shown = number(TRUE),
    count = number(TRUE),
    problems = number(findings_counted(findings))
  )
  at <- match(key, levels$level)
  whole <- which(out$shown == levels$kept[at])
  out$count[whole] <- levels$total[at[whole]]
  tallied <- sub(" .*", "", levels$level)
  for (code in unique(out$code[whole])) {
    rows <- which(out$code == code)
    if (!all(rows %in% whole)) {
      next
    }
    # A tally of problems holds beside those of the code's other levels only: a
    # filter can have removed the level at which these problems count.
    if (length(rows) == sum(tallied == code)) {
      out$problems[rows] <- levels$problems[at[rows]]
    } else if (length(rows) == 1L) {
      out$problems[rows] <- out$count[rows]
    }
  }
  out
}

# Problems per severity. They add up to the total of the findings section.
report_severity_counts <- function(findings) {
  counts <- report_level_counts(findings, findings_precap_levels(findings))
  vapply(
    report_severity_levels,
    function(s) sum(counts$problems[counts$severity == s]),
    integer(1)
  )
}

report_severity_dashboard <- function(findings) {
  counts <- report_severity_counts(findings)
  tiles <- lapply(report_severity_levels, function(s) {
    htmltools::tags$div(
      class = paste0("smr-sev smr-sev-", s),
      htmltools::tags$div(
        class = "smr-sev-num",
        format(counts[[s]], big.mark = ",")
      ),
      htmltools::tags$div(class = "smr-sev-lbl", s)
    )
  })
  twice <- report_level_counts(findings, findings_precap_levels(findings))
  htmltools::tags$section(
    class = "smr-section",
    htmltools::tags$h2("Severity"),
    htmltools::tags$div(class = "smr-sevgrid", tiles),
    if (sum(twice$count) > sum(twice$problems)) {
      htmltools::tags$p(
        class = "smr-note",
        paste(
          "A problem that engines rate differently is counted once, at its",
          "most serious level."
        )
      )
    }
  )
}

# ---- section: findings -------------------------------------------------------

report_evidence_block <- function(ev) {
  if (is.null(ev) || is.null(ev$excerpt) || is.na(ev$excerpt)) {
    return(NULL)
  }
  loc <- ""
  if (!is.null(ev$line) && !is.na(ev$line)) {
    loc <- paste0(
      " (line ",
      ev$line,
      if (!is.null(ev$column) && !is.na(ev$column)) {
        paste0(", col ", ev$column)
      } else {
        ""
      },
      ")"
    )
  }
  htmltools::tags$div(
    class = "smr-evidence",
    htmltools::tags$code(ev$excerpt),
    if (nzchar(loc)) htmltools::tags$span(class = "smr-dim", loc)
  )
}

# One example row per code and severity, with the REAL occurrence count. A code
# can have two levels, such as an invalid video field that is required or
# optional, and one row under the first level would hide the other.
#
# `count` is the pre-cap total, NOT the number of rows present: since the
# per-code cap (SITE-wlmodqza) the row set is capped at
# `findings_per_code_cap()` per code, so a code that fired 50,000 times leaves
# 100 rows behind. `shown` records how many rows back the example, which is what
# lets the renderer say the total is a sample rather than implying the rows are
# all of them.
#
# The sort follows the REAL count too. The cap cannot invert this ranking (a
# capped code shows exactly `cap`, and no other code can show more), but it does
# FLATTEN it: every capped code ties at `cap`, so 50,000 and 101 become
# indistinguishable and their relative order is lost. Ranking on the real total
# restores it.
# `levels` is findings_precap_levels() of the whole findings tibble.
report_finding_samples <- function(sub, sev_rank, levels) {
  counts <- report_level_counts(sub, levels)
  at <- match(counts$key, findings_level_key(sub))
  samples <- lapply(seq_along(at), function(i) {
    list(
      row = sub[at[i], , drop = FALSE],
      count = counts$count[i],
      shown = counts$shown[i]
    )
  })
  ord <- order(
    vapply(samples, function(s) sev_rank[[s$row$severity]], integer(1)),
    -vapply(samples, function(s) s$count, integer(1))
  )
  samples[ord]
}

# The real number of problems in a set of findings rows, the ones the cap left
# out included.
report_real_total <- function(sub, levels) {
  sum(report_level_counts(sub, levels)$problems)
}

# One optional cell of a single-row findings tibble. The four ADR-009 additive
# columns are absent entirely on a baseline run (`findings_ruleset_spec()`
# returns NULL for sitemaps.org), so every reader must tolerate schema v1 and
# v2 alike. `remediation_hint` is NOT one of these -- it is pinned column 10 of
# schema v1 and always present -- but reading it this way costs nothing.
report_opt_cell <- function(r, name) {
  col <- r[[name]]
  if (is.null(col)) {
    return(NULL)
  }
  col[[1]]
}

# The executable provenance classes (findings-contract.md "Provenance
# vocabulary"). These may drive an engine-specific validity failure; the
# diagnostic classes (`inferred`, `documentation_gap`, `documentation_conflict`,
# `advisory`) only annotate and never produce a hard failure under their
# ruleset. ADR-009 0 forbids a diagnostic-tagged cell from driving a verdict, so
# the report must not let one read like an executable finding.
report_provenance_executable <- c(
  "documented",
  "inherited_protocol",
  "application_choice"
)

# The distinction in text, so it survives for a reader who never sees the color
# (screen reader, printed report).
report_provenance_title <- function(prov) {
  if (prov %in% report_provenance_executable) {
    "Executable provenance: this finding may drive a validity failure."
  } else {
    "Diagnostic provenance: annotates only, never fails under this ruleset."
  }
}

report_provenance_badge <- function(prov) {
  if (is.null(prov) || is.na(prov)) {
    return(NULL)
  }
  executable <- prov %in% report_provenance_executable
  htmltools::tags$span(
    class = paste0(
      "smr-badge smr-prov smr-prov-",
      if (executable) "exec" else "diag"
    ),
    title = report_provenance_title(prov),
    if (executable) prov else paste0(prov, " (diagnostic)")
  )
}

# The engine overlay a finding was produced under, with the ruleset's published
# revision. Absent on a baseline run.
report_ruleset_badge <- function(ruleset, revision) {
  if (is.null(ruleset) || is.na(ruleset)) {
    return(NULL)
  }
  label <- if (is.null(revision) || is.na(revision)) {
    ruleset
  } else {
    paste0(ruleset, " @ ", revision)
  }
  htmltools::tags$span(class = "smr-badge smr-ruleset", label)
}

# The producer's remediation hint. The robots-by-noindex trap synthesis
# (R/page-robots-trap.R) exists to compute these, so dropping them wasted the
# most expensive per-finding text the pipeline produces.
report_hint_block <- function(hint) {
  if (is.null(hint) || is.na(hint) || !nzchar(hint)) {
    return(NULL)
  }
  htmltools::tags$div(
    class = "smr-hint",
    htmltools::tags$span(class = "smr-hint-label", "Fix"),
    hint
  )
}

# Render one context value, which may be a scalar, a vector, or NULL.
report_context_value <- function(v) {
  if (is.null(v) || length(v) == 0L) {
    return("--")
  }
  toString(format(v))
}

# The per-finding `context` payload, collapsed by default: it is diagnostic
# detail (page outcome, status, hop count, canonical facts, plus the ruleset
# context under an overlay), useful when chasing one finding and noise when
# scanning the table.
report_context_block <- function(ctx) {
  if (is.null(ctx) || length(ctx) == 0L || is.null(names(ctx))) {
    return(NULL)
  }
  keys <- names(ctx)
  keys <- keys[nzchar(keys)]
  if (length(keys) == 0L) {
    return(NULL)
  }
  htmltools::tags$details(
    class = "smr-context",
    htmltools::tags$summary(sprintf(
      "context (%d field%s)",
      length(keys),
      if (length(keys) != 1L) "s" else ""
    )),
    htmltools::tags$dl(
      class = "smr-context-list",
      lapply(keys, function(k) {
        htmltools::tagList(
          htmltools::tags$dt(k),
          htmltools::tags$dd(report_context_value(ctx[[k]]))
        )
      })
    )
  )
}

# The per-code count label. Says "N total" when every occurrence has a row, and
# "N total (showing M)" when the cap kept only some — so the total beside a
# code
# is always the real one, and the gap to the rows below it is stated rather than
# left for the reader to discover in the REPORT_TRUNCATED row. `shown` is absent
# for a caller that built a sample by hand; then there is nothing to disclose.
report_count_label <- function(sample) {
  total <- format(sample$count, big.mark = ",")
  shown <- sample$shown
  if (is.null(shown) || shown >= sample$count) {
    return(paste0(total, " total"))
  }
  sprintf("%s total (showing %s)", total, format(shown, big.mark = ","))
}

report_finding_row <- function(sample) {
  r <- sample$row
  sev <- r$severity
  ev <- if (length(r$evidence) > 0L) r$evidence[[1]] else NULL
  htmltools::tags$tr(
    htmltools::tags$td(
      class = paste0("smr-sevtext smr-sevtext-", sev),
      sev
    ),
    htmltools::tags$td(
      htmltools::tags$span(
        class = paste0("smr-code smr-code-", sev),
        r$code
      ),
      htmltools::tags$div(
        class = "smr-dim smr-small",
        report_count_label(sample)
      ),
      report_ruleset_badge(
        report_opt_cell(r, "ruleset"),
        report_opt_cell(r, "ruleset_revision")
      ),
      report_rules_badges(r$code, report_opt_cell(r, "rulesets")),
      report_provenance_badge(report_opt_cell(r, "provenance"))
    ),
    htmltools::tags$td(
      class = "smr-subject",
      htmltools::tags$span(class = "smr-dim smr-small", r$subject_type),
      if (!is.na(r$subject_ref)) htmltools::tags$div(r$subject_ref)
    ),
    htmltools::tags$td(
      r$message,
      report_evidence_block(ev),
      report_hint_block(report_opt_cell(r, "remediation_hint")),
      report_context_block(report_opt_cell(r, "context"))
    )
  )
}

report_layer_block <- function(layer, findings, sev_rank, levels) {
  sub <- findings[findings$layer == layer, , drop = FALSE]
  samples <- report_finding_samples(sub, sev_rank, levels)
  body_rows <- lapply(samples, report_finding_row)
  codes <- unique(sub$code)

  htmltools::tags$div(
    class = "smr-layer",
    htmltools::tags$h3(sprintf(
      "%s (%d issue%s, %d total)",
      layer,
      length(codes),
      if (length(codes) != 1L) "s" else "",
      report_real_total(sub, levels)
    )),
    htmltools::tags$div(
      class = "smr-tablewrap",
      htmltools::tags$table(
        class = "smr-table",
        htmltools::tags$thead(htmltools::tags$tr(
          htmltools::tags$th("Severity"),
          htmltools::tags$th("Code"),
          htmltools::tags$th("Example subject"),
          htmltools::tags$th("Example message")
        )),
        htmltools::tags$tbody(body_rows)
      )
    )
  )
}

report_findings_section <- function(findings) {
  if (nrow(findings) == 0L) {
    return(htmltools::tags$section(
      class = "smr-section",
      htmltools::tags$h2("Findings"),
      htmltools::tags$p(class = "smr-ok-note", "No issues found.")
    ))
  }

  sev_rank <- stats::setNames(
    seq_along(report_severity_levels),
    report_severity_levels
  )
  present_layers <- report_layer_order[report_layer_order %in% findings$layer]

  levels <- findings_precap_levels(findings)
  layer_blocks <- lapply(
    present_layers,
    report_layer_block,
    findings = findings,
    sev_rank = sev_rank,
    levels = levels
  )

  n_unique <- length(unique(findings$code))
  htmltools::tags$section(
    class = "smr-section",
    htmltools::tags$h2(sprintf(
      "Findings (%d issue%s, %d total)",
      n_unique,
      if (n_unique != 1L) "s" else "",
      report_real_total(findings, levels)
    )),
    layer_blocks
  )
}

# ---- section: URL table ------------------------------------------------------

# TRUE when `url` may be an href: its scheme is http or https (SITE-qmndjnmt).
# htmltools escapes markup, not schemes, so a sitemap <loc> such as
# `javascript:...` would otherwise become a script link. The scheme is read the
# way a browser reads an href (WHATWG URL): strip leading and trailing C0
# controls and spaces, drop every tab and newline, then match the scheme
# ASCII-only and case-insensitively. An allow-list on that parsed scheme also
# covers `java<TAB>script:`; anything without a scheme is not a link either.
report_link_scheme_ok <- function(url) {
  if (!is.character(url) || length(url) != 1L || is.na(url)) {
    return(FALSE)
  }
  # useBytes: a caller-supplied loc need not be valid UTF-8, and the scheme
  # is ASCII either way.
  s <- gsub(
    "^[\\x00-\\x20]+|[\\x00-\\x20]+$",
    "",
    url,
    perl = TRUE,
    useBytes = TRUE
  )
  s <- gsub("[\\t\\n\\r]", "", s, perl = TRUE, useBytes = TRUE)
  scheme_re <- "^[A-Za-z][A-Za-z0-9+.-]*(?=:)"
  scheme <- regmatches(s, regexpr(scheme_re, s, perl = TRUE, useBytes = TRUE))
  length(scheme) == 1L && ascii_lower(scheme) %in% c("http", "https")
}

# A loc that fails report_link_scheme_ok() renders as escaped text in the same
# cell, sharing the `smr-url` class so the table layout and search hold.
report_url_cell <- function(url) {
  if (!report_link_scheme_ok(url)) {
    return(htmltools::tags$td(htmltools::tags$span(
      class = "smr-url smr-url-text",
      url
    )))
  }
  htmltools::tags$td(htmltools::tags$a(
    href = url,
    target = "_blank",
    rel = "noopener noreferrer",
    class = "smr-url",
    url
  ))
}

report_url_table_row <- function(show, i) {
  fmt_cell <- function(v) if (is.na(v)) "-" else as.character(v)
  fmt_lm <- function(v) if (is.na(v)) "-" else format(v, "%Y-%m-%d")
  htmltools::tags$tr(
    class = "smr-urlrow",
    report_url_cell(show$loc[i]),
    htmltools::tags$td(class = "smr-dim smr-small", fmt_lm(show$lastmod[i])),
    htmltools::tags$td(
      class = "smr-dim smr-small",
      fmt_cell(show$changefreq[i])
    ),
    htmltools::tags$td(
      class = "smr-dim smr-small",
      fmt_cell(show$priority[i])
    )
  )
}

report_url_table_header <- function(n_total) {
  htmltools::tags$div(
    class = "smr-urltable-head",
    htmltools::tags$h2("URL analysis"),
    report_count_badge(n_total),
    htmltools::tags$div(
      class = "smr-urltable-tools",
      htmltools::tags$input(
        id = "smr-url-search",
        type = "text",
        placeholder = "Search URLs..."
      ),
      htmltools::tags$button(
        id = "smr-csv-btn",
        type = "button",
        class = "smr-btn",
        "CSV"
      )
    )
  )
}

report_url_table_note <- function(capped, n_total) {
  if (!capped) {
    return(NULL)
  }
  htmltools::tags$p(
    class = "smr-note",
    sprintf(
      "Showing the first %s of %s URLs.",
      format(report_url_table_cap, big.mark = ","),
      format(n_total, big.mark = ",")
    )
  )
}

report_url_table_grid <- function(body_rows) {
  htmltools::tags$div(
    class = "smr-tablewrap smr-urltable-scroll",
    htmltools::tags$table(
      id = "smr-url-table",
      class = "smr-table",
      htmltools::tags$thead(htmltools::tags$tr(
        htmltools::tags$th(class = "smr-sortable", `data-col` = "0", "URL"),
        htmltools::tags$th(
          class = "smr-sortable",
          `data-col` = "1",
          "Modified"
        ),
        htmltools::tags$th(class = "smr-sortable", `data-col` = "2", "Freq"),
        htmltools::tags$th(
          class = "smr-sortable",
          `data-col` = "3",
          "Priority"
        )
      )),
      htmltools::tags$tbody(id = "smr-url-tbody", body_rows)
    )
  )
}

report_url_table <- function(urls) {
  n_total <- nrow(urls)
  if (n_total == 0L) {
    return(NULL)
  }
  capped <- n_total > report_url_table_cap
  show <- if (capped) {
    urls[seq_len(report_url_table_cap), , drop = FALSE]
  } else {
    urls
  }

  body_rows <- lapply(seq_len(nrow(show)), function(i) {
    report_url_table_row(show, i)
  })

  htmltools::tags$section(
    class = "smr-section",
    report_url_table_header(n_total),
    report_url_table_note(capped, n_total),
    report_url_table_grid(body_rows)
  )
}

# ---- inline CSS + JS ---------------------------------------------------------

report_css <- "
:root{
  --bg:#ffffff;--fg:#1f2937;--muted:#6b7280;--card:#f8f9fa;--border:#e5e7eb;
  --link:#2563eb;--accent:#2563eb;--accent2:#1d4ed8;--badge:#f3f4f6;
  --head:#f8f9fa;--code:#f3f4f6;--track:#e5e7eb;
  --sev-fatal:#b91c1c;--sev-error:#dc2626;--sev-warning:#d97706;
  --sev-info:#6b7280;
}
@media (prefers-color-scheme: dark){
  :root:not([data-theme=\"light\"]){
    --bg:#0b1220;--fg:#e5e7eb;--muted:#9ca3af;--card:#111827;--border:#243043;
    --link:#60a5fa;--accent:#3b82f6;--accent2:#60a5fa;--badge:#1f2937;
    --head:#111827;--code:#0f172a;--track:#243043;
    --sev-fatal:#fca5a5;--sev-error:#f87171;--sev-warning:#fbbf24;
    --sev-info:#9ca3af;
  }
}
:root[data-theme=\"dark\"]{
  --bg:#0b1220;--fg:#e5e7eb;--muted:#9ca3af;--card:#111827;--border:#243043;
  --link:#60a5fa;--accent:#3b82f6;--accent2:#60a5fa;--badge:#1f2937;
  --head:#111827;--code:#0f172a;--track:#243043;
  --sev-fatal:#fca5a5;--sev-error:#f87171;--sev-warning:#fbbf24;
  --sev-info:#9ca3af;
}
*{box-sizing:border-box;}
body{margin:0;background:var(--bg);color:var(--fg);
  font-family:-apple-system,BlinkMacSystemFont,'Segoe UI',Roboto,
  'Helvetica Neue',Arial,sans-serif;
  line-height:1.5;}
.smr-main{max-width:1000px;margin:0 auto;padding:2rem 1rem;}
h2{border-bottom:2px solid var(--border);padding-bottom:.4rem;font-size:1.3rem;}
h3{font-size:1rem;margin:1rem 0 .5rem;}
.smr-section{margin-bottom:2.25rem;}
.smr-note{color:var(--muted);font-size:.85rem;margin:.25rem 0 .5rem;}
.smr-dim{color:var(--muted);}
.smr-small{font-size:.8rem;}
.smr-num{text-align:right;white-space:nowrap;}
.smr-url{font-family:monospace;font-size:.8rem;word-break:break-all;
  color:var(--link);}
a.smr-url{text-decoration:none;}
a.smr-url:hover{text-decoration:underline;}
.smr-badge{display:inline-block;background:var(--badge);color:var(--muted);
  border-radius:999px;padding:1px 8px;font-size:.72rem;margin-left:6px;}
/* hero */
.smr-hero{background:linear-gradient(135deg,var(--accent),var(--accent2));
  color:#fff;border-radius:12px;padding:1.5rem 2rem;margin-bottom:2rem;}
.smr-hero-row{display:flex;justify-content:space-between;align-items:flex-start;
  gap:1rem;flex-wrap:wrap;}
.smr-hero-title{margin:0 0 .25rem;font-size:1.5rem;}
.smr-hero-source{margin:0 0 .75rem;word-break:break-all;font-size:.9rem;
  opacity:.95;}
.smr-hero-stats{display:flex;gap:1.25rem;flex-wrap:wrap;font-size:.9rem;
  align-items:center;}
.smr-hero-mode{opacity:.85;text-transform:capitalize;}
.smr-theme-toggle{background:rgba(255,255,255,.15);color:#fff;
  border:1px solid rgba(255,255,255,.35);border-radius:8px;padding:8px 14px;
  font-size:.8rem;cursor:pointer;white-space:nowrap;}
/* tables */
.smr-tablewrap{overflow-x:auto;border:1px solid var(--border);
  border-radius:8px;}
.smr-table{border-collapse:collapse;width:100%;font-size:.85rem;}
.smr-table thead tr{background:var(--head);
  border-bottom:2px solid var(--border);}
.smr-table th{text-align:left;padding:8px;font-weight:600;color:var(--muted);}
.smr-table td{padding:6px 8px;border-bottom:1px solid var(--border);
  vertical-align:top;}
.smr-c{text-align:center;}
.smr-yes{color:#16a34a;}
.smr-no{color:var(--muted);opacity:.6;}
.smr-dot{display:inline-block;width:8px;height:8px;border-radius:50%;
  margin-right:6px;}
.smr-dot-ok{background:#16a34a;}
.smr-dot-bad{background:#dc2626;}
.smr-subject{word-break:break-all;}
/* cards */
.smr-cards{display:flex;gap:.75rem;flex-wrap:wrap;margin:1rem 0 1.25rem;}
.smr-card{flex:1;min-width:120px;padding:.75rem 1rem;background:var(--card);
  border:1px solid var(--border);border-radius:8px;text-align:center;}
.smr-card-num{font-size:1.5rem;font-weight:700;line-height:1.2;}
.smr-card-lbl{font-size:.75rem;color:var(--muted);margin-top:.2rem;}
.smr-good{color:#16a34a;}.smr-warn{color:#d97706;}.smr-bad{color:#dc2626;}
/* histogram */
.smr-chart{max-height:400px;overflow-y:auto;}
.smr-bar-row{display:flex;align-items:center;gap:8px;margin:2px 0;}
.smr-bar-lbl{width:60px;text-align:right;font-size:.72rem;color:var(--muted);
  font-family:monospace;flex-shrink:0;}
.smr-bar-track{flex:1;background:var(--track);border-radius:3px;height:18px;
  overflow:hidden;}
.smr-bar-fill{background:var(--accent);height:100%;border-radius:3px;}
.smr-bar-count{width:56px;font-size:.72rem;color:var(--muted);
  font-family:monospace;}
/* tree */
.smr-tree{max-height:400px;overflow-y:auto;border:1px solid var(--border);
  border-radius:8px;padding:.75rem;}
.smr-tree-node>summary{cursor:pointer;padding:3px 0;font-size:.85rem;
  font-family:monospace;list-style:none;display:flex;align-items:center;}
.smr-tree-node>summary::-webkit-details-marker{display:none;}
.smr-tree-leaf{padding:3px 0 3px 16px;font-size:.85rem;font-family:monospace;
  color:var(--muted);display:flex;align-items:center;}
.smr-tree-toggle{display:inline-block;width:16px;font-size:.7rem;
  color:var(--muted);flex-shrink:0;}
.smr-tree-name{color:var(--fg);}
/* severity dashboard */
.smr-sevgrid{display:flex;gap:.75rem;flex-wrap:wrap;}
.smr-sev{flex:1;min-width:110px;padding:.75rem 1rem;border-radius:8px;
  text-align:center;
  border:1px solid var(--border);background:var(--card);}
.smr-sev-num{font-size:1.6rem;font-weight:700;line-height:1.1;}
.smr-sev-lbl{font-size:.78rem;text-transform:capitalize;margin-top:.15rem;
  color:var(--muted);}
.smr-sev-fatal .smr-sev-num{color:var(--sev-fatal);}
.smr-sev-error .smr-sev-num{color:var(--sev-error);}
.smr-sev-warning .smr-sev-num{color:var(--sev-warning);}
.smr-sev-info .smr-sev-num{color:var(--sev-info);}
/* findings */
.smr-layer{margin-bottom:1.5rem;}
.smr-layer h3{text-transform:capitalize;}
.smr-sevtext{font-weight:600;}
.smr-sevtext-fatal{color:var(--sev-fatal);}
.smr-sevtext-error{color:var(--sev-error);}
.smr-sevtext-warning{color:var(--sev-warning);}
.smr-sevtext-info{color:var(--sev-info);}
.smr-code{font-family:monospace;font-size:.85rem;}
.smr-code-fatal{color:var(--sev-fatal);}
.smr-code-error{color:var(--sev-error);}
.smr-code-warning{color:var(--sev-warning);}
.smr-code-info{color:var(--sev-info);}
.smr-evidence{margin-top:4px;padding:4px 8px;background:var(--code);
  border-radius:3px;
  font-family:monospace;font-size:.8rem;white-space:pre-wrap;
  word-break:break-all;}
.smr-hint{margin-top:6px;padding:6px 10px;border-radius:4px;font-size:.85rem;
  background:rgba(59,130,246,.10);border-left:3px solid var(--accent2);}
.smr-hint-label{font-weight:600;text-transform:uppercase;font-size:.7rem;
  letter-spacing:.04em;color:var(--accent2);margin-right:6px;}
.smr-context{margin-top:6px;font-size:.8rem;}
.smr-context summary{cursor:pointer;color:var(--muted);}
.smr-context-list{display:grid;grid-template-columns:auto 1fr;gap:2px 10px;
  margin:6px 0 0;padding:6px 10px;background:var(--code);border-radius:3px;}
.smr-context-list dt{font-family:monospace;color:var(--muted);}
.smr-context-list dd{margin:0;word-break:break-word;}
.smr-ruleset{font-family:monospace;}
.smr-rules th,.smr-rules td{white-space:nowrap;}
.smr-rules tbody th{padding:6px 8px;border-bottom:1px solid var(--border);
  vertical-align:top;font-weight:400;color:inherit;}
@media (max-width:640px){
.smr-rules thead th,.smr-rules tbody th,.smr-rules td{white-space:normal;
  padding:6px 4px;font-size:.72rem;}
.smr-rules .smr-code{font-size:.7rem;}}
/* Executable vs diagnostic provenance (ADR-009 0): a diagnostic finding may
   never read as a hard verdict, so it is muted and dashed, not solid. */
.smr-prov-exec{border:1px solid var(--accent2);color:var(--accent2);}
.smr-prov-diag{border:1px dashed var(--muted);color:var(--muted);
  font-style:italic;}
/* passed checks: the count is the headline, the enumeration is on demand */
.smr-checks>summary{cursor:pointer;font-weight:600;font-size:.9rem;
  padding:6px 0;color:#16a34a;}
.smr-checks>summary:hover{text-decoration:underline;}
/* recommendations */
.smr-rec{padding:.75rem 1rem;background:var(--card);
  border:1px solid var(--border);border-left:3px solid var(--accent2);
  border-radius:8px;margin-bottom:.75rem;}
.smr-rec-head{display:flex;align-items:center;gap:6px;flex-wrap:wrap;}
.smr-rec-title{font-weight:600;}
.smr-rec-detail{margin:.4rem 0 .3rem;font-size:.9rem;}
.smr-rec-src a{color:var(--link);}
.smr-rec-src a+a::before{content:\", \";color:var(--muted);}
.smr-ok-note{display:inline-block;padding:4px 12px;
  background:rgba(22,163,74,.12);
  color:#16a34a;border-radius:4px;font-weight:600;}
/* url table */
.smr-urltable-head{display:flex;align-items:center;gap:12px;flex-wrap:wrap;
  margin-bottom:.75rem;}
.smr-urltable-head h2{margin:0;border:none;padding:0;}
.smr-urltable-tools{margin-left:auto;display:flex;gap:8px;align-items:center;}
.smr-urltable-tools input{padding:6px 12px;border:1px solid var(--border);
  border-radius:6px;font-size:.85rem;width:200px;background:var(--bg);
  color:var(--fg);}
.smr-btn{padding:6px 14px;background:var(--accent2);color:#fff;border:none;
  border-radius:6px;font-size:.85rem;cursor:pointer;}
.smr-sortable{cursor:pointer;user-select:none;}
.smr-urltable-scroll{max-height:600px;overflow-y:auto;}
.smr-urltable-scroll thead{position:sticky;top:0;background:var(--head);}
.smr-footer{margin-top:2rem;padding-top:1rem;border-top:1px solid var(--border);
  color:var(--muted);font-size:.82rem;}
"

report_styles <- function() {
  htmltools::tags$style(htmltools::HTML(report_css))
}

report_js <- "
(function(){
  // theme toggle: stamp data-theme on the root; wins over the media query.
  var root=document.documentElement;
  var toggle=document.getElementById('smr-theme-toggle');
  if(toggle){
    toggle.addEventListener('click',function(){
      var cur=root.getAttribute('data-theme');
      var dark=cur?cur==='dark':
        window.matchMedia('(prefers-color-scheme: dark)').matches;
      root.setAttribute('data-theme',dark?'light':'dark');
    });
  }
  // folder-tree expand/collapse indicator.
  document.querySelectorAll('.smr-tree-node').forEach(function(d){
    d.addEventListener('toggle',function(){
      var t=d.querySelector(':scope > summary > .smr-tree-toggle');
      if(t){t.textContent=d.open?'[-]':'[+]';}
    });
  });
  // url table: search, sort, csv export (all DOM-driven, no external data).
  var tbody=document.getElementById('smr-url-tbody');
  if(tbody){
    var search=document.getElementById('smr-url-search');
    if(search){
      search.addEventListener('input',function(){
        var q=this.value.toLowerCase();
        tbody.querySelectorAll('tr.smr-urlrow').forEach(function(r){
          r.style.display=r.textContent.toLowerCase().indexOf(q)!==-1?'':'none';
        });
      });
    }
    var sortCol=-1,sortAsc=true;
    document.querySelectorAll('.smr-sortable').forEach(function(th){
      th.addEventListener('click',function(){
        var col=parseInt(this.getAttribute('data-col'),10);
        if(sortCol===col){sortAsc=!sortAsc;}else{sortCol=col;sortAsc=true;}
        var rows=Array.prototype.slice.call(
          tbody.querySelectorAll('tr.smr-urlrow'));
        rows.sort(function(a,b){
          var at=(a.children[col].textContent||'');
          var bt=(b.children[col].textContent||'');
          return sortAsc?at.localeCompare(bt):bt.localeCompare(at);
        });
        rows.forEach(function(r){tbody.appendChild(r);});
        document.querySelectorAll('.smr-sortable').forEach(function(h){
          h.textContent=h.textContent.replace(/ [\\u2191\\u2193]$/,'');
        });
        this.textContent+=sortAsc?' \\u2191':' \\u2193';
      });
    });
    var csvBtn=document.getElementById('smr-csv-btn');
    if(csvBtn){
      csvBtn.addEventListener('click',function(){
        var out=['URL,Modified,Freq,Priority'];
        tbody.querySelectorAll('tr.smr-urlrow').forEach(function(r){
          var cells=Array.prototype.map.call(r.children,function(c){
            return '\"'+(c.textContent||'').replace(/\"/g,'\"\"')+'\"';
          });
          out.push(cells.join(','));
        });
        var blob=new Blob([out.join('\\n')],{type:'text/csv'});
        var a=document.createElement('a');
        a.href=URL.createObjectURL(blob);
        a.download='sitemap-urls.csv';
        a.click();
      });
    }
  }
})();
"

report_scripts <- function() {
  htmltools::tags$script(htmltools::HTML(report_js))
}

# ---- assembly ----------------------------------------------------------------

# Render the full self-contained HTML document string from the already-computed
# `urls` tibble (with its `sources` attribute) and `findings` contract tibble.
report_render_html <- function(source_label, urls, findings, mode, title) {
  sources <- attr(urls, "sources")
  verdicts <- report_verdicts(findings)

  body <- htmltools::tags$main(
    class = "smr-main",
    report_hero(source_label, urls, sources, findings, mode),
    report_sitemap_table(urls, sources),
    report_lastmod_section(urls),
    report_url_tree(urls),
    report_severity_dashboard(findings),
    report_differences_section(findings, verdicts),
    report_findings_section(findings),
    report_checks_section(findings, verdicts),
    report_recommendations_section(urls, sources, findings),
    report_url_table(urls),
    htmltools::tags$footer(
      class = "smr-footer",
      "Generated by sitemapr report_sitemap()."
    ),
    report_scripts()
  )

  page <- htmltools::tags$html(
    lang = "en",
    htmltools::tags$head(
      htmltools::tags$meta(charset = "utf-8"),
      htmltools::tags$meta(
        name = "viewport",
        content = "width=device-width, initial-scale=1"
      ),
      htmltools::tags$meta(name = "robots", content = "noindex"),
      htmltools::tags$title(title),
      report_styles()
    ),
    body
  )

  # NB: as.character() on an <html> tag drops <head> (a Shiny-UI convenience);
  # doRenderTags() renders the full document including <head>.
  paste0("<!DOCTYPE html>\n", htmltools::doRenderTags(page))
}

report_source_input <- function(x) {
  if (is.character(x) && length(x) == 1L && !is.na(x) && nzchar(x)) {
    return(check_readable(x, "x", class = "sitemapr_input_parse_error"))
  }
  abort(
    "`x` must be a single non-empty source: a URL or a local file path.",
    class = "sitemapr_bad_input"
  )
}

# `x` as the page shows it: an address without its login. With `audit`, or with
# `urls` and `findings`, nothing is read that would refuse one.
report_source_label <- function(x) {
  if (is_local_file_input(x)) x else hide_login(x)
}

# Reattach the `sources`/`problems` companion attributes an audit stores as
# first-class components onto its `urls` tibble, so the object populates the
# report exactly like a `read_sitemap()` result (the per-source table reads
# `attr(urls, "sources")`).
report_urls_from_audit <- function(audit) {
  urls <- audit_urls(audit)
  attr(urls, "sources") <- audit_sources(audit)
  attr(urls, "problems") <- audit_problems(audit)
  urls
}

report_urls_input <- function(
  urls,
  audit,
  x,
  user_agent,
  limits,
  index_limits,
  policy,
  offline
) {
  if (!is.null(urls)) {
    return(urls)
  }
  if (!is.null(audit)) {
    return(report_urls_from_audit(audit))
  }
  read_sitemap(
    x,
    user_agent = user_agent,
    limits = limits,
    index_limits = index_limits,
    policy = policy,
    offline = offline
  )
}

report_findings_input <- function(
  findings,
  audit,
  x,
  mode,
  user_agent,
  limits,
  index_limits,
  policy,
  offline
) {
  if (!is.null(findings)) {
    return(findings)
  }
  if (!is.null(audit)) {
    return(audit_findings(audit))
  }
  validate_sitemap(
    x,
    mode = mode,
    user_agent = user_agent,
    limits = limits,
    index_limits = index_limits,
    policy = policy,
    offline = offline
  )
}

report_title_input <- function(title, x) {
  if (!is.null(title)) {
    return(if (is.character(title)) check_readable(title, "title") else title)
  }
  paste0("Sitemap report \u2014 ", report_source_label(x))
}

# `output`, a file to write to, under the name that system_names() gives it.
report_output_input <- function(output) {
  if (!is.character(output)) {
    return(output)
  }
  system_names(check_readable(output, "output"), output)
}

report_return <- function(html, output) {
  if (!is.null(output)) {
    writeBin(charToRaw(enc2utf8(html)), output)
    return(invisible(output))
  }
  htmltools::HTML(html)
}

#' Render a self-contained HTML report for a sitemap
#'
#' Produces a single, fully self-contained HTML report for a sitemap source,
#' modeled on the sitemap-validator reference renderer. Unlike [read_sitemap()]
#' (which returns a tidy tibble) and [validate_sitemap()] (which returns the
#' findings contract), `report_sitemap()` is the human-readable surface: it
#' *consumes* those existing outputs and renders them, and never re-implements
#' any parsing or validation itself.
#'
#' The report contains a hero banner (source, overall status, URL/index/sitemap
#' counts), a per-source sitemap table (format, HTTP status, URL count, and
#' `lastmod`/`priority`/`changefreq` presence), `lastmod` coverage cards with a
#' by-month histogram, a collapsible URL folder tree grouped by path segment, a
#' severity dashboard, the findings grouped by validation layer (one example per
#' code and severity, with evidence excerpts), the verdict on every check,
#' prescriptive recommendations, and a searchable, sortable, CSV-exportable URL
#' table.
#'
#' The report of an [audit_sitemap()] with engines in `checks` covers all of
#' them. Each finding names the rules it falls under. The section **Where the
#' rules differ** lists the checks on which the engines disagree, with what each
#' says of it, and **Checks** gives the verdicts under every engine. The counts
#' are of problems: one that engines rate differently has a row for each level,
#' and is counted once, at its most serious level. A URL that robots.txt blocks
#' for several crawlers is counted once too.
#'
#' Two sections read the run rather than the findings. The **Checks** section is
#' driven by the finding-code registry: it gives every check this package
#' implements one verdict, so an empty findings table can be told apart from a
#' validation that never ran. A check reported an issue, passed, was partly
#' checked (nothing was found, but some input was missed, and the report names
#' it), did not apply (the input has nothing for it), or did not run. A check
#' that reported an issue but missed some input is listed with what it missed.
#' For a check that nobody asked for, such as the robots.txt and page checks,
#' the report names the call that adds it. The verdicts rest on what the
#' validation recorded in `findings`, so a findings table built by hand shows
#' only its own findings. An engine's checks run only under its ruleset: pass
#' an [audit_sitemap()] with `checks`, or the result of
#' [validate_sitemap_ruleset()] as `findings`, to have them counted. The
#' **Recommendations** section is prescriptive rather than diagnostic — stale or
#' absent `lastmod`, `priority`/`changefreq` that the major engines ignore, and
#' the 50,000-URL / 50 MB / 50,000-child bounds as they are approached — each
#' carrying its source and one provenance tag.
#'
#' The output is entirely self-contained: all CSS, JavaScript (search, sort,
#' CSV export, tree toggle, and a light/dark theme toggle), and data are
#' inlined, so the file references no external hosts and works offline. The
#' palette follows the viewer's `prefers-color-scheme` by default; the in-page
#' toggle stamps a `data-theme` attribute on the root element that wins in both
#' directions.
#'
#' By default the source `x` is both read (via [read_sitemap()], for the URL
#' rows and per-source metadata) and validated (via [validate_sitemap()], for
#' the findings). To avoid re-fetching a URL source, or to render results you
#' have already computed, pass them via `urls` and/or `findings`; in that case
#' `x` is used only as the report's source label.
#'
#' @param x A single source: a sitemap URL (character) or a path to a
#'   local sitemap file. When both `urls` and `findings` are supplied, `x` is
#'   used only as the displayed source label.
#' @param output Optional path to write the HTML file to. When supplied, the
#'   report is written there (UTF-8) and the path is returned invisibly;
#'   otherwise the HTML is returned as an [htmltools::HTML] string.
#' @param mode `"strict"` (the default) or `"non-strict"`, passed to
#'   [validate_sitemap()] when `findings` is not supplied.
#' @param urls Optional precomputed [read_sitemap()] result (a tibble with the
#'   `sources` attribute). When `NULL` (the default) it is computed from `x`.
#' @param findings Optional precomputed [validate_sitemap()] findings tibble.
#'   When `NULL` (the default) it is computed from `x`.
#' @param audit Optional [audit_sitemap()] result supplying both the URL rows
#'   and the findings from a single pass (so a URL source is fetched once, not
#'   twice). It fills whichever of `urls`/`findings` you leave `NULL`; an
#'   explicit `urls` or `findings` still wins. `x` is then used only as the
#'   source label.
#' @param title The HTML document `<title>`. Defaults to a title derived from
#'   `x`.
#' @inheritParams read_sitemap
#' @inheritSection read_sitemap Internal errors
#' @return If `output` is supplied, the output path, invisibly. Otherwise, the
#'   report HTML as an [htmltools::HTML] character string.
#' @seealso [read_sitemap()] and [validate_sitemap()] for the underlying data.
#' @export
#' @examples
#' # Render a report for a local sitemap file to a temporary HTML file.
#' xml <- paste0(
#'   '<urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">',
#'   '<url><loc>https://example.com/</loc>',
#'   '<lastmod>2024-01-01</lastmod></url>',
#'   '<url><loc>https://example.com/about</loc></url>',
#'   '</urlset>'
#' )
#' path <- tempfile(fileext = ".xml")
#' writeLines(xml, path)
#' out <- tempfile(fileext = ".html")
#' report_sitemap(path, output = out)
#'
#' # Render directly from a sitemap URL (fetches twice: read + validate).
#' # report_sitemap("https://example.com/sitemap.xml", output = "report.html")
#'
#' # One report for several engines.
#' audit <- audit_sitemap(path, checks = c("google", "bing", "yandex"))
#' report_sitemap(path, audit = audit, output = out)
#'
#' # Reuse results you have already computed to avoid re-fetching.
#' # u <- read_sitemap("https://example.com/sitemap.xml")
#' # f <- validate_sitemap("https://example.com/sitemap.xml")
#' # report_sitemap(
#' #   "example.com", urls = u, findings = f, output = "report.html"
#' # )
report_sitemap <- function(
  x,
  output = NULL,
  mode = c("strict", "non-strict"),
  urls = NULL,
  findings = NULL,
  audit = NULL,
  title = NULL,
  user_agent = default_user_agent(),
  limits = fetch_limits(),
  index_limits = NULL,
  policy = request_policy(),
  offline = FALSE
) {
  user_agent <- check_user_agent_arg(user_agent, "user_agent")
  check_switch(offline, "offline")
  mode <- match.arg(mode)
  x <- report_source_input(x)
  output <- report_output_input(output)
  title <- report_title_input(title, x)
  index_limits <- resolve_index_limits(index_limits)
  urls <- report_urls_input(
    urls,
    audit,
    x,
    user_agent,
    limits,
    index_limits,
    policy,
    offline
  )
  findings <- report_findings_input(
    findings,
    audit,
    x,
    mode,
    user_agent,
    limits,
    index_limits,
    policy,
    offline
  )

  html <- report_render_html(
    source_label = report_source_label(x),
    urls = urls,
    findings = findings,
    mode = mode,
    title = title
  )

  report_return(html, output)
}
