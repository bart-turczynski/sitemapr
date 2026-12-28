# Deterministic comparison of two `sitemap_audit` objects (SITE-cprripyn).
#
# `compare_sitemap_audits()` diffs two audits component-by-component and reports
# added / removed / changed rows per component. It is built for CI drift
# monitoring: re-running the same audit twice MUST yield an empty diff, so the
# comparison is (a) order-independent (rows are matched by a stable identity
# key, never by position) and (b) insensitive to run-varying metadata.
#
# Volatile columns excluded from change detection. The only clearly run-varying
# column in any component contract is `sources$timing` (elapsed fetch seconds;
# see `source_metadata()` in R/fetch-config.R). It is keyed out of the "changed"
# comparison so that two runs of the same audit do not diff on wall-clock. There
# is no `fetched_at`/timestamp column in the current source-metadata contract;
# `profile_id`, `bytes`, `status`, and the redirect/namespace list-columns are
# deterministic content and ARE compared. The urls, problems and tree carry only
# content columns and no volatile fields. Of a finding only the severity is
# compared.

# An audit does not always have all rows: the cap cuts the findings of a code,
# and a streamed audit keeps no URLs. Then it has a record of them
# (R/row-digests.R), and what the comparison knows to have changed, without the
# rows to show it, is in the table `unlisted` of the result.

# Per-component comparison spec: how to identify a row (`key`) and which columns
# to ignore when deciding whether a matched row "changed" (`ignore`). A `key` of
# "*" means the row's whole content is its identity (set semantics: a row is
# either present or absent, never "changed") — used for problems, where one
# present in one audit and not the other is added/removed. Rows that are equal,
# or have the same key, are counted.
#
# A finding is identified by what the problem is and where, and only another
# severity, or other `rulesets` that it falls under, change it (#82, #83). Its
# other columns depend on the settings of the
# run, the words of its message and its hint included, and `settings` in the
# result tells those. `compare` names the only columns to compare, in place of
# `ignore`. Findings are compared ruleset by ruleset (audit_diff_findings()).
audit_diff_specs <- function() {
  list(
    urls = list(key = "loc", ignore = character(0)),
    findings = list(
      key = c("code", "subject_type", "subject_ref", "evidence"),
      compare = c("severity", "rulesets")
    ),
    sources = list(key = "requested_url", ignore = "timing"),
    problems = list(key = "*", ignore = character(0)),
    tree = list(
      key = c("sitemap_url", "parent_sitemap", "depth"),
      ignore = character(0)
    )
  )
}

# The value of a cell of a list column as text, so that such columns (images,
# evidence, redirect_chain and so on) can be compared. Two values share a text
# only where they say the same: text is in quotes, which are escaped inside it,
# a vector is in brackets and a list in braces, each value after its name. The
# order of the values counts, as parsing always gives the same one. The
# attributes of an XML element, such as the `hreflang` of a link, follow a list
# after "@", sorted, as their order means nothing (XML 1.0 section 3.1).
audit_diff_serialize_value <- function(x) {
  if (!is.list(x) && length(x) == 1L && is.null(names(x))) {
    return(audit_diff_quoted(x))
  }
  values <- if (is.list(x)) {
    vapply(seq_along(x), function(i) audit_diff_serialize_value(x[[i]]), "")
  } else {
    audit_diff_quoted(x)
  }
  named <- if (is.null(names(x))) logical(length(x)) else nzchar(names(x))
  values[named] <- paste0(
    audit_diff_quoted(names(x)[named]),
    "=",
    values[named]
  )
  values <- paste(values, collapse = ",")
  if (!is.list(x)) {
    return(paste0("[", values, "]"))
  }
  has <- audit_diff_attributes(x)
  paste0(
    "{",
    values,
    "}",
    if (length(has) > 0L) paste0("@", audit_diff_serialize_value(has))
  )
}

# The attributes of an XML element, in a fixed order.
audit_diff_attributes <- function(x) {
  has <- attributes(x)
  has <- has[!names(has) %in% c("names", "class", "row.names")]
  if (length(has) > 1L) has[byte_order(names(has))] else has
}

# audit_diff_cells() for values inside a cell: text in quotes, so that it equals
# no number, no missing value and nothing made of several values.
audit_diff_quoted <- function(x) {
  out <- audit_diff_cells(x)
  text <- !is.numeric(x) & !is.logical(x) & !is.na(x)
  out[text] <- paste0("\"", audit_diff_escape(out[text]), "\"")
  out
}

# `\` and `"` with a `\` before them. By bytes, as text that is not valid in its
# encoding can be in a sitemap; the mark that this puts on it is taken off.
audit_diff_escape <- function(x) {
  for (mark in c("\\", "\"")) {
    at <- grepl(mark, x, fixed = TRUE, useBytes = TRUE)
    if (any(at)) {
      escaped <- paste0("\\", mark)
      out <- gsub(mark, escaped, x[at], fixed = TRUE, useBytes = TRUE)
      Encoding(out) <- Encoding(x[at])
      x[at] <- out
    }
  }
  x
}

# audit_diff_serialize_value() of each cell of a list column. The evidence of
# findings has the same few fields in every cell, and there can be 50,000, so
# those are read a field at a time.
audit_diff_serialize_cells <- function(cells) {
  fields <- names(cells[[1L]])
  records <- all(nzchar(fields)) &&
    all(lengths(lapply(cells, attributes)) == 1L) &&
    all(vapply(cells, function(x) identical(names(x), fields), NA)) &&
    all(vapply(cells, is.list, NA))
  if (is.null(fields) || !records) {
    return(vapply(cells, audit_diff_serialize_value, ""))
  }
  parts <- lapply(seq_along(fields), function(i) {
    values <- lapply(cells, `[[`, i)
    # Values of one type, or unlist() would change some.
    type <- unique(vapply(values, typeof, ""))
    plain <- length(type) == 1L &&
      type != "list" &&
      all(lengths(values) == 1L) &&
      all(lengths(lapply(values, attributes)) == 0L)
    text <- if (plain) {
      audit_diff_quoted(unlist(values))
    } else {
      vapply(values, audit_diff_serialize_value, "")
    }
    paste0(audit_diff_quoted(fields[[i]]), "=", text)
  })
  paste0("{", do.call(paste, c(parts, sep = ",")), "}")
}

# The values of an atomic vector as text. as.character() follows
# `options(OutDec =)`, and R versions differ in how it writes a number.
audit_diff_cells <- function(x) {
  out <- if (is.double(x)) {
    sprintf("%.15g", as.vector(unclass(x)))
  } else {
    as.character(x)
  }
  out[is.na(x)] <- "<NA>"
  out
}

# `x` with a mark on its text in UTF-8. An audit made in the C locale has the
# name of a local file without one, which equals no marked name.
audit_diff_text <- function(x) {
  marked <- readable_text(x)
  ifelse(is.na(marked), x, marked)
}

# A per-row signature over `cols`, joined with the unit separator so distinct
# column layouts cannot collide. Returns a length-`nrow(df)` character vector
# (all-empty strings when `cols` is empty), independent of row order.
audit_diff_row_keys <- function(df, cols) {
  n <- nrow(df)
  if (length(cols) == 0L || n == 0L) {
    return(character(n))
  }
  parts <- lapply(cols, function(cn) {
    col <- df[[cn]]
    out <- if (is.list(col)) {
      # Most cells of most sitemaps have nothing.
      text <- character(n)
      full <- lengths(col) > 0L
      full[!full] <- vapply(
        col[!full],
        function(x) length(audit_diff_attributes(x)) > 0L,
        NA
      )
      if (any(full)) {
        text[full] <- audit_diff_serialize_cells(col[full])
      }
      text
    } else {
      audit_diff_cells(col)
    }
    audit_diff_text(out)
  })
  do.call(paste, c(parts, list(sep = "")))
}

# Deterministically order and slice the diff rows for one change class. A
# locale-independent radix sort on the key makes CI output reproducible.
audit_diff_slice <- function(df, idx, keyvec) {
  idx <- idx[byte_order(keyvec[idx])]
  out <- df[idx, , drop = FALSE]
  rownames(out) <- NULL
  out
}

# Resolve a spec `key` ("*" means "every column") against the actual frames.
audit_diff_key_cols <- function(spec_key, old_df, new_df) {
  if (identical(spec_key, "*")) {
    return(union(names(old_df), names(new_df)))
  }
  spec_key
}

# What identifies a finding and what can change of it, as one text per row. The
# cap records a digest of it for the rows it leaves out (findings_cut_record()).
audit_diff_finding_text <- function(findings) {
  spec <- audit_diff_specs()$findings
  audit_diff_row_keys(
    findings,
    c(spec$key, intersect(spec$compare, names(findings)))
  )
}

# Diff one component: match rows by identity key, then classify. `added` and
# `removed` are rows whose key the other table does not have as often; `changed`
# are rows with a key in both whose content (all columns except key and ignored)
# differs.
audit_diff_component <- function(old_df, new_df, spec) {
  sides <- audit_diff_sides(old_df, new_df, spec)
  audit_diff_changes(sides, audit_diff_left(sides))
}

# Both tables, each with the text of its rows' key, of their content, and of
# both.
audit_diff_sides <- function(old_df, new_df, spec) {
  key_cols <- audit_diff_key_cols(spec$key, old_df, new_df)
  content_cols <- intersect(
    spec$compare,
    intersect(names(old_df), names(new_df))
  )
  if (is.null(spec$compare)) {
    content_cols <- setdiff(names(new_df), c(key_cols, spec$ignore))
  }
  lapply(list(old = old_df, new = new_df), function(rows) {
    key <- audit_diff_row_keys(rows, key_cols)
    content <- audit_diff_row_keys(rows, content_cols)
    list(rows = rows, key = key, all = paste(key, content, sep = "\x1f"))
  })
}

# The rows of each side that have no equal on the other. Every row is used once:
# equal rows cancel out, one for one. In a fixed order, so that the pairs that
# audit_diff_changes() makes do not depend on the order of the rows.
audit_diff_left <- function(sides) {
  left <- function(a, b) {
    at <- audit_diff_unpaired(a$all, b$all)
    at[byte_order(a$all[at])]
  }
  list(old = left(sides$old, sides$new), new = left(sides$new, sides$old))
}

# What became of the rows `left` over: those with the same key are paired as
# changed, and the rest is added or removed.
audit_diff_changes <- function(sides, left) {
  old_key <- sides$old$key[left$old]
  new_key <- sides$new$key[left$new]
  removed <- audit_diff_unpaired(old_key, new_key)
  added <- audit_diff_unpaired(new_key, old_key)
  slice <- function(side, idx) audit_diff_slice(side$rows, idx, side$all)
  list(
    added = slice(sides$new, left$new[added]),
    removed = slice(sides$old, left$old[removed]),
    changed = slice(sides$new, left$new[setdiff(seq_along(left$new), added)])
  )
}

# Which of `x` are left when each of `y` takes away one equal to it.
audit_diff_unpaired <- function(x, y) {
  each <- function(v) paste(nth_of_equal(v), v)
  which(!each(x) %in% each(y))
}

# ---- rows that an audit does not have ----------------------------------------

# What changed, or may have, without a row that shows it: the `component`, its
# `subject` (a code of findings, or a sitemap of URLs), under which `rulesets`
# where not all were compared, how many rows the `old` and the `new` audit found
# of it, and whether it `changed`: TRUE, or NA where that cannot be told.
audit_diff_unlisted <- function(
  component = character(0),
  subject = character(0),
  old = numeric(0),
  new = numeric(0),
  changed = logical(0)
) {
  tibble::tibble(
    component = component,
    subject = subject,
    rulesets = rep(NA_character_, length(subject)),
    old = as.numeric(old),
    new = as.numeric(new),
    changed = changed
  )
}

# The diff of two `urls` tables. A streamed audit has none, so the sitemaps are
# compared by the record of their URLs, that of a collected audit by its rows.
audit_diff_urls <- function(old, new, spec) {
  if (!urls_streamed(old) && !urls_streamed(new)) {
    return(list(
      changes = audit_diff_component(old, new, spec),
      unlisted = audit_diff_unlisted()
    ))
  }
  before <- urls_record(old)
  after <- urls_record(new)
  unlisted <- if (is.null(before) || is.null(after)) {
    n <- c(urls_total(old), urls_total(new))
    # Another number is a change. The same number tells nothing.
    changed <- if (isTRUE(n[[1L]] != n[[2L]])) TRUE else NA
    audit_diff_unlisted("urls", NA_character_, n[[1L]], n[[2L]], changed)
  } else {
    audit_diff_sitemaps(before, after)
  }
  none <- audit_diff_component(old[0L, ], new[0L, ], spec)
  list(changes = none, unlisted = unlisted)
}

# The sitemaps whose URLs differ, by two records of them (digest_urls()).
audit_diff_sitemaps <- function(before, after) {
  keys <- union(before$key, after$key)
  keys <- keys[byte_order(keys)]
  value <- function(record, name, none) {
    out <- record[[name]][match(keys, record$key)]
    out[is.na(out)] <- none
    out
  }
  differs <- value(before, "digest", digest_none) !=
    value(after, "digest", digest_none)
  audit_diff_unlisted(
    rep("urls", sum(differs)),
    keys[differs],
    value(before, "rows", 0L)[differs],
    value(after, "rows", 0L)[differs],
    rep(TRUE, sum(differs))
  )
}

# The diff of two findings tables. The cap leaves out rows of a code, so a row
# that only one table has may be in both audits: with a problem fixed, the table
# has room for one that it left out before. So of a code that was cut, only what
# is sure is listed, and the records of its rows tell whether that is all.
#
# `recorded` says whether what each table tells of the cut is about its rows. It
# is not for the rows of one ruleset in a table of several: that one counts the
# rows left out under any. The row that tells of the cut is about the table, not
# about the site.
audit_diff_finding_tables <- function(
  old,
  new,
  spec,
  recorded = c(TRUE, TRUE)
) {
  tables <- list(old = old, new = new)
  sides <- lapply(tables, function(findings) {
    findings[!is_cut_note(findings$code), ]
  })
  sides <- audit_diff_sides(sides$old, sides$new, spec)
  same_columns <- ("rulesets" %in% names(old)) == ("rulesets" %in% names(new))
  cut <- Map(
    audit_diff_cut,
    tables,
    sides,
    recorded,
    same_columns
  )
  left <- audit_diff_left(sides)
  codes <- union(cut$old$code, cut$new$code)
  if (length(codes) == 0L) {
    return(list(
      changes = audit_diff_changes(sides, left),
      unlisted = audit_diff_unlisted()
    ))
  }
  codes <- codes[byte_order(codes)]
  full <- Map(audit_diff_full, sides, cut, list(codes))
  known <- !is.na(full$old$digest) & !is.na(full$new$digest)
  left <- audit_diff_sure(sides, left, cut, codes[known])
  list(
    changes = audit_diff_changes(sides, left),
    unlisted = audit_diff_rest(sides, left, full)
  )
}

# The codes of a table that were cut: how many rows the audit found of each, and
# their digest, NA where it is not known. The digest counts only while the table
# still has the rows that the cap kept, not after somebody changed it, and only
# for a table with the `same_columns` as the other.
audit_diff_cut <- function(findings, side, recorded, same_columns) {
  record <- findings_manifest(findings)$cut
  omitted <- findings_omitted(findings)
  # The cap leaves a row of each code, so a code without one is not cut.
  codes <- intersect(union(record$code, names(omitted)), side$rows$code)
  at <- side$rows$code %in% codes
  text <- audit_diff_finding_text(side$rows[at, ])
  shown <- digest_rows(text, side$rows$code[at])
  shown <- shown[match(codes, shown$key), ]
  total <- shown$rows + unname(omitted[codes])
  if (!recorded) {
    total[] <- NA
  }
  digest <- rep(NA_character_, length(codes))
  if (recorded && same_columns && !is.null(record)) {
    record <- record[match(codes, record$code), ]
    whole <- which(record$kept == shown$digest)
    total[whole] <- record$total[whole]
    digest[whole] <- record$digest[whole]
  }
  data.frame(code = codes, total = total, digest = digest)
}

# The same for each of `codes`, from the rows where the code was not cut.
audit_diff_full <- function(side, cut, codes) {
  at <- side$rows$code %in% setdiff(codes, cut$code)
  whole <- digest_rows(
    audit_diff_finding_text(side$rows[at, ]),
    side$rows$code[at]
  )
  out <- data.frame(
    code = c(cut$code, whole$key),
    total = c(cut$total, whole$rows),
    digest = c(cut$digest, whole$digest)
  )
  out <- out[match(codes, out$code), ]
  none <- is.na(out$code)
  out$code <- codes
  out$total[none] <- 0
  out$digest[none] <- digest_none
  out
}

# Of the rows `left` over, those that the other audit does not have for sure. In
# a code that was cut there, that is a row which comes before the last one that
# the cap kept: it would have been kept too. One that may be there, and all with
# its key, are left to `unlisted`.
#
# Where a table has no record of a code that is not in `known`, a row with
# another severity in the other table still counts as changed.
audit_diff_sure <- function(sides, left, cut, known) {
  sure <- function(side, other) {
    at <- left[[side]]
    rows <- sides[[side]]$rows[at, ]
    out <- !rows$code %in% cut[[other]]$code |
      audit_diff_before_cut(rows, sides[[other]]$rows, cut[[other]]$code)
    paired <- sides[[side]]$key[at] %in% sides[[other]]$key[left[[other]]]
    out | (paired & !rows$code %in% known)
  }
  is_sure <- list(old = sure("old", "new"), new = sure("new", "old"))
  open <- c(
    sides$old$key[left$old[!is_sure$old]],
    sides$new$key[left$new[!is_sure$new]]
  )
  Map(
    function(at, sure, side) at[sure & !side$key[at] %in% open],
    left,
    is_sure,
    sides
  )
}

# Which of `rows` come before the last row of their code in `kept`, a table that
# the cap cut at each of `codes`. The first row of each level a code fired at is
# kept wherever it is (findings_cap_keep()), so it does not count. It does show
# each severity that a row left out can have: the other audit may rate one row
# otherwise, so a row has to come first at the least of them.
audit_diff_before_cut <- function(rows, kept, codes) {
  out <- logical(nrow(rows))
  for (code in intersect(codes, rows$code)) {
    at <- which(rows$code == code)
    last <- kept[kept$code == code, ]
    least <- max(match(last$severity, findings_severity_order))
    last <- last[audit_diff_place(last), ]
    last <- utils::tail(last[duplicated(findings_level_key(last)), ], 1L)
    if (nrow(last) == 1L) {
      cols <- c("layer", "severity", "subject_ref")
      both <- rbind(
        as.data.frame(last)[cols],
        as.data.frame(rows)[at, cols]
      )
      both$severity[-1L] <- findings_severity_order[[least]]
      ord <- audit_diff_place(both)
      # A row equal to the last one in all that sorts may be on either side.
      same <- audit_diff_row_keys(both, cols)
      place <- match(same, same[ord])
      out[at] <- place[-1L] < place[[1L]]
    }
  }
  out
}

# The order of findings_sort() for rows of one code.
audit_diff_place <- function(findings) {
  byte_order(
    match(findings$layer, findings_layer_order),
    match(findings$severity, findings_severity_order),
    findings$subject_ref
  )
}

# The codes whose listed rows, those in `left`, do not explain the difference
# between the audits. `full` has what audit_diff_full() knows of each side.
audit_diff_rest <- function(sides, left, full) {
  codes <- full$old$code
  listed <- Map(
    function(side, at) {
      rows <- side$rows[at, ]
      found <- digest_rows(audit_diff_finding_text(rows), rows$code)
      digest <- found$digest[match(codes, found$key)]
      ifelse(is.na(digest), digest_none, digest)
    },
    sides,
    left
  )
  expected <- digest_add(full$old$digest, listed$old, -1)
  expected <- digest_add(expected, listed$new)
  known <- !is.na(full$old$digest) & !is.na(full$new$digest)
  changed <- ifelse(known, expected != full$new$digest, NA)
  # Without the records, another number is a change all the same.
  changed[which(!known & full$old$total != full$new$total)] <- TRUE
  at <- which(is.na(changed) | changed)
  audit_diff_unlisted(
    rep("findings", length(at)),
    codes[at],
    full$old$total[at],
    full$new$total[at],
    changed[at]
  )
}

# Says what changed without a row above that shows it, and what may have.
audit_diff_print_unlisted <- function(unlisted) {
  changed <- !is.na(unlisted$changed)
  audit_diff_print_subjects(
    "changed, in rows that an audit did not keep:",
    unlisted[changed, ]
  )
  audit_diff_print_subjects(
    "may have changed, as an audit has no record of all its rows:",
    unlisted[!changed, ]
  )
}

audit_diff_print_subjects <- function(head, rows, max = 10L) {
  n <- nrow(rows)
  if (n == 0L) {
    return(invisible())
  }
  rows <- utils::head(rows, max)
  number <- function(x) ifelse(is.na(x), "unknown", number_text(x))
  subject <- ifelse(is.na(rows$subject), "all sitemaps", rows$subject)
  text <- paste(
    ifelse(rows$component == "urls", "urls of", rows$component),
    subject
  )
  under <- !is.na(rows$rulesets)
  text[under] <- paste(text[under], "under", rows$rulesets[under])
  cat(sprintf("  %s\n", head))
  cat(
    sprintf("    %s: %s -> %s\n", text, number(rows$old), number(rows$new)),
    sep = ""
  )
  if (n > max) {
    cat(sprintf("    and %d more, in `unlisted`\n", n - max))
  }
}

# ---- rulesets ----------------------------------------------------------------

# The rules that an audit checked, one row for each with whether the `old` and
# the `new` audit did.
audit_diff_rulesets <- function(old, new) {
  old <- findings_rulesets(old$findings)
  new <- findings_rulesets(new$findings)
  names <- union(new, old)
  names <- names[order(match(names, sitemap_rulesets()))]
  tibble::tibble(ruleset = names, old = names %in% old, new = names %in% new)
}

# The diff of the findings of two audits with `rulesets`, from
# audit_diff_rulesets(). Audits that checked the same rules are compared as they
# are. So are findings that share none, such as those of validate_sitemap() and
# of validate_sitemap_ruleset() put into two sitemap_audit() calls (#82).
#
# Otherwise only the rules that both checked count. Under any other, a finding
# would be new or gone only because it was looked for in one of them. Each
# ruleset is compared on its own full table, and the differences are joined: the
# cap per code can leave a row out of the joined table of one audit for the sake
# of an engine that the other one did not check.
audit_diff_findings <- function(old, new, rulesets, spec) {
  shared <- rulesets$ruleset[rulesets$old & rulesets$new]
  if (length(shared) %in% c(0L, nrow(rulesets))) {
    return(audit_diff_finding_tables(old$findings, new$findings, spec))
  }
  # A row under one ruleset may still name the others of its audit.
  spec$compare <- "severity"
  views <- audit_diff_views(old, new, shared)
  diffs <- lapply(views, function(view) {
    audit_diff_finding_tables(view$old, view$new, spec, view$recorded)
  })
  list(
    changes = audit_diff_join_changes(lapply(diffs, `[[`, "changes"), spec),
    unlisted = audit_diff_join_unlisted(lapply(diffs, `[[`, "unlisted"))
  )
}

# The changes under several rulesets as one table each, with the `rulesets`.
audit_diff_join_changes <- function(diffs, spec) {
  if (length(diffs) == 1L) {
    return(diffs[[1L]])
  }
  key_of <- function(rows) {
    audit_diff_row_keys(rows, c(spec$key, spec$compare))
  }
  lapply(stats::setNames(nm = names(diffs[[1L]])), function(change) {
    rows <- join_rulesets(lapply(diffs, `[[`, change), key_of)
    audit_diff_slice(rows, seq_len(nrow(rows)), key_of(rows))
  })
}

# A code can have other numbers under each ruleset, and a row for each.
audit_diff_join_unlisted <- function(diffs) {
  rows <- do.call(rbind, unname(diffs))
  of <- rep(names(diffs), vapply(diffs, nrow, 0L))
  key <- paste(rows$subject, rows$old, rows$new, rows$changed)
  out <- rows[!duplicated(key), ]
  out$rulesets <- vapply(
    unique(key),
    function(x) toString(of[key == x]),
    "",
    USE.NAMES = FALSE
  )
  out
}

# The findings of two audits under each of the rules `shared`. Where one of them
# no longer has its full tables, the rows of both are used, so that like is
# compared with like. `recorded` says whether each is a whole table and not such
# rows, which the record of the table does not fit.
audit_diff_views <- function(old, new, shared) {
  full <- function(x) {
    audit_has_views(x) || length(findings_rulesets(x$findings)) == 1L
  }
  kept <- full(old) && full(new)
  view <- function(x, name) audit_view(x, name, kept && audit_has_views(x))
  one <- function(x) length(findings_rulesets(x$findings)) == 1L
  lapply(stats::setNames(nm = shared), function(name) {
    list(
      old = view(old, name),
      new = view(new, name),
      recorded = kept | c(one(old), one(new))
    )
  })
}

# Says which rules were compared, where only one of the audits checked others.
audit_diff_print_rulesets <- function(x) {
  rules <- x$rulesets
  both <- rules$old & rules$new
  if (all(both)) {
    return(invisible())
  }
  if (!any(both)) {
    cat("  rules: none in both audits, so all findings were compared\n")
    return(invisible())
  }
  only <- c(
    if (any(rules$old & !both)) {
      paste("only old:", toString(rules$ruleset[rules$old & !both]))
    },
    if (any(rules$new & !both)) {
      paste("only new:", toString(rules$ruleset[rules$new & !both]))
    }
  )
  cat(sprintf(
    "  rules compared: %s (%s)\n",
    toString(rules$ruleset[both]),
    paste(only, collapse = "; ")
  ))
}

# ---- settings ----------------------------------------------------------------

# The settings of both audits (run_settings()), one row per setting.
# "unknown" stands for one that an audit does not record: a finding table built
# by hand, or saved by a version before #82, records none.
# The attribute `unrecorded` names the audits without any, for print().
audit_diff_settings <- function(old, new) {
  unrecorded <- audit_diff_unrecorded(old, new)
  old <- findings_settings(old$findings)
  new <- findings_settings(new$findings)
  names <- union(names(new), names(old))
  value <- function(settings) {
    out <- unname(settings[names])
    if (is.null(out)) {
      out <- rep(NA_character_, length(names))
    }
    out
  }
  old <- value(old)
  new <- value(new)
  differs <- old != new
  old[is.na(old)] <- "unknown"
  new[is.na(new)] <- "unknown"
  out <- tibble::tibble(
    setting = as.character(names),
    old = old,
    new = new,
    differs = differs
  )
  attr(out, "unrecorded") <- unrecorded
  out
}

# Which audits have findings, but no record of the settings they came from.
audit_diff_unrecorded <- function(old, new) {
  unrecorded <- vapply(
    list(old = old, new = new),
    function(audit) is.null(findings_settings(audit$findings)),
    logical(1L)
  )
  # Without findings on either side, no setting can have mattered.
  rows <- nrow(old$findings) + nrow(new$findings)
  if (all(unrecorded) && rows == 0L) {
    return(character(0))
  }
  names(unrecorded)[unrecorded]
}

audit_diff_print_settings <- function(x) {
  unrecorded <- attr(x$settings, "unrecorded")
  if (length(unrecorded) > 0L) {
    which <- paste(unrecorded, collapse = " and ")
    cat(sprintf("  settings unknown: %s\n", which))
    return(invisible())
  }
  # NA is a setting that one of the audits does not record.
  differs <- x$settings$differs
  rows <- x$settings[is.na(differs) | differs, ]
  if (NROW(rows) > 0L) {
    cat("  settings differ:\n")
    cat(
      sprintf("    %s: %s -> %s\n", rows$setting, rows$old, rows$new),
      sep = ""
    )
  }
  invisible()
}

# ---- the diff object ---------------------------------------------------------

# Bare constructor for the classed diff object.
new_sitemap_audit_diff <- function(components, unlisted, settings, rulesets) {
  structure(
    list(
      components = components,
      unlisted = unlisted,
      settings = settings,
      rulesets = rulesets
    ),
    class = "sitemap_audit_diff"
  )
}

audit_diff_check_class <- function(x) {
  if (!inherits(x, "sitemap_audit_diff")) {
    abort(
      "`x` must be a `sitemap_audit_diff` object.",
      class = "sitemapr_bad_input"
    )
  }
  invisible(x)
}

# One row per component with its added / removed / changed row counts, and the
# number of its rows in `unlisted`, in the canonical component order.
audit_diff_counts <- function(x) {
  names_v <- names(x$components)
  count_class <- function(cls) {
    unname(vapply(
      names_v,
      function(n) nrow(x$components[[n]][[cls]]),
      integer(1L)
    ))
  }
  tibble::tibble(
    component = names_v,
    added = count_class("added"),
    removed = count_class("removed"),
    changed = count_class("changed"),
    unlisted = unname(findings_count_codes(x$unlisted$component, names_v))
  )
}

#' Compare two sitemap audits
#'
#' Deterministically diffs two [sitemap_audit()] objects component-by-component
#' and reports which rows were added, removed, or changed. Built for CI drift
#' monitoring (e.g. a scheduled job that flags when a site's sitemap audit
#' changes): comparing an audit to an identically-recomputed copy of itself
#' always yields an empty diff.
#'
#' Rows are matched by identity key, and those with the same key are counted, so
#' one of two that is gone is removed. Keys are `loc` for `urls`;
#' `requested_url` for `sources`; `sitemap_url` + `parent_sitemap` + `depth` for
#' `tree`; and the whole row for `problems`.
#'
#' A finding is identified by what the problem is and where: its `code`,
#' `subject_type`, `subject_ref` and `evidence`. The same problem with another
#' `severity` is changed. The other columns are not compared, as they depend on
#' the settings too: a message can name the engine, for example. A `subject_ref`
#' has the position of an entry, so a URL added at the top of a sitemap gives
#' the problems below it as removed and added.
#'
#' An audit does not always have all rows. It keeps 100 findings of a code
#' (`options(sitemapr.max_findings_per_code =)`), and a streamed one keeps no
#' URLs. It then has the number of all rows and a digest of them instead, for
#' each code and each sitemap. So the comparison still knows whether they
#' changed. A finding is listed as added or removed only if the other audit does
#' not have it for sure, and what else changed is in `unlisted`. An audit that
#' you put together from such tables with [sitemap_audit()] can lack the digest.
#' Then `unlisted` says that the rows may have changed. The finding
#' `REPORT_TRUNCATED`, which tells of the limit, is not compared.
#'
#' When the audits were made with different settings, for example under stricter
#' rules, a finding can be new or gone for that reason alone. The result
#' therefore has the settings of both, and `print()` shows those that differ.
#'
#' Of two audits made with other `checks` in [audit_sitemap()], only the
#' findings under the rules that both checked are compared, so that a new engine
#' does not look like a change on the site. The column `rulesets` then names
#' those a difference falls under. With the same engines in both audits, a
#' finding that falls under other rules than before is changed too. Checks other
#' than rules, such as `"robots"`, are a setting: their findings are new when
#' the second audit adds them.
#'
#' Change detection ignores run-varying metadata so re-running the same audit
#' does not show spurious diffs: the elapsed-fetch column `sources$timing` is
#' excluded from the comparison. All other columns of `urls`, `sources`,
#' `problems` and `tree` are compared.
#'
#' @param old,new `sitemap_audit` objects (the baseline and the new capture).
#' @param coverage Set to `TRUE` to interpret missing URLs using both audits'
#'   source evidence. For confirmation, save both [audit_sitemap()] captures
#'   with `coverage = TRUE`. Defaults to `FALSE`. No documents are fetched.
#' @return A `sitemap_audit_diff`: a classed list whose `components` element
#'   holds, for each of `urls`, `findings`, `sources`, `problems`, and `tree`, a
#'   list of `added`, `removed`, and `changed` tibbles (each carrying the
#'   component's columns, deterministically ordered by key). Use
#'   [audit_unchanged()] to test whether anything changed, and `summary()` for a
#'   per-component count table.
#'
#'   Its `unlisted` element is a tibble of what changed, or may have, without a
#'   row in `components` that shows it. It has a row per `subject`: a code of
#'   `findings`, or the address of a sitemap whose `urls` were streamed (`NA`
#'   for all of them). `old` and `new` are the numbers of rows that the audits
#'   found, `NA` where that is not known. `changed` is `TRUE`, or `NA` where the
#'   comparison cannot tell. `rulesets` names the rules, where only some of
#'   those that the audits checked were compared.
#'
#'   Its `settings` element is a tibble with a row per `setting` that decides
#'   which findings an audit has, its text in the `old` and the `new` audit, and
#'   whether it `differs`. A setting that an audit does not record, because it
#'   was saved by an earlier version or its findings were built or joined by
#'   hand, is `"unknown"`, and `differs` is `NA`. The settings come from the run
#'   that made the findings. The user agent and the request policy are not
#'   recorded.
#'
#'   Its `rulesets` element is a tibble with a row per `ruleset` that an audit
#'   checked, and whether the `old` and the `new` one did. The findings under
#'   those that both checked were compared, or all of them where the audits have
#'   no rules in common, as with findings joined by hand.
#'
#'   With `coverage = TRUE`, two extra tibbles accompany the components.
#'   `coverage` has one row with the `old` and `new` capture states and their
#'   `comparison`. Only complete captures with matching requests, redirects
#'   and tree lineage are comparable. A changed lineage is ambiguous.
#'   Failed, truncated, streamed, incomplete, ambiguous or unknown captures
#'   leave absence unobserved. Confirmation requires collected XML URL sets
#'   with matching per-source tree counts and source checks. Older audits and
#'   directly submitted leaves without tree counts lack this evidence.
#'
#'   `missing_urls` lists each exact `source_sitemap` and `loc` pair whose
#'   `new_count` is below its `old_count`, ordered by source and location.
#'   The `status` is `unobserved` unless the captures are comparable.
#'   Then `confirmed_absent` means the URL is missing throughout the new
#'   capture, `absent_from_source` means another source still lists it, and
#'   `fewer_occurrences` means this source still lists it. None implies
#'   deletion of the page from the site.
#' @seealso [sitemap_audit()] for the compared container, and
#'   [audit_unchanged()] for the "did anything change?" predicate.
#' @export
#' @examples
#' base <- paste0(
#'   '<urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">',
#'   "<url><loc>https://example.com/</loc></url>",
#'   "<url><loc>https://example.com/a</loc></url></urlset>"
#' )
#' moved <- paste0(
#'   '<urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">',
#'   "<url><loc>https://example.com/</loc></url>",
#'   "<url><loc>https://example.com/b</loc></url></urlset>"
#' )
#' p1 <- tempfile(fileext = ".xml")
#' p2 <- tempfile(fileext = ".xml")
#' writeLines(base, p1)
#' writeLines(moved, p2)
#'
#' old <- sitemap_audit(urls = read_sitemap(p1))
#' new <- sitemap_audit(urls = read_sitemap(p2))
#' d <- compare_sitemap_audits(old, new)
#' d
#' summary(d)
#'
#' # These partial audits lack evidence to confirm a removal.
#' interpreted <- compare_sitemap_audits(old, new, coverage = TRUE)
#' interpreted$coverage
#' interpreted$missing_urls
#'
#' # An audit compared with itself has an empty diff.
#' audit_unchanged(compare_sitemap_audits(old, old))
compare_sitemap_audits <- function(old, new, coverage = FALSE) {
  audit_diff_require_audit(old, "old")
  audit_diff_require_audit(new, "new")
  check_switch(coverage, "coverage")

  specs <- audit_diff_specs()
  rulesets <- audit_diff_rulesets(old, new)
  rest <- c("sources", "problems", "tree")
  components <- lapply(stats::setNames(nm = rest), function(nm) {
    audit_diff_component(old[[nm]], new[[nm]], specs[[nm]])
  })
  urls <- audit_diff_urls(old$urls, new$urls, specs$urls)
  findings <- audit_diff_findings(old, new, rulesets, specs$findings)
  components$urls <- urls$changes
  components$findings <- findings$changes
  out <- new_sitemap_audit_diff(
    components[audit_component_names()],
    rbind(urls$unlisted, findings$unlisted),
    audit_diff_settings(old, new),
    rulesets
  )
  if (coverage) {
    out$coverage <- audit_diff_coverage(old, new)
    out$missing_urls <- audit_missing_urls(old$urls, new$urls, out$coverage)
  }
  out
}

audit_diff_require_audit <- function(x, arg) {
  if (!inherits(x, "sitemap_audit")) {
    abort(
      sprintf("`%s` must be a `sitemap_audit` object.", arg),
      class = "sitemapr_bad_input"
    )
  }
  invisible(x)
}

#' Did a sitemap-audit comparison find any change?
#'
#' The "did anything change?" predicate for a [compare_sitemap_audits()] result:
#' `TRUE` when the two audits are identical (an empty diff), `FALSE` otherwise.
#' `FALSE` also stands for a comparison that cannot tell, because an audit has
#' no record of rows that it did not keep.
#' It is about the content only: two audits made with different settings are
#' unchanged when they found the same.
#'
#' @param x A `sitemap_audit_diff`, as returned by [compare_sitemap_audits()].
#' @return A length-one logical: `TRUE` if no rows were added, removed, or
#'   changed in any component, and `unlisted` is empty, else `FALSE`.
#' @seealso [compare_sitemap_audits()].
#' @export
#' @examples
#' xml <- paste0(
#'   '<urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">',
#'   "<url><loc>https://example.com/</loc></url></urlset>"
#' )
#' path <- tempfile(fileext = ".xml")
#' writeLines(xml, path)
#' audit <- sitemap_audit(urls = read_sitemap(path))
#'
#' audit_unchanged(compare_sitemap_audits(audit, audit))
audit_unchanged <- function(x) {
  audit_diff_check_class(x)
  sum(audit_diff_counts(x)[-1L]) == 0L
}

#' @param x,object,... A `sitemap_audit_diff` object and ignored extra
#'   arguments, for the `print()`/`summary()` methods.
#' @rdname compare_sitemap_audits
#' @export
print.sitemap_audit_diff <- function(x, ...) {
  counts <- audit_diff_counts(x)
  cat("<sitemap_audit_diff>\n")
  if (audit_unchanged(x)) {
    cat("  no changes\n")
    audit_diff_print_rulesets(x)
    audit_diff_print_settings(x)
    return(invisible(x))
  }
  for (i in seq_len(nrow(counts))) {
    cat(sprintf(
      "  %-9s +%d  -%d  ~%d\n",
      counts$component[[i]],
      counts$added[[i]],
      counts$removed[[i]],
      counts$changed[[i]]
    ))
  }
  audit_diff_print_unlisted(x$unlisted)
  audit_diff_print_rulesets(x)
  audit_diff_print_settings(x)
  invisible(x)
}

#' @rdname compare_sitemap_audits
#' @export
summary.sitemap_audit_diff <- function(object, ...) {
  audit_diff_counts(object)
}
