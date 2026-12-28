# Report section: the folders of the URLs, as a tree that opens and closes.
#
# An address decides how deep the tree is, and a hostile one can have thousands
# of folders. So nothing here calls itself: the tree is a table with a row per
# node, built one level at a time from the top, and written from the bottom.

# The URLs the tree is built from, and how many folders it goes down. What is
# deeper is one entry with the rest of the path: each level repeats a part of
# every address, and a browser stops nesting at some hundred elements.
report_tree_cap <- 10000L
report_tree_levels <- 20L

# The folders and the file in the path of each URL: no scheme, host, query or
# fragment, and no empty names.
report_path_segments <- function(loc) {
  path <- sub("^[a-zA-Z][a-zA-Z0-9+.-]*://[^/]+", "", loc)
  path <- sub("[?#].*$", "", path)
  parts <- strsplit(path, "/", fixed = TRUE)
  n <- lengths(parts)
  each <- rep(seq_along(parts), n)
  parts <- as.character(unlist(parts))
  full <- nzchar(parts)
  parts <- parts[full]
  unname(split(parts, factor(each[full], levels = seq_along(n))))
}

# A data frame of the nodes, a parent always before its children: `parent`, the
# row of the folder it is in (0 for none), its `level`, `name` and the `count`
# of URLs under it.
report_tree_nodes <- function(locs, levels = report_tree_levels) {
  segments <- report_path_segments(locs)
  if (sum(lengths(segments)) == 0L) {
    return(NULL)
  }
  deep <- which(lengths(segments) > levels)
  segments[deep] <- lapply(segments[deep], function(x) {
    top <- seq_len(levels - 1L)
    c(x[top], paste(x[-top], collapse = "/"))
  })
  parts <- list()
  n <- 0L
  at <- integer(length(segments))
  for (level in seq_len(max(lengths(segments)))) {
    left <- lengths(segments) >= level
    segments <- segments[left]
    at <- at[left]
    name <- vapply(segments, `[[`, "", level)
    key <- paste(at, name)
    first <- which(!duplicated(key))
    node <- match(key, key[first])
    parts[[level]] <- data.frame(
      parent = at[first],
      level = rep(level, length(first)),
      name = name[first],
      count = tabulate(node, length(first))
    )
    at <- n + node
    n <- n + length(first)
  }
  out <- do.call(rbind, parts)
  attr(out, "joined") <- length(deep) > 0L
  out
}

# The nodes as HTML: folders with the most URLs first, then by name.
report_tree_html <- function(nodes) {
  label <- paste0(
    "<span class=\"smr-tree-name\">/",
    htmltools::htmlEscape(enc2utf8(nodes$name)),
    "</span><span class=\"smr-badge\">",
    report_count(nodes$count),
    "</span>"
  )
  leaf <- sprintf("<div class=\"smr-tree-leaf\">%s</div>", label)
  open <- paste0(
    "<details class=\"smr-tree-node\"><summary>",
    "<span class=\"smr-tree-toggle\">[+]</span>",
    label,
    "</summary>"
  )
  inside <- rep(NA_character_, nrow(nodes))
  for (level in rev(seq_len(max(nodes$level)))) {
    at <- which(nodes$level == level)
    at <- at[byte_order(nodes$parent[at], -nodes$count[at], nodes$name[at])]
    html <- ifelse(
      is.na(inside[at]),
      leaf[at],
      paste0(open[at], inside[at], "</details>")
    )
    parent <- nodes$parent[at]
    joined <- vapply(split(html, parent), paste, "", collapse = "\n")
    if (level == 1L) {
      return(htmltools::HTML(joined[[1L]]))
    }
    inside[as.integer(names(joined))] <- joined
  }
}

report_url_tree <- function(urls) {
  locs <- urls$loc[!is.na(urls$loc)]
  n <- length(locs)
  nodes <- report_tree_nodes(utils::head(locs, report_tree_cap))
  if (is.null(nodes)) {
    return(NULL)
  }
  note <- c(
    if (n > report_tree_cap) {
      sprintf(
        "Tree built from the first %s of %s URLs.",
        report_count(report_tree_cap),
        report_count(length(urls$loc))
      )
    },
    if (attr(nodes, "joined")) {
      sprintf(
        "What is more than %d folders deep is one entry.",
        report_tree_levels
      )
    }
  )
  htmltools::tags$section(
    class = "smr-section",
    htmltools::tags$h2("URL structure"),
    if (length(note) > 0L) {
      htmltools::tags$p(class = "smr-note", paste(note, collapse = " "))
    },
    htmltools::tags$div(class = "smr-tree", report_tree_html(nodes))
  )
}
