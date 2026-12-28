#!/usr/bin/env Rscript

# Help, README and vignette without the words of this repository (run by the
# merge gate, cheap_gates in .fleet-ci.yml).
#
# A user of the installed package has no docs/ folder, and can't look up the
# number of a design decision or of an old issue (#158). NEWS.md is left out:
# its references are links to the tracker.

files <- c(
  list.files("man", "[.]Rd$", full.names = TRUE),
  "README.Rmd",
  list.files("vignettes", "[.]Rmd$", full.names = TRUE)
)
if (length(files) < 3L || !all(file.exists(files))) {
  stop("no help found (run from the package root).", call. = FALSE)
}

# "docs/" as a folder of the repository, not as a part of a web address.
pattern <- "ADR-[0-9]|SITE-[a-z]|SEOR-[a-z]|(^|[^/a-z.-])docs/|sitemap-spec"

hits <- unlist(lapply(files, function(file) {
  text <- readLines(file, encoding = "UTF-8", warn = FALSE)
  text <- paste(text, collapse = "\n")
  # A comment in README.Rmd is for its authors.
  text <- gsub("(?s)<!--.*?-->", "", text, perl = TRUE)
  lines <- strsplit(text, "\n", fixed = TRUE)[[1L]]
  sprintf("%s: %s", file, grep(pattern, lines, value = TRUE, perl = TRUE))
}))
if (length(hits)) {
  cat(hits, sep = "\n")
  stop("the lines above name something only this repository has", call. = FALSE)
}
cat("check-help-words: PASS:", length(files), "files\n")
