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

# ?sitemapr-options lists each option that the code reads, and no other. Not a
# test, because the built package has neither R/ nor man/.
code <- unlist(lapply(
  list.files("R", "[.]R$", full.names = TRUE),
  readLines,
  encoding = "UTF-8"
))
code <- paste(code[!grepl("^\\s*#", code)], collapse = " ")
found <- gregexpr("getOption\\(\\s*\"sitemapr[a-z_.]+\"", code)
read <- unique(sub(".*\"(.*)\"", "\\1", regmatches(code, found)[[1L]]))
help <- readLines("man/sitemapr-options.Rd", encoding = "UTF-8")
help <- paste(help, collapse = " ")
found <- gregexpr("sitemapr[.][a-z_.]+[a-z]", help)
listed <- unique(regmatches(help, found)[[1L]])
if (length(read) == 0L || !setequal(listed, read)) {
  odd <- c(setdiff(listed, read), setdiff(read, listed))
  cat(odd, sep = "\n")
  stop("?sitemapr-options and the code differ on these options", call. = FALSE)
}
cat("help words: PASS:", length(files), "files,", length(read), "options\n")
