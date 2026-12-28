# How this package looks up text: a missing value and the text "NA" are two
# values, on every version of R that the package supports. Base R 4.1.0 takes
# them for one where a text that is not ASCII is there too (#167). The functions
# below give what base R documents, without relying on base R for that.
#
# `match()`, `%in%`, `setdiff()`, `intersect()` and `setequal()` anywhere in R/
# are these functions where base R's own don't keep the two apart. Elsewhere
# .onLoad() takes them out, so that base R's answer: a large sitemap needs many
# small lookups. robotstxtr does the same.
#
# Functions of base R that look up text themselves don't come here: factor(),
# and with it split(), tapply(), table() and ave(), and merge(). Where the text
# is from a sitemap or the caller, give them the numbers that `match()` returns.
# Give `setdiff()` and `intersect()` text, not a factor.

# Look up values as `base::match()` does. Missing text matches missing text
# only.
text_match <- function(x, table, nomatch = NA_integer_, incomparables = NULL) {
  if (identical(incomparables, FALSE)) {
    incomparables <- NULL
  }
  if (is.factor(x)) {
    x <- as.character(x)
  }
  if (is.factor(table)) {
    table <- as.character(table)
  }
  by_text <- is_text_vector(x) &&
    is_text_vector(table) &&
    (anyNA(x) || anyNA(table))
  if (!by_text || !(is.null(incomparables) || identical(incomparables, NA))) {
    return(base::match(x, table, nomatch, incomparables))
  }
  given <- !is.na(x)
  listed <- which(!is.na(table))
  at <- rep.int(NA_integer_, length(x))
  at[given] <- listed[base::match(x[given], table[listed])]
  if (is.null(incomparables)) {
    at[!given] <- which(is.na(table))[1L]
  }
  at[is.na(at)] <- as.integer(nomatch)[1L]
  at
}

# Whether a vector is text, or a column without any value.
is_text_vector <- function(x) {
  is.character(x) || (is.logical(x) && all(is.na(x)))
}

text_in <- function(x, table) {
  text_match(x, table, nomatch = 0L) > 0L
}

text_setdiff <- function(x, y) {
  if (!is.character(x)) {
    return(base::setdiff(x, y))
  }
  x <- unique(as.vector(x))
  x[!text_in(x, y)]
}

text_intersect <- function(x, y) {
  if (!is.character(x) || !is.character(y)) {
    return(base::intersect(x, y))
  }
  x <- unique(as.vector(x))
  x[text_in(x, y)]
}

text_setequal <- function(x, y) {
  all(text_in(x, y)) && all(text_in(y, x))
}

# They stand here when the package is built, so that R's compiler doesn't put
# its own match() straight into the code.
match <- text_match
`%in%` <- text_in
setdiff <- text_setdiff
intersect <- text_intersect
setequal <- text_setequal

# Whether base R's match() keeps the text "NA" apart from a missing value, also
# beside text that isn't ASCII.
base_match_is_exact <- function() {
  text <- c("NA", "\u00e9", NA)
  identical(base::match(text, rev(text)), 3:1)
}

.onLoad <- function(libname, pkgname) {
  if (base_match_is_exact()) {
    own <- c("match", "%in%", "setdiff", "intersect", "setequal")
    rm(list = own, envir = topenv())
  }
}
