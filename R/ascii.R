# Locale-independent ASCII case folding (SITE-rkstwdsr, fleet sweep
# SEOR-rxxuzhmc; modeled on pslr's R/ascii.R, pslr f322d57).
#
# Base R's tolower() and toupper() follow the session's LC_CTYPE. Under a
# Turkish or Azeri locale on glibc, "I" lowercases to the dotless "ı" and "i"
# uppercases to the dotted "İ", so a comparison on a protocol string fails
# silently: "TEXT/HTML" stops matching "text/html", "ICANN" stops matching
# "icann". Every string sitemapr folds (schemes, hosts, content types, header
# and attribute names, `rel` tokens, hreflang tags, encoding labels, file
# extensions) is ASCII by definition or compared against ASCII constants, so
# only A-Z and a-z are mapped and anything else passes through unchanged.
# .lintr bans tolower(), toupper() and casefold() so a new call site cannot
# reintroduce the locale dependence.
ascii_lower <- function(x) {
  chartr(paste(LETTERS, collapse = ""), paste(letters, collapse = ""), x)
}

ascii_upper <- function(x) {
  chartr(paste(letters, collapse = ""), paste(LETTERS, collapse = ""), x)
}

# trimws() in time linear in the text. Its pattern for the right side is tried
# from every space of a run and scans to the end of the run each time, so one
# value with 100 kB of inner spaces takes minutes, and a remote sitemap decides
# what its values hold (#91). The lookbehind tries each run once.
trim_space <- function(x) {
  x <- sub("^[ \\t\\r\\n]+", "", x, perl = TRUE)
  sub("(?<![ \\t\\r\\n])[ \\t\\r\\n]++\\z", "", x, perl = TRUE)
}

# `x`, text from the caller, with NA for what is not readable: its bytes are not
# valid in the encoding it is marked with, or in the session's when it has no
# mark. Text marked "bytes" is read as UTF-8. The bytes are checked before
# anything converts them, as R 4.1's enc2utf8() makes `<ff>` of a bad byte, and
# a check after it finds nothing (#126; modeled on pslr's psl_readable_text()).
readable_text <- function(x) {
  Encoding(x[Encoding(x) == "bytes"]) <- "UTF-8"
  mark <- Encoding(x)
  valid <- validUTF8(x)
  native <- !valid & mark == "unknown"
  valid[native] <- !is.na(iconv(x[native], from = "", to = "UTF-8"))
  # iconv() and R differ from platform to platform on these five, which
  # windows-1252, R's reading of the mark, leaves undefined.
  undefined <- as.raw(c(0x81, 0x8d, 0x8f, 0x90, 0x9d))
  latin1 <- mark == "latin1"
  valid[latin1] <- vapply(
    x[latin1],
    function(s) !any(charToRaw(s) %in% undefined),
    NA
  )
  # In a session that is not UTF-8, valid UTF-8 without a mark is text of the
  # session's encoding, which may not have these characters.
  valid <- valid & !is.na(nchar(x, allowNA = TRUE))
  x[!valid] <- NA_character_
  x
}

# As readable_text(), or an error that does not quote the text: an address may
# hold a login.
check_readable <- function(x, arg, class = "sitemapr_bad_input") {
  readable <- readable_text(x)
  if (anyNA(readable[!is.na(x)])) {
    rlang::abort(sprintf("`%s` must be valid UTF-8 text.", arg), class = class)
  }
  readable
}

# A value from the document as a message shows it: the start of a long one.
shown_value <- function(x, max = 200L) {
  long <- !is.na(x) & nchar(x) > max
  x[long] <- paste0(substr(x[long], 1L, max), "...")
  x
}
