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

# Whether R drops the top bit of a byte above 7f that has no mark, instead of
# refusing it: Windows does in the C locale and in its US-ASCII code page 20127,
# so "b\xb1.test" became the other host "b1.test". One byte tells: in every
# other session b1 is a character outside ASCII, or none (#129; from pslr's
# R/ascii.R).
session_drops_top_bit <- function() {
  identical(iconv(rawToChar(as.raw(0xb1)), from = "", to = "UTF-8"), "1")
}

# Text without a mark that is not UTF-8, read in the session's encoding, with NA
# for what is no text in it. Each element has a byte above 7f. A Latin-1 session
# is read as Windows-1252, as R reads text that is marked Latin-1: iconv() from
# "" makes control characters of 80 to 9f on Linux and macOS, so that "\x9a", an
# s with a caron to R, would spoil a host.
session_text_to_utf8 <- function(x) {
  if (length(x) == 0L || session_drops_top_bit()) {
    return(rep(NA_character_, length(x)))
  }
  session <- if (l10n_info()[["Latin-1"]]) "CP1252" else ""
  text <- iconv(x, from = session, to = "UTF-8")
  # On Windows a byte that has no character in the encoding, as 81 has none in
  # Windows-1252, becomes the control character of that number instead of NA.
  text[grepl("[\u0080-\u009f]", text, perl = TRUE)] <- NA_character_
  text
}

# `x`, text from the caller, as marked UTF-8, with NA for what is not readable:
# its bytes are not valid in the encoding it is marked with. Text without a mark
# is UTF-8 where its bytes are, or else text of the session's encoding, and text
# marked "bytes" is read as UTF-8. The bytes are checked before anything
# converts them, as R 4.1's enc2utf8() makes `<ff>` of a bad byte, and a check
# after it finds nothing (#126; from pslr's psl_readable_text()). The mark
# matters: text without one is converted once more by enc2utf8(), and sorting by
# bytes stops at it, as at a name from list.files().
readable_text <- function(x) {
  Encoding(x[Encoding(x) == "bytes"]) <- "UTF-8"
  mark <- Encoding(x)
  valid <- validUTF8(x)
  # iconv() and R differ from platform to platform on these five, which
  # windows-1252, R's reading of the mark, leaves undefined.
  undefined <- as.raw(c(0x81, 0x8d, 0x8f, 0x90, 0x9d))
  latin1 <- mark == "latin1"
  valid[latin1] <- vapply(
    x[latin1],
    function(s) !any(charToRaw(s) %in% undefined),
    NA
  )
  Encoding(x[valid & !latin1]) <- "UTF-8"
  native <- !valid & mark == "unknown"
  # nchar() is NA for text that a session of several bytes per character cannot
  # read, whatever the version of R.
  valid <- (valid | native) & !is.na(nchar(x, allowNA = TRUE))
  x[native] <- session_text_to_utf8(x[native])
  x[!valid] <- NA_character_
  enc2utf8(x)
}

# order() by the bytes of its keys, the same in every locale. Its radix method
# stops at text outside ASCII without a mark, as the name of a file can be in
# the C locale.
byte_order <- function(...) {
  keys <- lapply(list(...), function(x) {
    if (is.character(x)) {
      Encoding(x) <- "bytes"
    }
    x
  })
  do.call(order, c(keys, method = "radix"))
}

# Numbers written out in full, each for itself, whatever `options(OutDec =)` and
# `options(scipen =)` say. format() and as.character() follow both.
number_text <- function(x) {
  vapply(
    x,
    format,
    "",
    digits = 15L,
    scientific = FALSE,
    decimal.mark = ".",
    USE.NAMES = FALSE
  )
}

# As readable_text(), or an error that does not quote the text: an address may
# hold a login.
check_readable <- function(x, arg, class = "sitemapr_bad_input") {
  readable <- readable_text(x)
  if (anyNA(readable[!is.na(x)])) {
    abort(sprintf("`%s` must be valid UTF-8 text.", arg), class = class)
  }
  readable
}

# A value from the document as a message shows it: the start of a long one.
shown_value <- function(x, max = 200L) {
  long <- !is.na(x) & nchar(x) > max
  x[long] <- paste0(substr(x[long], 1L, max), "...")
  x
}
