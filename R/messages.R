# The words of a message (#141).
#
# A message quotes addresses and values that a sitemap, a robots.txt or a server
# wrote. Printed in a terminal, a control character among them can clear the
# screen, write a line that looks like one of ours, or turn the direction of the
# text. So every message is cleaned where it is made, by message_text(): that of
# a finding in build_findings(), of a problem in parse_problems(), and of a
# condition in abort() and warn(), which are the only way here to signal one. A
# test looks for a call that goes around them. The columns with data, such as
# `loc`, `subject_ref` and an excerpt, keep what the document says.

# `x` with these characters percent-encoded, byte by byte: the control
# characters (C0, DEL and C1) and the marks of bidirectional text. The space
# goes with them, as an address that nobody can read could otherwise write words
# of its own; `space = FALSE` leaves it, for text that is no address. `lines`,
# one or one per text, leaves line feeds.
escape_controls <- function(x, space = TRUE, lines = FALSE) {
  codes <- setdiff(
    message_controls,
    c(if (!space) 0x20L, if (any(lines)) 0x0aL)
  )
  x <- escape_matches(x, intToUtf8(codes, multiple = TRUE))
  one <- !rep_len(lines, length(x))
  if (any(lines)) {
    x[one] <- gsub("\n", "%0A", x[one], fixed = TRUE)
  }
  x
}

message_controls <- c(
  0x01:0x20,
  0x7f:0x9f,
  0x061c,
  0x200e:0x200f,
  0x202a:0x202e,
  0x2066:0x2069
)

# Each character in `chars` is replaced on its own, over all of `x`: one text
# can hold a million, and gregexpr() with regmatches() takes the square of that.
# A sitemap can also have 50,000 messages, and most have none.
escape_matches <- function(x, chars) {
  hit <- grep(paste0("[", paste(chars, collapse = ""), "]"), x, perl = TRUE)
  for (char in if (length(hit) > 0L) chars) {
    x[hit] <- gsub(char, escape_bytes(charToRaw(char)), x[hit], fixed = TRUE)
  }
  x
}

escape_bytes <- function(bytes) {
  paste(sprintf("%%%02X", as.integer(bytes)), collapse = "")
}

# The bytes above ASCII of a text that is not valid UTF-8, percent-encoded:
# which of R's own functions stop at one differs from version to version (#126).
escape_invalid <- function(x) {
  for (i in which(!is.na(x) & !validUTF8(x))) {
    bytes <- charToRaw(x[i])
    text <- rawToChar(bytes, multiple = TRUE)
    high <- bytes > as.raw(0x7f)
    text[high] <- sprintf("%%%02X", as.integer(bytes[high]))
    x[i] <- paste(text, collapse = "")
  }
  x
}

# A message as anyone can print it. `lines` is TRUE for one that ends in the
# text of a condition: that has line breaks of its own before each cause, and
# went through here when it was signaled. In a session with colors, rlang puts
# the codes for them into that text, and they are left out. Names, as of
# bullets, stay.
message_text <- function(x, lines = FALSE) {
  # What cannot be read is escaped as it is: enc2utf8() drops the top bit of its
  # bytes in the C locale of Windows, and R 4.1's writes them as `<ff>`.
  text <- readable_text(x)
  unread <- is.na(text) & !is.na(x)
  text[unread] <- escape_invalid(x[unread])
  x[] <- text
  if (any(lines)) {
    x[] <- gsub("\033\\[[0-9;]*m", "", x)
  }
  x[] <- escape_controls(x, FALSE, lines)
  x
}

# rlang::abort() and rlang::warn(), with a message that anyone can print, and
# with the classes that all our errors and warnings share. They signal from the
# function that calls them.
abort <- function(
  message,
  ...,
  class = NULL,
  parent = NULL,
  lines = FALSE,
  call = user_call()
) {
  rlang::abort(
    message_text(message, lines),
    ...,
    class = error_classes(class),
    parent = clean_cause(parent),
    call = call,
    .frame = rlang::caller_env()
  )
}

# The function of ours that the user called, as the call that an error names: a
# name such as check_limits_arg() tells them nothing. Without its arguments, one
# of which can be a policy with a token.
user_call <- function() {
  ours <- getNamespaceExports("sitemapr")
  for (call in sys.calls()) {
    name <- rlang::call_name(call)
    if (!is.null(name) && name %in% ours) {
      return(rlang::call2(name))
    }
  }
  NULL
}

warn <- function(message, ..., class = NULL, parent = NULL, lines = FALSE) {
  rlang::warn(
    message_text(message, lines),
    ...,
    class = c(class, "sitemapr_warning"),
    parent = clean_cause(parent)
  )
}

# The error of a dependency, with a message that anyone can print. rlang shows
# it below ours, and so do the messages of the causes it has itself. NULL for
# none.
clean_cause <- function(cnd) {
  if (!inherits(cnd, "condition")) {
    return(cnd)
  }
  if (is.character(cnd$message)) {
    cnd$message <- message_text(cnd$message, lines = TRUE)
  }
  if (!is.null(cnd$parent)) {
    cnd$parent <- clean_cause(cnd$parent)
  }
  cnd
}

# Give a warning of a dependency's again, with a message that anyone can print.
# The parser ends some with a line feed.
hand_on_warning <- function(cnd) {
  cnd$message <- message_text(sub("\n+$", "", conditionMessage(cnd)))
  warning(cnd)
}
