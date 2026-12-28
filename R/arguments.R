# The arguments of the exported functions. What people give by its place comes
# first, then `...`, and then all others, which need their name. So their order
# can change, and a value in the wrong place or a misspelled name is an error
# (#149).

# Refuse whatever the `...` of the calling function got. Nothing is evaluated or
# shown but a name: a value can be an address with a login. As in
# rlang::check_dots_empty(), a comma after the last argument is no fault.
check_dots <- function(...) {
  given <- as.list(substitute(list(...)))[-1L]
  names <- names(given)
  if (is.null(names)) {
    names <- character(length(given))
  }
  given <- vapply(given, function(x) !identical(x, quote(expr = )), NA)
  names <- names[given | nzchar(names)]
  if (length(names) == 0L) {
    return(invisible())
  }
  call <- user_call()
  own <- if (is.null(call)) "This function" else sprintf("`%s`", format(call))
  named <- names[nzchar(names)]
  if (length(named) > 0L) {
    # What is no name in R can be an address, from a vector with names.
    word <- grepl("^[[:alnum:]._]{1,60}$", named[[1L]])
    named <- if (word) sprintf(" `%s`", named[[1L]]) else " of that name"
    abort(
      sprintf("%s has no argument%s.", own, named),
      class = "sitemapr_bad_input"
    )
  }
  first <- names(formals(rlang::caller_fn()))
  first <- first[seq_len(match("...", first) - 1L)]
  abort(
    sprintf(
      "%s takes %s by place. Give every other argument by its name.",
      own,
      paste0("`", first, "`", collapse = ", ")
    ),
    class = "sitemapr_bad_input"
  )
}

# Refuse the setting `arg`, which does nothing without `needs`: whoever gives it
# would think that it did.
refuse_unused <- function(arg, needs) {
  abort(
    sprintf("`%s` has no effect without %s.", arg, needs),
    class = "sitemapr_bad_input"
  )
}

# The same for the first of several settings that is given. `...` has a flag for
# each, by its name. A flag made from the caller's value can have names of its
# own, which may be addresses. In a list they don't mix with those here.
refuse_unused_any <- function(needs, ...) {
  given <- vapply(list(...), isTRUE, NA)
  if (any(given)) {
    refuse_unused(names(given)[given][[1L]], needs)
  }
}
