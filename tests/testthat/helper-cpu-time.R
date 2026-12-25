# Tests that guard against slow code measure processor time: the clock also
# counts what everything else on the machine does (#130).

# The processor seconds that `expr` takes, those of its child processes
# included (NA on Windows).
cpu_time <- function(expr) {
  spent <- system.time(expr)
  sum(
    spent[c("user.self", "sys.self", "user.child", "sys.child")],
    na.rm = TRUE
  )
}

# Expect run(make(n)) to take time in proportion to `n`, and give its value.
# The same work at a sixteenth of the size sets the measure, so no speed of a
# machine is assumed: at `n`, linear code takes 16 times as long, and code that
# grows with the square 256 times. Up to 64 times passes. A time under 0.02 s
# says little and counts as that. Making the input is not measured.
expect_linear_time <- function(run, make, n) {
  few <- make(n %/% 16)
  all <- make(n)
  base <- max(0.02, cpu_time(run(few)))
  spent <- cpu_time(value <- run(all))
  testthat::expect(
    spent <= 64 * base,
    sprintf(
      "%.0f items took %.2f s of processor time, a sixteenth of them %.2f s.",
      n,
      spent,
      base
    )
  )
  value
}
