# The exported functions and their arguments against exported-surface.md (#149).

skip_on_cran()

surface_table <- function(heading) {
  lines <- readLines(test_path("exported-surface.md"), encoding = "UTF-8")
  lines <- lines[seq_along(lines) > match(paste("##", heading), lines)]
  ends <- grep("^## ", lines)
  if (length(ends) > 0L) {
    lines <- lines[seq_len(ends[[1L]] - 1L)]
  }
  # The rows start with a name in code.
  rows <- grep("^\\| `", lines, value = TRUE)
  cells <- strsplit(sub(" \\|$", "", sub("^\\| ", "", rows)), " | ", TRUE)
  values <- vapply(cells, `[[`, "", 2L)
  names <- vapply(cells, `[[`, "", 1L)
  stats::setNames(values, gsub("`", "", names, fixed = TRUE))
}

surface_formals <- function() {
  exports <- sort(getNamespaceExports("sitemapr"), method = "radix")
  lapply(stats::setNames(nm = exports), function(name) {
    as.list(formals(getExportedValue("sitemapr", name)))
  })
}

test_that("the table has every exported function with its arguments", {
  now <- vapply(
    surface_formals(),
    function(args) {
      if (length(args) == 0L) "none" else sprintf("`%s`", toString(names(args)))
    },
    ""
  )
  expect_identical(surface_table("Functions"), now)
})

test_that("each argument name has one meaning and one default", {
  args <- surface_formals()
  names <- unlist(lapply(args, names), use.names = FALSE)
  meanings <- surface_table("Arguments")
  expect_named(meanings, sort(setdiff(names, "..."), method = "radix"))
  expect_identical(anyDuplicated(meanings), 0L)

  # `quote(expr = )`, an argument without a default, is "" here.
  defaults <- vapply(
    unlist(unname(args), recursive = FALSE),
    deparse1,
    ""
  )
  several <- tapply(defaults, names, function(x) length(unique(x)) > 1L)
  expect_named(
    surface_table("Names with more than one default"),
    sort(names(several)[several], method = "radix")
  )
})

test_that("only what is given by place stands before the dots", {
  args <- lapply(surface_formals(), names)
  dots <- Filter(function(x) "..." %in% x, args)
  before <- lapply(dots, function(x) x[seq_len(match("...", x) - 1L)])
  expect_true(all(lengths(before) <= 3L))
  # Whoever takes a policy or limits has too many arguments for their places.
  takes <- vapply(args, function(x) any(c("policy", "limits") %in% x), NA)
  expect_identical(setdiff(names(args)[takes], names(dots)), character(0))
})
