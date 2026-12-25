# The severity colors of the HTML report (`report_css`, R/report.R), read from
# the style sheet and checked with the contrast formula of WCAG 2.2 (1.4.3).

css_variables <- function(block) {
  pairs <- regmatches(
    block,
    gregexpr("--[a-z0-9-]+:#[0-9a-f]{6}", block)
  )[[1L]]
  colors <- sub("^.*:", "", pairs)
  names(colors) <- sub(":.*$", "", pairs)
  colors
}

# The variables that `selector` sets.
css_block <- function(css, selector) {
  start <- regexpr(selector, css, fixed = TRUE)
  expect_gt(start, 0L)
  rest <- substring(css, start + nchar(selector))
  css_variables(sub("[}].*$", "", rest))
}

relative_luminance <- function(color) {
  channel <- strtoi(substring(color, c(2L, 4L, 6L), c(3L, 5L, 7L)), 16L) / 255
  linear <- ifelse(
    channel <= 0.04045,
    channel / 12.92,
    ((channel + 0.055) / 1.055)^2.4
  )
  sum(linear * c(0.2126, 0.7152, 0.0722))
}

contrast_ratio <- function(a, b) {
  light <- c(relative_luminance(a), relative_luminance(b))
  (max(light) + 0.05) / (min(light) + 0.05)
}

severity_variables <- c(
  "--sev-fatal",
  "--sev-error",
  "--sev-warning",
  "--sev-info"
)

test_that("the contrast formula gives the known values", {
  expect_equal(contrast_ratio("#000000", "#ffffff"), 21)
  expect_equal(contrast_ratio("#777777", "#ffffff"), 4.48, tolerance = 0.001)
})

test_that("severity colors are readable on every dark background", {
  dark_blocks <- c(
    ":root:not([data-theme=\"light\"]){",
    ":root[data-theme=\"dark\"]{"
  )
  for (selector in dark_blocks) {
    colors <- css_block(report_css, selector)
    # The page, the table head, the code background, and the tiles that hold
    # the count per level.
    for (background in c("--bg", "--head", "--code", "--card")) {
      for (severity in severity_variables) {
        expect_gte(
          contrast_ratio(colors[[severity]], colors[[background]]),
          4.5,
          label = paste(selector, severity, "on", background)
        )
      }
    }
    expect_identical(anyDuplicated(colors[severity_variables]), 0L)
  }
  expect_identical(
    css_block(report_css, dark_blocks[[1L]]),
    css_block(report_css, dark_blocks[[2L]])
  )
})

test_that("the light mode keeps its severity colors", {
  expect_identical(
    css_block(report_css, "\n:root{")[severity_variables],
    c(
      "--sev-fatal" = "#b91c1c",
      "--sev-error" = "#dc2626",
      "--sev-warning" = "#d97706",
      "--sev-info" = "#6b7280"
    )
  )
})

test_that("severity words, codes and counts take the color of their level", {
  for (level in report_severity_levels) {
    rule <- paste0("{color:var(--sev-", level, ");}")
    expect_match(
      report_css,
      paste0(".smr-sevtext-", level, rule),
      fixed = TRUE
    )
    expect_match(report_css, paste0(".smr-code-", level, rule), fixed = TRUE)
    expect_match(
      report_css,
      paste0(".smr-sev-", level, " .smr-sev-num", rule),
      fixed = TRUE
    )
  }
})
