# An index that was submitted to Google submits the sitemaps it lists (#118,
# ADR-009 §1). So the context of a call holds for what an index lists.

skip_if_not_installed("httr2")

si_scope <- function(findings) {
  sort(findings$subject_ref[findings$code == "PROTOCOL_URL_OUT_OF_SCOPE"])
}

si_pages <- list(
  "deep/index.xml" = op_index("deep/child.xml"),
  # A page above the folder of the sitemap, and one on another site.
  "deep/child.xml" = rs_urls(op_url("up"), paste0(rs_other, "p"))
)

test_that("Google takes the sitemaps of a submitted index as submitted", {
  op_serve(si_pages)
  index <- op_url("deep/index.xml")
  pages <- op_url("deep/child.xml#entry:", 1:2)
  scope <- function(engine, context) {
    found <- validate_sitemap_ruleset(index, engine, ruleset_context = context)
    audit <- audit_sitemap(index, checks = engine, ruleset_context = context)
    expect_identical(audit_findings(audit, engine), found)
    # The column names the context that the rules were applied with.
    for (named in found$context) {
      expect_identical(named, unclass(context))
    }
    si_scope(found)
  }

  expect_identical(scope("google", ruleset_context()), pages)
  # The folder does not count, and another site only with proof for it.
  expect_identical(scope("google", ruleset_context_gsc(op_site)), pages[[2L]])
  expect_identical(scope("google", ruleset_context_gsc(rs_other)), character())
  # A robots.txt that names the index is proof for another site, and does not
  # lift the folder rule (#121).
  expect_identical(scope("google", ruleset_context_robots()), pages[[1L]])
  # No other engine documents this.
  expect_identical(scope("bing", ruleset_context_gsc(op_site)), pages)
  expect_identical(scope("yandex", ruleset_context_gsc(op_site)), pages)
})

test_that("a listed sitemap checked alone has the context of its own call", {
  op_serve(si_pages)
  child <- op_url("deep/child.xml")
  found <- validate_sitemap_ruleset(
    child,
    "google",
    ruleset_context = ruleset_context_child()
  )
  expect_identical(si_scope(found), paste0(child, "#entry:", 1:2))
})
