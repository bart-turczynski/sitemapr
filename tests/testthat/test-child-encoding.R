# A sitemap that an index lists gets the encoding findings it gets when it is
# submitted alone (#70).

ce_utf16 <- function(text) {
  body <- iconv(text, "UTF-8", "UTF-16LE", toRaw = TRUE)[[1L]]
  c(as.raw(c(0xFF, 0xFE)), body)
}

ce_page <- function(body, type = "application/xml") {
  list(body = body, headers = list("Content-Type" = type))
}

ce_declared <- function(encoding) {
  paste0('<?xml version="1.0" encoding="', encoding, '"?>', op_urlset("1"))
}

# One child of every kind that has bytes, read or not.
ce_children <- list(
  "utf16.xml" = ce_page(ce_utf16(op_urlset("1"))),
  "utf16.xml.gz" = ce_page(
    op_gzip(ce_utf16(op_urlset("2"))),
    "application/gzip; charset=UTF-8"
  ),
  "latin.xml" = ce_page(ce_declared("ISO-8859-1")),
  "conflict.xml" = ce_page(ce_declared("UTF-8"), "text/xml; charset=latin1"),
  "clean.xml" = ce_page(ce_declared("UTF-8"), "text/xml; charset=utf-8"),
  "bad.txt" = ce_page(as.raw(c(0x68, 0xE9, 0x0A)), "text/plain"),
  "page.xml" = ce_page(ce_utf16("<!DOCTYPE html><html></html>")),
  "broken.xml" = ce_page(ce_utf16("<urlset><url>")),
  "cut.xml.gz" = ce_page(op_gzip(op_urlset("3"))[1:30], "application/gzip")
)

ce_encoding <- function(findings) {
  out <- as.data.frame(findings)
  out <- out[startsWith(out$code, "ENCODING_"), ]
  out <- out[c("code", "severity", "subject_ref", "message", "evidence")]
  rownames(out) <- NULL
  out[order(out$subject_ref, out$code), ]
}

test_that("a child has the encoding findings of the same file alone", {
  paths <- names(ce_children)
  nested <- list(
    "index.xml" = do.call(op_index, as.list(paths)),
    "top.xml" = ce_page(ce_utf16(op_index("index.xml")))
  )
  op_serve(c(ce_children, nested))
  alone <- lapply(op_url(paths), function(x) op_quiet(validate_sitemap(x)))
  alone <- ce_encoding(do.call(rbind, alone))
  # Each kind of finding is there, and the clean child has none.
  expect_in(
    c("ENCODING_NOT_UTF8", "ENCODING_CONFLICT", "ENCODING_BOM_DETECTED"),
    alone$code
  )
  clean <- op_url(c("clean.xml", "cut.xml.gz"))
  expect_length(intersect(clean, alone$subject_ref), 0L)

  index <- op_quiet(validate_sitemap(op_url("index.xml")))
  expect_equal(ce_encoding(index), alone, ignore_attr = "row.names")

  # Below a nested index, which has two of its own as a child.
  top <- ce_encoding(op_quiet(validate_sitemap(op_url("top.xml"))))
  own <- top$subject_ref == op_url("top.xml")
  expect_true(any(own))
  expect_equal(top[!own, ], alone, ignore_attr = "row.names")
})

test_that("audits and concurrent reads have the same encoding findings", {
  paths <- names(ce_children)
  op_serve(c(ce_children, "index.xml" = do.call(op_index, as.list(paths))))
  index <- op_url("index.xml")
  findings <- op_quiet(validate_sitemap(index))
  expect_gt(nrow(ce_encoding(findings)), 0L)
  for (active in c(1L, 4L)) {
    policy <- request_policy(max_active = active)
    again <- op_quiet(validate_sitemap(index, policy = policy))
    expect_identical(as.data.frame(again), as.data.frame(findings))
    for (collect in c(TRUE, FALSE)) {
      audit <- op_quiet(
        audit_sitemap(index, collect = collect, max_active = active)
      )
      expect_identical(
        as.data.frame(audit_findings(audit)),
        as.data.frame(findings)
      )
    }
  }
})

test_that("the manifest says which children were checked for encoding", {
  op_serve(c(ce_children, "index.xml" = op_index("clean.xml", "gone.xml")))
  verdict <- function(x) {
    checks <- check_verdicts(op_quiet(validate_sitemap(x)))
    checks[checks$code == "ENCODING_NOT_UTF8", ]
  }
  part <- verdict(op_url("index.xml"))
  expect_identical(part$verdict, "partial")
  expect_identical(part$missed[[1L]], "FETCH_FAILED")

  op_serve(c(ce_children, "index.xml" = op_index("clean.xml")))
  whole <- verdict(op_url("index.xml"))
  expect_identical(whole$verdict, "passed")
  expect_length(whole$missed[[1L]], 0L)
})

test_that("a text that does not decode leaves the encoding checks open", {
  op_serve(list(
    "index.xml" = op_index("bad.txt"),
    "bad.txt" = ce_page(as.raw(c(0xFF, 0xFE, 0x68, 0x0A)), "text/plain")
  ))
  codes <- c(
    "ENCODING_BOM_DETECTED",
    "ENCODING_NOT_UTF8",
    "ENCODING_CONFLICT",
    "ENCODING_BOM_DECLARATION_CONFLICT"
  )
  checks <- check_verdicts(validate_sitemap(op_url("index.xml")))
  checks <- checks[match(codes, checks$code), ]
  expect_identical(checks$verdict, rep("partial", 4L))
  expect_identical(unique(unlist(checks$missed)), "UNSUPPORTED_FORMAT")
})
