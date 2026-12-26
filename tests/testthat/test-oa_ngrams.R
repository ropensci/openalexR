test_that("oa_ngrams is deprecated and returns a zero-row tibble", {
  expect_warning(
    res <- oa_ngrams(
      works_identifier = c("W1964141474", "W1963991285"),
      verbose = TRUE
    ),
    regexp = "deprecated",
    class = if (getRversion() >= "3.6.0") "deprecatedWarning"
  )

  expect_s3_class(res, "tbl_df")
  expect_equal(nrow(res), 0L)
  expect_named(res, c("id", "doi", "count", "ngrams"))
  expect_type(res$ngrams, "list")
})

test_that("oa_ngrams warns even when called with no arguments", {
  expect_warning(
    res <- oa_ngrams(),
    regexp = "deprecated",
    class = if (getRversion() >= "3.6.0") "deprecatedWarning"
  )
  expect_equal(nrow(res), 0L)
})
