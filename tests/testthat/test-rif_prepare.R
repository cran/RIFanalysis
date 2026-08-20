test_that("rif_prepare works", {

  df <- data.frame(
    Factor = c("A","B","C"),
    Count = c(10,5,1)
  )

  x <- rif_prepare(
    data = df,
    factor_col = "Factor",
    count_col = "Count"
  )

  expect_s3_class(x, "rif_tbl")

  expect_equal(
    nrow(x),
    3
  )

  expect_true(
    all(c(
      "factor",
      "count",
      "rank",
      "probability"
    ) %in% names(x))
  )

})
