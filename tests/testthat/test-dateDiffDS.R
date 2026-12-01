test_that("differences accept dsOMOP Date columns and do not recycle", {
  x <- data.frame(start = as.Date(c("2020-01-01", "2020-03-01", NA)),
                  end = as.Date(c("2021-01-01", "2020-02-28", "2020-01-01")))
  expect_identical(dateDiffDS("x$start", "x$end"), c(366, 2, NA_real_))
  expect_identical(dateDiffDS("x$end", "x$start", "months"), c(366, 2, NA_real_) / 30.44)
  expect_identical(dateDiffDS("x$start", "x$end", "years", TRUE), c(1L, 0L, NA_integer_))
  a <- as.Date(character())
  expect_identical(dateDiffDS("a", "a"), numeric())
  expect_error(dateDiffDS("x$start", "a"), "lengths must match")
  a <- 1:3
  expect_error(dateDiffDS("x$start", "a"), "plain Date")
  expect_error(dateDiffDS("x$start", "x$end", "weeks"), "unit must be")
  expect_error(dateDiffDS("x$start", "x$end", as_integer = NA), "TRUE or FALSE")
  with_date_options({
    result <- dateDiffDS("x$start", "x$end", table.name = "x", column.name = "delta")
    expect_identical(result$delta, c(366, 2, NA_real_))
  }, datashield.privacyControlLevel = "permissive")
})
