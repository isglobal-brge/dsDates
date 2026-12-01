test_that("column addition preserves Dates and replaces exact names without recycling", {
  with_date_options({
    x <- data.frame(d = as.Date(c("2020-01-01", NA)))
    y <- as.Date(c("2020-02-29", "2021-01-01"))
    result <- addDateColumnDS(x, y, "new.date")
    expect_identical(result$new.date, y)
    expect_identical(result$d, x$d)
    expect_identical(addDateColumnDS(x, y, "d"), data.frame(d = y))
    expect_error(addDateColumnDS(x, y[1], "d"), "one value per row")
    expect_error(addDateColumnDS(x, c("private", "data"), "d"), "date or numeric")
    expect_error(addDateColumnDS(x, y, "bad();"), "simple object")
    expect_error(addDateColumnDS(as.matrix(x), y, "d"), "plain data.frame")
  }, datashield.privacyControlLevel = "permissive")
  with_date_options({
    expect_error(addDateColumnDS(data.frame(x = 1), 1, "d"), "requires permissive")
  }, datashield.privacyControlLevel = "strict")
  expect_false("cbind" %in% getNamespaceExports("dsDates"))
  expect_length(intersect(getNamespaceExports("dsDates"), ls(baseenv())), 0)
})
