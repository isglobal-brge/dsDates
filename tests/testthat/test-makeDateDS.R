test_that("construction defaults missing components and preserves missing years", {
  x <- data.frame(y = c(2020, NA, 2021, 2022), m = c(2, 5, NA, 4), d = c(29, 1, 3, NA))
  expect_identical(makeDateDS("x$y", "x$m", "x$d"),
                   as.Date(c("2020-02-29", NA, "2021-01-03", "2022-04-01")))
  expect_identical(makeDateDS("x$y"), as.Date(c("2020-01-01", NA, "2021-01-01", "2022-01-01")))
  y <- c(NA_real_, NA_real_)
  expect_silent(result <- makeDateDS("y"))
  expect_true(all(is.na(result)))
  y <- numeric()
  expect_identical(makeDateDS("y"), as.Date(character()))
})

test_that("invalid calendars and fractional components become NA without diagnostics", {
  x <- data.frame(y = c(2021, 2020, 2020, Inf, 2020, 2020),
                  m = c(2, 13, 1, 1, 1.5, 1), d = c(29, 1, 1.5, 1, 1, 1))
  expect_silent(result <- makeDateDS("x$y", "x$m", "x$d"))
  expect_identical(is.na(result), c(TRUE, TRUE, TRUE, TRUE, TRUE, FALSE))
  expect_identical(result[6], as.Date("2020-01-01"))
})

test_that("POSIXct construction uses UTC, defaults, and fractional seconds", {
  x <- data.frame(y = rep(2020, 3), h = c(1, NA, 24), s = c(0.5, NA, 2))
  result <- makeDateDS("x$y", hour.name = "x$h", second.name = "x$s", format = "POSIXct")
  expect_identical(class(result), c("POSIXct", "POSIXt"))
  expect_identical(attr(result, "tzone"), "UTC")
  expect_equal(as.numeric(result), c(as.numeric(as.POSIXct("2020-01-01", tz = "UTC")) + c(3600.5, 0), NA))
  expect_error(makeDateDS("x$y", hour.name = "x$h"), "require POSIXct")
  expect_error(makeDateDS("x$y", format = "wrong"), "format must be")
  short <- 1
  expect_error(makeDateDS("x$y", "short"), "equal length")
  wrong <- "PRIVATE"
  expect_error(makeDateDS("wrong"), "numeric vectors")
  with_date_options({
    result <- makeDateDS("x$y", table.name = "x", column.name = "date")
    expect_identical(result$date, rep(as.Date("2020-01-01"), 3))
  }, datashield.privacyControlLevel = "permissive")
})
