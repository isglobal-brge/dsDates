test_that("conversion accepts plain dsOMOP Dates and base vectors", {
  x <- data.frame(date = as.Date(c("2020-02-29", NA)), text = c("29/02/2020", "bad"))
  expect_identical(class(x$date), "Date")
  expect_identical(asDateDS("x$date"), x$date)
  expect_identical(asDateDS("x$text", "25642f256d2f2559"), x$date)
  days <- c(0L, 1L, NA_integer_)
  expect_identical(asDateDS("days"), as.Date(c("1970-01-01", "1970-01-02", NA)))
  expect_identical(asDateDS("days", origin = "2000-01-01"),
                   as.Date(c("2000-01-01", "2000-01-02", NA)))
  x <- c("private invalid value", NA_character_)
  expect_silent(result <- asDateDS("x"))
  expect_identical(result, as.Date(c(NA_character_, NA_character_)))
  x <- character()
  expect_identical(asDateDS("x"), as.Date(character()))
  x <- TRUE
  expect_error(asDateDS("x"), "Input must be")
  expect_error(asDateDS("x", origin = "2020-02-30"), "valid YYYY-MM-DD")
})

test_that("conversion adds columns without recycling or temporary assignment", {
  with_date_options({
    x <- data.frame(text = c("2020-01-01", NA))
    result <- asDateDS("x$text", table.name = "x", column.name = "date")
    expect_identical(result$date, as.Date(x$text))
    expect_named(x, "text")
  }, datashield.privacyControlLevel = "permissive")
})

test_that("invalid source encodings become NA without discarding valid rows", {
  invalid <- rawToChar(as.raw(255))
  Encoding(invalid) <- "UTF-8"
  x <- c("2020-01-01", invalid, "2020-02-29")
  expect_silent(result <- asDateDS("x"))
  expect_identical(result, as.Date(c("2020-01-01", NA, "2020-02-29")))
  Encoding(x[2]) <- "bytes"
  expect_silent(result <- asDateDS("x"))
  expect_true(is.na(result[2]))
  x <- c("2020-01-01", strrep("X", 1024), "2020-02-29")
  expect_silent(result <- asDateDS("x"))
  expect_identical(result, as.Date(c("2020-01-01", NA, "2020-02-29")))
})
