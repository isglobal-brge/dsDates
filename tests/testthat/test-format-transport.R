test_that("format transport accepts text bytes and rejects serialized objects", {
  hex <- function(x) paste(sprintf("%02x", as.integer(x)), collapse = "")
  expect_identical(dsDates:::.decode_date_format("25592d256d2d2564"), "%Y-%m-%d")
  expect_identical(dsDates:::.decode_date_format(NULL), NULL)
  expect_error(dsDates:::.decode_date_format(hex(serialize("%Y", NULL))), "control")
  for (bad in list(NA_character_, character(), c("25", "59"), "", "0", "zz", 25,
                   paste(rep("41", 129), collapse = ""), "00", "ff", "2551")) {
    expect_error(dsDates:::.decode_date_format(bad), "format")
  }
})


test_that("format text obeys the server string filter and supported directives", {
  hex <- function(x) paste(sprintf("%02x", as.integer(charToRaw(enc2utf8(x)))), collapse = "")
  for (value in c("%d/%m/%Y", "%Y年%m月%d日", "%Y-%m-%d %H:%M:%OS3", "%% %b %e")) {
    expect_identical(dsDates:::.decode_date_format(hex(value)), value)
  }
  for (value in c("%", "%Q", "%n", "%t", "%EY")) {
    expect_error(dsDates:::.decode_date_format(hex(value)), "unsupported")
  }
  with_date_options({
    expect_error(dsDates:::.decode_date_format(hex("%Y-%m-%d")), "nfilter.string")
  }, nfilter.string = 4)
  with_date_options({
    expect_error(dsDates:::.decode_date_format(hex("%Y-%m-%d")), "nfilter.string")
  }, nfilter.string = NULL, default.nfilter.string = "4")
})
