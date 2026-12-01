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
