test_that("references reject code and cannot resolve outside the session", {
  sentinel <- FALSE
  for (bad in c("sentinel <- TRUE", "x; sentinel <- TRUE", "base::Sys.info()",
                "get('sentinel')", "x[[1]]", "x$", "x$a$b", "x\n", ".GlobalEnv$x")) {
    expect_error(asDateDS(bad), "reference|simple object")
    expect_error(makeDateDS(bad), "reference|simple object")
    expect_error(dateDiffDS(bad, "x"), "reference|simple object")
    expect_error(subsetByDateDS(bad, "d", year = 2020), "simple object")
  }
  expect_false(sentinel)
  x <- as.Date("2020-01-01")
  env <- new.env(parent = environment())
  expect_error(eval(quote(dsDates::asDateDS("x")), env), "unavailable")
  makeActiveBinding("active", function() stop("PRIVATE"), env)
  expect_error(eval(quote(dsDates::asDateDS("active")), env), "unavailable")
  expect_error(asDateDS("missing"), "unavailable")
  invalid <- rawToChar(as.raw(255))
  Encoding(invalid) <- "UTF-8"
  expect_silent(message <- tryCatch(asDateDS(invalid), error = conditionMessage))
  expect_identical(message, "Invalid object reference")
})

test_that("registration exposes only assign methods", {
  description <- utils::packageDescription("dsDates")
  expect_true(is.null(description$AggregateMethods) || !nzchar(description$AggregateMethods))
  methods <- trimws(strsplit(description$AssignMethods, ",", fixed = TRUE)[[1]])
  expect_setequal(methods, c("asDateDS", "makeDateDS", "subsetByDateDS", "dateDiffDS", "addDateColumnDS"))
})
