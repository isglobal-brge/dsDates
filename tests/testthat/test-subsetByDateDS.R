test_that("the former failing day/month/year branch handles plain Dates", {
  with_date_options({
    x <- data.frame(d = rep(as.Date(c("2020-02-29", "2021-03-01", NA)), each = 3))
    for (criteria in list(list(day = 29), list(month = 2), list(year = 2020),
                          list(day = 29, month = 2, year = 2020))) {
      # Evaluate in this environment, as DataSHIELD does for assign methods.
      result <- do.call(subsetByDateDS, c(list(x.name = "x", date_column = "d"), criteria))
      expect_identical(result, rep(c(1, 0, 0), each = 3))
    }
    expect_identical(subsetByDateDS("x", "d", month = "2,3"), rep(c(1, 1, 0), each = 3))
    expect_identical(subsetByDateDS("x", "d", range = c("2020-02-29", "2020-02-29")),
                     rep(c(1, 0, 0), each = 3))
    expect_identical(subsetByDateDS("x", "d", year = 2020, return.data.frame = TRUE),
                     x[1:3, , drop = FALSE])
    expect_identical(subsetByDateDS("x", "d", range = "2020-01-01,2020-12-31"),
                     rep(c(1, 0, 0), each = 3))
  }, nfilter.subset = 3, datashield.privacyControlLevel = "permissive")
})

test_that("subsets enforce thresholds and server options in both output modes", {
  with_date_options({
    x <- data.frame(d = as.Date(c(rep("2020-01-01", 3), rep("2021-01-01", 2))))
    for (as.frame in c(FALSE, TRUE)) {
      expect_error(subsetByDateDS("x", "d", year = 2021, return.data.frame = as.frame), "nfilter.subset")
      expect_error(subsetByDateDS("x", "d", year = 2020, return.data.frame = as.frame), "nfilter.subset")
      expect_error(subsetByDateDS("x", "d", year = 1999, return.data.frame = as.frame), "nfilter.subset")
      expect_equal(length(subsetByDateDS("x", "d", month = 1)), 5)
    }
    with_date_options({
      expect_error(subsetByDateDS("x", "d", month = 1), "nfilter.subset")
    }, nfilter.subset = NULL, default.nfilter.subset = "6")
    with_date_options({
      expect_error(subsetByDateDS("x", "d", month = 1), "Invalid server disclosure")
    }, nfilter.subset = 0)
    with_date_options({
      expect_error(subsetByDateDS("x", "d", month = 1), "requires permissive")
    }, datashield.privacyControlLevel = "strict")
  }, nfilter.subset = 3, datashield.privacyControlLevel = "permissive")
})

test_that("invalid date criteria cannot reach selection", {
  with_date_options({
    x <- data.frame(d = rep(as.Date("2020-01-01"), 3))
    expect_error(subsetByDateDS("x", "d"), "Supply")
    expect_error(subsetByDateDS("x", "d", year = 2020, range = c("2020-01-01", "2020-12-31")), "not both")
    for (bad in list(0, 32, NA_real_, Inf, 1.5, numeric(), "1;stop(1)", "1,")) {
      expect_error(subsetByDateDS("x", "d", day = bad), "selection")
    }
    for (bad in list("2020-01-01", c("2021-01-01", "2020-01-01"),
                     c("2020-02-30", "2020-03-01"), c(NA, "2020-03-01"))) {
      expect_error(subsetByDateDS("x", "d", range = bad), "range|Dates")
    }
    expect_error(subsetByDateDS("x", "missing", year = 2020), "unavailable")
    x$d <- as.character(x$d)
    expect_error(subsetByDateDS("x", "d", year = 2020), "plain Date")
  }, datashield.privacyControlLevel = "permissive")
})

test_that("unrepresentable Date components do not emit record-derived warnings", {
  with_date_options({
    x <- data.frame(d = as.Date(c(rep(18262, 3), rep(1e12, 3)), origin = "1970-01-01"))
    expect_silent(result <- subsetByDateDS("x", "d", year = 2020))
    expect_identical(result, c(1, 1, 1, 0, 0, 0))
  }, nfilter.subset = 3, datashield.privacyControlLevel = "permissive")
})
