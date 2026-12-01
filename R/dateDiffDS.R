#' Compute absolute differences between server Date vectors
#'
#' @param time1,time2 Object names or `table$column` references to plain Dates.
#' @param unit One of `days`, `months` or `years`.
#' @param as_integer Whether to truncate the result to integers.
#' @param table.name Optional server data frame to receive the result as a column.
#' @param column.name Name of the result column when `table.name` is supplied.
#' @return A numeric/integer vector or data frame, for server assignment only.
#' @details Months and years divide absolute days by 30.44 and 365.25,
#'   respectively; these are approximate durations, not calendar intervals.
#'   Missing dates stay missing. Input lengths must match, without recycling.
#' @export
dateDiffDS <- function(time1, time2, unit = "days", as_integer = FALSE,
                       table.name = NULL, column.name = NULL) {
  if (!is.character(unit) || length(unit) != 1L || is.na(unit) ||
      !unit %in% c("days", "months", "years")) {
    stop("unit must be days, months or years", call. = FALSE)
  }
  .date_flag(as_integer)
  env <- parent.frame()
  first <- .date_vector(.date_resolve(time1, env))
  second <- .date_vector(.date_resolve(time2, env))
  if (length(first) != length(second)) stop("Date vector lengths must match", call. = FALSE)
  output <- abs(as.numeric(first) - as.numeric(second)) /
    switch(unit, days = 1, months = 30.44, years = 365.25)
  if (as_integer) output <- suppressWarnings(as.integer(output))
  .date_output(output, table.name, column.name, env)
}
