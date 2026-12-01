#' Construct server dates from numeric components
#'
#' @param year.name Name or `table$column` reference for the numeric year vector.
#' @param month.name,day.name Optional references; missing components default to 1.
#' @param hour.name,minute.name,second.name Optional references for POSIXct output;
#'   missing components default to 0. Fractional seconds are allowed.
#' @param format Output class: `Date` or `POSIXct` (UTC).
#' @param newobj Retained for compatibility; assignment is handled by DataSHIELD.
#' @param table.name Optional server data frame to receive the result as a column.
#' @param column.name Name of the result column when `table.name` is supplied.
#' @return A Date/POSIXct vector or data frame, for server assignment only.
#' @details All supplied component vectors must be numeric and have the same
#'   length. Missing years and invalid calendar/time components yield NA.
#'   No conversion diagnostics derived from individual records are returned.
#' @export
makeDateDS <- function(year.name, month.name = NULL, day.name = NULL,
                       hour.name = NULL, minute.name = NULL, second.name = NULL,
                       format = "Date", newobj = NULL, table.name = NULL,
                       column.name = NULL) {
  if (!is.character(format) || length(format) != 1L || is.na(format) ||
      !format %in% c("Date", "POSIXct")) {
    stop("format must be Date or POSIXct", call. = FALSE)
  }
  if (format == "Date" && any(!vapply(list(hour.name, minute.name, second.name),
                                     is.null, logical(1)))) {
    stop("Time components require POSIXct format", call. = FALSE)
  }
  env <- parent.frame()
  year <- .date_resolve(year.name, env)
  if (!.date_numeric(year)) stop("Components must be numeric vectors", call. = FALSE)
  component <- function(ref, default) {
    if (is.null(ref)) return(rep(default, length(year)))
    value <- .date_resolve(ref, env)
    if (!.date_numeric(value) || length(value) != length(year)) {
      stop("Components must be numeric vectors of equal length", call. = FALSE)
    }
    value[is.na(value)] <- default
    value
  }
  month <- component(month.name, 1)
  day <- component(day.name, 1)
  valid <- is.finite(year) & year == floor(year) & year >= 1 & year <= 9999 &
    is.finite(month) & month == floor(month) & month >= 1 & month <= 12 &
    is.finite(day) & day == floor(day) & day >= 1 & day <= 31
  output <- as.Date(rep(NA_character_, length(year)))
  text <- sprintf("%04d-%02d-%02d", as.integer(year[valid]),
                  as.integer(month[valid]), as.integer(day[valid]))
  output[valid] <- suppressWarnings(as.Date(text, format = "%Y-%m-%d"))
  if (format == "POSIXct") {
    hour <- component(hour.name, 0)
    minute <- component(minute.name, 0)
    second <- component(second.name, 0)
    valid.time <- is.finite(hour) & hour == floor(hour) & hour >= 0 & hour < 24 &
      is.finite(minute) & minute == floor(minute) & minute >= 0 & minute < 60 &
      is.finite(second) & second >= 0 & second < 60
    offset <- hour * 3600 + minute * 60 + second
    offset[!valid.time] <- NA_real_
    output <- as.POSIXct(output, tz = "UTC") + offset
    attr(output, "tzone") <- "UTC"
  }
  .date_output(output, table.name, column.name, env)
}
