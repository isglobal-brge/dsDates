#' Select server rows using a Date column
#'
#' @param x.name Name of a plain server data frame.
#' @param date_column Name of its Date column (including plain dsOMOP Dates).
#' @param day,month,year Optional integer selections, as numeric vectors or
#'   comma-separated integer text. Supplied components are combined with AND.
#' @param range Inclusive YYYY-MM-DD start/end dates, as two strings or one
#'   comma-separated string. Cannot be combined with day/month/year.
#' @param return.data.frame TRUE to assign the subset; FALSE (the legacy default)
#'   to assign a numeric 0/1 selection vector on the server.
#' @return A data frame or numeric selection vector, for server assignment only.
#' @details Missing dates are excluded. Both modes require permissive
#'   `datashield.privacyControlLevel` and enforce `nfilter.subset` (default 3)
#'   on the selected rows and any non-empty complement. Empty selections are
#'   blocked. Counts and record values are never returned to the analyst.
#' @export
subsetByDateDS <- function(x.name, date_column, day = NULL, month = NULL,
                           year = NULL, range = NULL, return.data.frame = FALSE) {
  .date_permissive()
  .date_flag(return.data.frame)
  .date_name(x.name)
  if (!.date_string(date_column)) stop("Invalid date column name", call. = FALSE)
  selection <- function(value, upper) {
    if (is.null(value)) return(NULL)
    if (is.character(value)) {
      if (length(value) != 1L || is.na(value) || nchar(value, type = "bytes") > 4096L ||
          !grepl("^[0-9]+(,[0-9]+)*$", value)) {
        stop("Date selections must contain integers", call. = FALSE)
      }
      value <- suppressWarnings(as.numeric(strsplit(value, ",", fixed = TRUE)[[1L]]))
    }
    if (!.date_numeric(value) || !length(value) || length(value) > 128L ||
        anyNA(value) || any(!is.finite(value) | value != floor(value) |
                           value < 1 | value > upper)) {
      stop("Date selections contain invalid integers", call. = FALSE)
    }
    value
  }
  day <- selection(day, 31)
  month <- selection(month, 12)
  year <- selection(year, 9999)
  components <- list(day, month, year)
  if (!is.null(range)) {
    if (any(!vapply(components, is.null, logical(1)))) {
      stop("Use range or day/month/year, not both", call. = FALSE)
    }
    if (is.character(range) && length(range) == 1L && !is.na(range) &&
        nchar(range, type = "bytes") == 21L) {
      range <- strsplit(range, ",", fixed = TRUE)[[1L]]
    }
    if (length(range) != 2L) stop("range must contain two ISO dates", call. = FALSE)
    range <- .date_iso(range)
    if (range[1L] > range[2L]) stop("range must be in ascending order", call. = FALSE)
  } else if (all(vapply(components, is.null, logical(1)))) {
    stop("Supply day, month, year or range", call. = FALSE)
  }
  x <- .date_frame(.date_resolve(x.name, parent.frame()))
  if (!date_column %in% names(x)) stop("Input column is unavailable", call. = FALSE)
  dates <- .date_vector(x[[date_column, exact = TRUE]])
  matches <- !is.na(dates)
  if (!is.null(range)) {
    matches <- matches & dates >= range[1L] & dates <= range[2L]
  } else {
    directives <- c("%d", "%m", "%Y")
    for (i in seq_along(components)) {
      if (!is.null(components[[i]])) {
        # Dates outside the platform's representable calendar range do not match.
        component <- suppressWarnings(as.integer(format(dates, directives[i])))
        matches <- matches & component %in% components[[i]]
      }
    }
  }
  threshold <- .date_setting("nfilter.subset", 3)
  selected <- sum(matches)
  complement <- length(matches) - selected
  if (selected < threshold || (complement > 0 && complement < threshold)) {
    stop("Date selection blocked by nfilter.subset", call. = FALSE)
  }
  if (return.data.frame) x[matches, , drop = FALSE] else as.numeric(matches)
}
