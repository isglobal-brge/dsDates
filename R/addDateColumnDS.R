#' Add a derived date column to a server data frame
#'
#' @param x A plain data frame on the server.
#' @param y A Date, POSIXct or numeric vector with one element per row.
#' @param name Simple name of the column to add or replace.
#' @return A data frame for server assignment only. Existing columns with this
#'   name are replaced; vectors are never recycled.
#' @details Requires permissive `datashield.privacyControlLevel`. This replaces
#'   the former exported `cbind` helper without masking any base function.
#' @export
addDateColumnDS <- function(x, y, name) {
  .date_permissive()
  x <- .date_frame(x)
  .date_name(name)
  valid <- .date_numeric(y) || identical(class(y), "Date") ||
    identical(class(y), c("POSIXct", "POSIXt"))
  if (!valid || !is.null(dim(y)) || length(y) != nrow(x)) {
    stop("Column must be a date or numeric vector with one value per row", call. = FALSE)
  }
  x[[name]] <- y
  x
}
