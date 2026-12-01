#' Convert a server vector to Date
#'
#' @param x Object name or simple `table$column` reference on the server.
#' @param format NULL for ISO dates, or hex encoding of the UTF-8 bytes of one
#'   strptime format string. Serialized R objects are not accepted.
#' @param origin NULL for the Unix epoch, or a date string in YYYY-MM-DD format.
#' @param table.name Optional server data frame to receive the result as a column.
#' @param column.name Name of the result column when `table.name` is supplied.
#' @return A Date vector or data frame, for server assignment only.
#' @details Plain Date vectors (including dsOMOP columns), character vectors and
#'   numeric days since origin are supported. Invalid dates become NA without
#'   reporting values or counts. Format text is limited to 128 UTF-8 bytes and
#'   the server's `nfilter.string` (default 80). Supported directives are
#'   `%a`, `%A`, `%b`, `%B`, `%c`, `%C`, `%d`, `%D`, `%e`, `%F`, `%g`, `%G`,
#'   `%h`, `%H`, `%I`, `%j`, `%m`, `%M`, `%p`, `%R`, `%r`, `%S`, `%T`, `%u`,
#'   `%U`, `%V`, `%w`, `%W`, `%x`, `%X`, `%y`, `%Y`, `%z`, `%Z`, `%%` and
#'   `%OS` (optionally followed by a digit 0 to 6). Availability and locale
#'   semantics follow the server's strptime implementation.
#' @export
asDateDS <- function(x, format = NULL, origin = NULL, table.name = NULL,
                     column.name = NULL) {
  format <- .decode_date_format(format)
  if (is.null(format)) format <- "%Y-%m-%d"
  if (is.null(origin)) origin <- "1970-01-01"
  if (length(origin) != 1L) stop("origin must be one ISO date", call. = FALSE)
  origin <- .date_iso(origin)
  env <- parent.frame()
  value <- .date_resolve(x, env)
  if (identical(class(value), "Date")) {
    output <- .date_vector(value)
  } else if (is.character(value) && !is.object(value) && is.null(dim(value))) {
    # Invalid source encodings must not abort conversion or reveal parse diagnostics.
    value <- iconv(enc2utf8(value), from = "UTF-8", to = "UTF-8", sub = NA)
    output <- tryCatch(suppressWarnings(as.Date(value, format = format)),
      error = function(e) {
        # strptime limits vary across platforms. Preserve good rows if one input
        # is too long or otherwise causes the vectorized parser to fail.
        days <- vapply(value, function(item) {
          tryCatch(suppressWarnings(as.numeric(as.Date(item, format = format))),
                   error = function(e) NA_real_)
        }, numeric(1), USE.NAMES = FALSE)
        as.Date(days, origin = "1970-01-01")
      })
  } else if (.date_numeric(value)) {
    value[!is.finite(value)] <- NA_real_
    output <- as.Date(value, origin = origin)
  } else {
    stop("Input must be a Date, character, numeric or integer vector", call. = FALSE)
  }
  .date_output(output, table.name, column.name, env)
}
