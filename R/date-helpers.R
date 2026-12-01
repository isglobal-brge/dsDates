# Internal validation never evaluates analyst-provided R code.
.date_setting <- function(name, fallback) {
  value <- getOption(name, getOption(paste0("default.", name), fallback))
  number <- suppressWarnings(as.numeric(value))
  if (length(number) != 1L || is.na(number) || !is.finite(number) ||
      number < 1 || number != floor(number)) {
    stop("Invalid server disclosure setting", call. = FALSE)
  }
  number
}

.date_string <- function(x) {
  is.character(x) && !is.object(x) && length(x) == 1L && !is.na(x) &&
    nzchar(x) && nchar(x, type = "bytes") <= .date_setting("nfilter.string", 80) &&
    !is.na(iconv(enc2utf8(x), from = "UTF-8", to = "UTF-8", sub = NA))
}

.date_name <- function(x) {
  if (!.date_string(x) || !grepl("^[A-Za-z][A-Za-z0-9._]*$", x) ||
      make.names(x) != x) {
    stop("Use a simple object or column name", call. = FALSE)
  }
  x
}

.date_reference <- function(x) {
  if (!.date_string(x)) stop("Invalid object reference", call. = FALSE)
  parts <- strsplit(x, "$", fixed = TRUE)[[1L]]
  if (length(parts) > 2L || endsWith(x, "$")) {
    stop("Use an object name or table$column reference", call. = FALSE)
  }
  invisible(lapply(parts, .date_name))
  parts
}

.date_frame <- function(x) {
  if (!identical(class(x), "data.frame") || anyDuplicated(names(x))) {
    stop("Input must be a plain data.frame with unique column names", call. = FALSE)
  }
  x
}

.date_resolve <- function(ref, env) {
  parts <- .date_reference(ref)
  if (!exists(parts[1L], envir = env, inherits = FALSE) ||
      bindingIsActive(parts[1L], env)) {
    stop("Input object is unavailable", call. = FALSE)
  }
  value <- get(parts[1L], envir = env, inherits = FALSE)
  if (length(parts) == 2L) {
    value <- .date_frame(value)
    if (!parts[2L] %in% names(value)) stop("Input column is unavailable", call. = FALSE)
    value <- value[[parts[2L], exact = TRUE]]
  }
  value
}

.date_numeric <- function(x) {
  is.numeric(x) && !is.object(x) && is.null(dim(x))
}

.date_vector <- function(x) {
  if (!identical(class(x), "Date") || !is.null(dim(x)) ||
      !typeof(x) %in% c("double", "integer") ||
      any(!is.finite(unclass(x)) & !is.na(x))) {
    stop("Input must be a plain Date vector", call. = FALSE)
  }
  x
}

.date_flag <- function(x) {
  if (!is.logical(x) || length(x) != 1L || is.na(x)) {
    stop("Expected one TRUE or FALSE value", call. = FALSE)
  }
  x
}

.date_permissive <- function() {
  level <- getOption("datashield.privacyControlLevel",
                     getOption("default.datashield.privacyControlLevel", "permissive"))
  if (!identical(level, "permissive")) {
    stop("Operation requires permissive datashield.privacyControlLevel", call. = FALSE)
  }
}

.date_iso <- function(x) {
  if (!is.character(x) || anyNA(x) ||
      any(!grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", x))) {
    stop("Dates must use valid YYYY-MM-DD values", call. = FALSE)
  }
  value <- suppressWarnings(as.Date(x, format = "%Y-%m-%d"))
  if (anyNA(value) || any(format(value, "%Y-%m-%d") != x)) {
    stop("Dates must use valid YYYY-MM-DD values", call. = FALSE)
  }
  value
}

.date_output <- function(value, table.name, column.name, env) {
  if (is.null(table.name)) {
    if (!is.null(column.name)) stop("column.name requires table.name", call. = FALSE)
    return(value)
  }
  .date_name(table.name)
  addDateColumnDS(.date_resolve(table.name, env), value, column.name)
}
