# Decode only the UTF-8 bytes of a format string; never R serialization.
.decode_date_format <- function(format) {
  if (is.null(format)) return(NULL)
  if (!is.character(format) || length(format) != 1L || is.na(format) ||
      !nzchar(format) || nchar(format, type = "bytes") > 256L ||
      nchar(format, type = "bytes") %% 2L != 0L ||
      !grepl("^[0-9A-Fa-f]+$", format)) {
    stop("format must be hex-encoded UTF-8 text (at most 128 bytes)", call. = FALSE)
  }
  starts <- seq.int(1L, nchar(format), by = 2L)
  bytes <- strtoi(substring(format, starts, starts + 1L), base = 16L)
  if (any(bytes == 0L | bytes < 32L | bytes == 127L)) {
    stop("format must not contain control bytes", call. = FALSE)
  }
  value <- rawToChar(as.raw(bytes))
  value <- iconv(value, from = "UTF-8", to = "UTF-8", sub = NA)
  if (is.na(value) || grepl("[[:cntrl:]]", value)) {
    stop("format must contain valid printable UTF-8 text", call. = FALSE)
  }
  if (nchar(value, type = "bytes") > .date_setting("nfilter.string", 80)) {
    stop("format exceeds nfilter.string", call. = FALSE)
  }
  # strptime directives supported by this protocol; other text is literal.
  literals <- gsub("%(OS[0-6]?|[aAbBcCdDeFgGhHIjmMpRrSTuUVwWxXyYzZ%])", "", value,
                   perl = TRUE)
  if (grepl("%", literals, fixed = TRUE)) {
    stop("format contains an unsupported strptime directive", call. = FALSE)
  }
  value
}
