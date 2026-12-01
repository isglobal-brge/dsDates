with_date_options <- function(code, ...) {
  old <- options(...)
  on.exit(options(old))
  force(code)
}
