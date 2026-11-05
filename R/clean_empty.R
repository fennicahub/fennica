#' Clean Empty
#'
#' Moved from funcs.R. Documentation to be added.
#' @keywords internal
#' @export
clean_empty <- function(x) {
  x <- as.character(x)
  x <- str_trim(x)
  x[x == ""] <- NA
  x
}
