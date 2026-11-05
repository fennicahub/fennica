#' Position Romans
#'
#' Moved from funcs.R. Documentation to be added.
#' @keywords internal
#' @export
position_romans <- function (x) {
  sapply(gsub("^\\[", "", gsub("\\]$", "", x)), function (xi) {any(is.roman(unlist(strsplit(xi, "-"), use.names = FALSE)))})
}
