#' Sumrule
#'
#' Moved from funcs.R. Documentation to be added.
#' @keywords internal
#' @export
sumrule <- function (z) {
  sum(na.omit(suppressWarnings(as.numeric(z))))
}
