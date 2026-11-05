#' Intervalrule
#'
#' Moved from funcs.R. Documentation to be added.
#' @keywords internal
#' @export
intervalrule <- function (x, revert = FALSE) {

  xx <- na.omit(suppressWarnings(as.numeric(unlist(strsplit(x, "-"), use.names = FALSE))))

  # Revert the series around before calculation
  if (revert) {
    xx <- rev(xx)
  }

  max(xx) - min(xx) + 1

}
