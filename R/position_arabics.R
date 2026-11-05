#' Position Arabics
#'
#' Moved from funcs.R. Documentation to be added.
#' @keywords internal
#' @export
position_arabics <- function (x) {

  positions <- rep(FALSE, length(x))

  for (i in 1:length(x)) {
    spl <- unlist(strsplit(x[[i]], "-"), use.names = FALSE)
    if (any(sapply(spl, function (x) {!is.na(suppressWarnings(as.numeric(x)))}, USE.NAMES = FALSE))) {
      positions[[i]] <- TRUE
    }
  }

  positions

}
