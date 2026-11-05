#' Vol Helper2
#'
#' Moved from funcs.R. Documentation to be added.
#' @keywords internal
#' @export
vol_helper2 <- function (s) {
    spl <- unlist(strsplit(s, ","), use.names = FALSE)
    s <- paste(spl[[1]], "-", spl[-1], sep = "")
    s
}
