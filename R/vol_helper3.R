#' Vol Helper3
#'
#' Moved from funcs.R. Documentation to be added.
#' @keywords internal
#' @export
vol_helper3 <- function (s) {

  # TODO could be combined with vol_helper to speed up

     spl <- unlist(strsplit(s, " "), use.names = FALSE)

     s <- spl

     if (length(spl) > 1) {
       s <- paste(spl[1:2], collapse = "")
     }

     if (length(spl) > 2) {
       s <- paste(s, paste(spl[3:length(spl)], collapse = " "), collapse = "")
     }

  s
}
