#' Vol Helper
#'
#' Moved from funcs.R. Documentation to be added.
#' @keywords internal
#' @export
vol_helper <- function (s) {

     s <- gsub("v,", "v ,", s)

     spl <- unlist(strsplit(s, " "), use.names = FALSE)

     spl[[1]] <- gsub("v", "v.", spl[[1]])

     s <- spl

     if (length(spl) > 1) {
       s <- paste(spl[1:2], collapse = "")
     }

     if (length(spl) > 2) {
       s <- paste(s, paste(spl[3:length(spl)], collapse = " "), collapse = "")
     }

  s
}
