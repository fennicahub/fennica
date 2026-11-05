#' Collapse Unique
#'
#' Moved from funcs.R. Documentation to be added.
#' @keywords internal
#' @export
collapse_unique <- function(x) {
  x <- as.character(x)
  x <- trimws(x)
  
  x <- x[
    !is.na(x) &
      x != "" &
      !x %in% c("NA", "NULL")
  ]
  
  x <- unique(x)
  
  if (length(x) == 0) {
    return(NA_character_)
  }
  
  paste(x, collapse = "; ")
}
