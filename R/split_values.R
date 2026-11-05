#' Split Values
#'
#' Moved from funcs.R. Documentation to be added.
#' @keywords internal
#' @export
split_values <- function(x) {
  x <- clean_empty(x)
  
  if (length(x) == 0 || is.na(x)) {
    return(NA_character_)
  }
  
  values <- unlist(strsplit(x, "\\||;", perl = TRUE))
  values <- str_trim(values)
  values[values == ""] <- NA_character_
  values
}
