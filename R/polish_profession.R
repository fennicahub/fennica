#' Polish Profession
#'
#' Moved from funcs.R. Documentation to be added.
#' @keywords internal
#' @export
polish_profession <- function(x) {
  if (is.na(x) || trimws(x) == "") {
    return(NA_character_)
  }
  
  # Split multiple professions
  x <- unlist(strsplit(as.character(x), ";", fixed = TRUE))
  
  # Trim whitespace
  x <- trimws(x)
  
  # Remove numbers
  x <- gsub("[0-9]+", "", x)
  
  # Remove control characters
  x <- gsub("[[:cntrl:]]+", " ", x)
  
  # Keep letters, spaces, hyphens, apostrophes, commas,
  # slashes and parentheses
  x <- gsub(
    "[^\\p{L}\\p{M}\\s'’\\-/,()]",
    " ",
    x,
    perl = TRUE
  )
  
  # Normalize whitespace
  x <- gsub("\\s+", " ", x)
  x <- trimws(x)
  
  # Remove punctuation left at the beginning or end
  x <- gsub(
    "^[[:punct:]\\s]+|[[:punct:]\\s]+$",
    "",
    x,
    perl = TRUE
  )
  
  # Remove missing-value strings and empty values
  x <- x[
    !is.na(x) &
      x != "" &
      !toupper(x) %in% c("NA", "N/A", "NULL")
  ]
  
  # Remove duplicate professions
  x <- unique(x)
  
  if (length(x) == 0) {
    return(NA_character_)
  }
  
  paste(x, collapse = "; ")
}
