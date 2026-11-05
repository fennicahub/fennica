#' Polish Title
#'
#' Moved from funcs.R. Documentation to be added.
#' @keywords internal
#' @export
polish_title <- function(x) {
  
  title_original <- as.character(x)
  x0 <- as.character(x)
  x <- unique(x0)
  xinds <- match(x0, x)
  
  x <- trimws(x)
  x <- gsub("\\.+$", "", x)
  x <- gsub("^\\.+", "", x)
  x <- gsub(",$", "", x)
  x <- gsub("[ ]+$", "", x)
  x <- gsub("\\(|\\)", "", x)
  x <- gsub("^\\[", "", x)
  x <- gsub("\\]$", "", x)
  x <- gsub("^\\(", "", x)
  x <- gsub(":+$", "", x)
  x <- gsub("^:", "", x)
  x <- gsub(";+$", "", x)
  x <- gsub("/", "", x)
  x <- gsub("=", "", x)
  x <- gsub("\\|", "", x)
  x <- gsub('"', "", x, fixed = TRUE)
  x <- trimws(x)
  
  x <- gsub("^a", "A", x)
  x <- gsub("^the", "The", x)
  
  x <- trimws(x)
  x <- gsub("/+$", "", x)
  x <- gsub("\\]+$", "", x)
  x <- gsub("\\.+$", "", x)
  x <- gsub("\\|+$", "", x)
  x <- trimws(x)
  
  x[x == ""] <- NA
  
  title_harmonized <- x[xinds]
  title_harmonized <- trimws(title_harmonized)
  title_harmonized <- gsub("\\]+$", "", title_harmonized)
  title_harmonized <- trimws(title_harmonized)
  
  title_length <- nchar(title_harmonized)
  
  title_word_count <- rep(NA_integer_, length(title_harmonized))
  ok <- !is.na(title_harmonized)
  title_word_count[ok] <- lengths(strsplit(title_harmonized[ok], "\\s+"))
  
  df <- data.frame(
    title_original = title_original,
    title_harmonized = title_harmonized,
    title_length = title_length,
    title_word_count = title_word_count,
    stringsAsFactors = FALSE
  )
  
  return(df)
}
