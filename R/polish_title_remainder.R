#' @title Polish Title Remainder 245b
#' @description Polish the title remainder field.
#' @param x Vector of titles
#' @return Vector of titles polished
#' @export
#' @details Remove ending commas, periods, spaces and parentheses,
#' 	    starting prepositions etc.
#' @author Leo Lahti \email{leo.lahti@@iki.fi}, Julia Matveeva \email yulmat@utu.fi
#' @references See citation("fennica")
#' @examples \dontrun{x2 <- polish_title(x)}
#' @keywords utilities
polish_title_remainder <- function (x) {

  title_original <- as.character(x)

  x0 <- x
  x <- as.character(x)
  x <- unique(x)
  xinds <- match(x0, x)

  x <- gsub("\\,$", "", x) # Remove commas at the end
  x <- gsub("[ ]+$", "", x) # Remove trailing spaces
  x <- gsub("\\]$", "", x) # Remove closing square brackets at the end
  x <- gsub("^\\[", "", x) # Remove opening square brackets at the start
  x <- gsub("\\(|\\)", "", x)
  x <- gsub("\\:+$", "", x) # Remove colon at the end
  x <- gsub("^\\:", "", x) # Remove colon at the start
  x <- gsub("\\;+$", "", x) # Remove semicolon at the end
  x <- gsub("/", "", x)
  x <- str_replace_all(x, "\\|", "") # Remove pipe characters
  x <- str_replace_all(x, "\\/", "") # Remove slashes
  x <- gsub("\\s+$", "", x)
  x <- gsub("^\\s+", "", x)
  x <- gsub('"', "", x, fixed=TRUE) # Corrected line to remove double quotes

  x <- tolower(x) #decapitalize


  # Remove periods
  x <- gsub("\\.+$", "", as.character(x))
  x <- gsub("\\. $", "", as.character(x))
  x <- gsub("^\\.+", "", as.character(x))
  x <- gsub("^\\.+", "", as.character(x))


  x[x == ""] <- NA

  # Map back to original indices
  title_harmonized <- x[xinds]

  # Calculate the length of harmonized titles
  title_length <- nchar(title_harmonized)
  # Count the number of words in each title (words separated by spaces)
  title_word_count <- ifelse(is.na(title_harmonized), NA, sapply(strsplit(title_harmonized, "\\s+"), length))


  # Create the result dataframe
  df <- data.frame(
    title_original = title_original,
    title_harmonized = title_harmonized,
    title_length = title_length,
    title_word_count = title_word_count,
    stringsAsFactors = FALSE
  )

  return(df)
}
