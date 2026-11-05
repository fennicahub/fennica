#' @title Polish profession (merged kanto and 700e)
#' @description Polish profession
#' @param x Character vector of professions
#' @return Data frame with profession
#' @author Julia Matveeva yulmat@utu.fi
#' @references See citation("fennica")
#' @keywords utilities
polish_profession <- function(x){
  
  # keep length = n, operate element-wise
  x <- as.character(x)
  
  x <- gsub(",NA", "", x, fixed = TRUE)
  x <- gsub("NA", "", x, fixed = TRUE)
  x <- gsub("[()]", ",", x)
  x <- gsub("[", "", x, fixed = TRUE)
  x <- gsub("]", "", x, fixed = TRUE)
  x <- gsub(";", "", x, fixed = TRUE)
  x <- gsub(":", "", x, fixed = TRUE)
  x <- gsub(" ", "", x, fixed = TRUE)
  x <- gsub("'", "", x, fixed = TRUE)
  x <- gsub("^-+|-+$", "", x)
  x <- gsub("\\.", ",", x)
  x <- gsub("=", "", x, fixed = TRUE)
  x <- gsub("\\|", "", x)
  x <- gsub(",+", ",", x)
  x <- gsub("^,+|,+$", "", x)
  x <- gsub("vvvvvvvvv", "", x, fixed = TRUE)
  x <- gsub("FI-ASTERI-N", "", x, fixed = TRUE)
  x <- gsub("Krohn", "", x, fixed = TRUE)
  x <- gsub("pitkänen", "", x, fixed = TRUE)
  x <- gsub("ed", "", x, fixed = TRUE)
  
  
  # remove values containing digits (set to NA, don't drop rows)
  x[grepl("[0-9]", x)] <- NA_character_
  x <- trimws(x)
  # drop too-short values (set to NA)
  x[nchar(x) <= 2] <- NA_character_
  x[x == ""] <- NA_character_
  
  remove_duplicates <- function(one) {
    if (is.na(one) || one == "") return(NA_character_)
    parts <- strsplit(one, ",", fixed = TRUE)[[1]]
    parts <- parts[parts != ""]
    if (!length(parts)) return(NA_character_)
    paste(unique(parts), collapse = ",")
  }
  
  harm <- vapply(x, remove_duplicates, character(1))
  
  # first profession in the cleaned string
  prof_primary <- ifelse(
    is.na(harm),
    NA_character_,
    sub(",.*$", "", harm)
  )
  
  data.frame(profession_clean = harm, prof_primary = prof_primary, stringsAsFactors = FALSE)
}
