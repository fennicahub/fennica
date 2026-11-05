#' Name Search
#'
#' Moved from funcs.R. Documentation to be added.
#' @keywords internal
#' @export
###############3
name_search <- function(df,
                        name_col = "name",
                        case_insensitive = TRUE,
                        treat_empty_as_na = TRUE) {
  stopifnot(is.data.frame(df))
  
  # read names file
  nm_df <- read.csv("../extdata/fennica_name_genders.csv", header = TRUE, sep = ";", stringsAsFactors = FALSE, encoding = "UTF-8")
  names_vec <- nm_df$name
  
  # coerce to character + trim
  ch <- function(x) if (is.factor(x)) as.character(x) else x
  df$first <- trimws(ch(df$first))
  df$last  <- trimws(ch(df$last))
  names_vec <- trimws(as.character(names_vec))
  
  # optionally treat "" as NA
  if (treat_empty_as_na) {
    df$first[df$first == ""] <- NA_character_
    df$last[df$last == ""]   <- NA_character_
  }
  
  # build the match index
  if (case_insensitive) {
    idx <- !is.na(df$last) & is.na(df$first) &
      tolower(df$last) %in% tolower(names_vec)
  } else {
    idx <- !is.na(df$last) & is.na(df$first) &
      df$last %in% names_vec
  }
  
  # move last -> first and blank out last
  df$first[idx] <- df$last[idx]
  df$last[idx]  <- NA_character_
  
  df
}
