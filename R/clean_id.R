#' Clean Id
#'
#' Moved from funcs.R. Documentation to be added.
#' @keywords internal
#' @export
clean_id <- function(x) {
  
  x <- as.character(x)
  x <- str_trim(x)
  x <- str_replace_all(x, "\\s+", "")
  
  # empty -> NA
  x[x == ""] <- NA
  
  # remove common prefixes
  x <- str_remove_all(
    x,
    regex("\\((FI-ASTERI-N|FIN11|ISNI|ORCID|LOC\\.GOV|LIBRIS)\\)",
          ignore_case = TRUE)
  )
  
  # remove URLs
  x <- str_remove_all(x, "https?://[^[:space:]]+")
  
  # keep only digits
  x <- str_extract(x, "\\d+")
  
  # normalize leading/trailing spaces again
  x <- str_trim(x)
  
  # empty -> NA again
  x <- na_if(x, "")
  
  x
}
