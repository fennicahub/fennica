#' Polish Genre 655
#'
#' Moved from funcs.R. Documentation to be added.
#' @keywords internal
#' @export
polish_genre_655 <- function(x) {
  
  x0 <- as.character(x)
  
  url <- system.file("extdata/unique_slm_labels_fi.csv", package = "fennica")
            
  slm_table <- read.csv(
    file = url,
    stringsAsFactors = FALSE,
    fileEncoding = "UTF-8"
  )
  if (!"label" %in% names(slm_table)) {
    stop("Column 'label' not found in SLM labels file. Available columns: ",
         paste(names(slm_table), collapse = ", "))
  }
  
  slm_labels <- slm_table %>%
    dplyr::pull(label) %>%
    as.character() %>%
    stringr::str_trim() %>%
    na.omit() %>%
    unique()
  
  
  clean_one <- function(value) {
    if (is.na(value) || value == "") return(NA_character_)
    
    values <- value %>%
      stringi::stri_trans_nfc() %>%
      stringr::str_replace_all("\\u00A0", " ") %>%
      stringr::str_replace_all("\\.", "") %>%
      stringr::str_split("\\|") %>%
      unlist() %>%
      stringr::str_squish()
    
    values <- unique(values[values != ""])
    
    matched <- values[values %in% slm_labels]
    
    
    if (length(matched) == 0) NA_character_
    else paste(matched, collapse = "; ")
  }
  
  harmonized <- vapply(x0, clean_one, character(1))
  
  data.frame(
    original = x0,
    harmonized = harmonized,
    finnish = harmonized,
    stringsAsFactors = FALSE
  )
}
