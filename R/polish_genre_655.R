#' Polish Genre 655
#'
#' Harmonize genre/form terms (655a) against the SLM label list.
#' @param x Character vector of 655 values; several terms separated by '|'.
#' @param slm_labels Optional character vector of accepted labels. If NULL,
#'   the label list shipped with the package is used.
#' @return data.frame with columns original, harmonized, finnish.
#' @keywords internal
#' @export
polish_genre_655 <- function(x, slm_labels = NULL) {
  
  x0 <- as.character(x)
  
  if (is.null(slm_labels)) {
    f <- system.file("extdata/unique_slm_labels_fi.csv", package = "fennica")
    slm_table <- read.csv(file = f, stringsAsFactors = FALSE, fileEncoding = "UTF-8")
    if (!"label" %in% names(slm_table)) {
      stop("Column 'label' not found in SLM labels file. Available columns: ",
           paste(names(slm_table), collapse = ", "))
    }
    slm_labels <- slm_table$label
  }
  
  slm_labels <- unique(na.omit(stringr::str_trim(as.character(slm_labels))))
  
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
  
  harmonized <- vapply(x0, clean_one, character(1), USE.NAMES = FALSE)
  
  data.frame(
    original = x0,
    harmonized = harmonized,
    finnish = harmonized,
    stringsAsFactors = FALSE
  )
}