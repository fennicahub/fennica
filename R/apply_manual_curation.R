#' Apply Manual Curation
#'
#' Moved from funcs.R. Documentation to be added.
#' @keywords internal
#' @export
#see if some names can be converted to full names 
apply_manual_curation <- function(x, verbose = TRUE) {
  manual <- read.csv("../extdata/manual_name_curation.csv", header = TRUE, sep = ";", stringsAsFactors = FALSE)
  normalize <- function(s) {
    s <- tolower(trimws(s))
    s <- gsub("[[:punct:]]", " ", s)   # replace all punctuation with space
    s <- gsub("\\s+", " ", s)          # collapse multiple spaces
    return(s)
  }
  
  manual$orig_norm <- normalize(manual$orig)
  manual$new_name <- trimws(manual$new_name)
  
  # lookup
  lookup <- manual$new_name
  names(lookup) <- manual$orig_norm
  
  full_norm <- normalize(x)
  
  curated <- x
  has_map <- full_norm %in% names(lookup)
  curated[has_map] <- lookup[full_norm[has_map]]
  
  if (verbose) {
    message(sprintf("Manual name curation applied to %d rows", sum(has_map)))
  }
  
  return(curated)
}
