#' Check Volumes
#'
#' Moved from funcs.R. Documentation to be added.
#' @keywords internal
#' @export
check_volumes <- function(x) {
  
  nvol <- NA
  vtext <- NA
  
  if (length(x) == 0 || all(is.na(x))) {
    return(list(n = nvol, text = vtext))
  }
  
  x <- as.character(x[1])
  x <- stringr::str_trim(x)
  
  if (is.na(x) || x == "") {
    return(list(n = nvol, text = vtext))
  }
  
  # v.4-6, 293  -> 3 volumes
  if (grepl("^v\\.[ ]*[0-9]+[ ]*-[ ]*[0-9]+.*$", x)) {
    
    n1 <- suppressWarnings(
      as.numeric(gsub("^v\\.[ ]*([0-9]+)[ ]*-[ ]*[0-9]+.*$", "\\1", x))
    )
    
    n2 <- suppressWarnings(
      as.numeric(gsub("^v\\.[ ]*[0-9]+[ ]*-[ ]*([0-9]+).*$", "\\1", x))
    )
    
    if (!is.na(n1) && !is.na(n2)) {
      nvol <- n2 - n1 + 1
      vtext <- paste0("v.", n1, "-", n2)
    }
  }
  
  list(n = nvol, text = vtext)
}
