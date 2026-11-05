#' Is Roman
#'
#' Moved from funcs.R. Documentation to be added.
#' @keywords internal
#' @export
is.roman <- function(x) {
  
  x <- gsub("\\.", NA, x)
  
  check.roman <- function(x) {
    
    if (is.na(x) || x == "") {
      return(FALSE)
    }
    
    xs <- unlist(strsplit(x, "-"), use.names = FALSE)
    isr <- logical(length(xs))
    
    for (i in seq_along(xs)) {
      xi <- xs[[i]]
      
      tmp <- suppressWarnings(as.numeric(xi))
      tmp2 <- suppressWarnings(as.numeric(as.roman(xi)))
      
      is_numeric <- !is.na(tmp)
      is_roman_numeric <- !is.na(tmp2)
      
      isr[i] <- !is_numeric && is_roman_numeric
    }
    
    any(isr, na.rm = TRUE)
  }
  
  vapply(x, check.roman, logical(1), USE.NAMES = FALSE)
}
