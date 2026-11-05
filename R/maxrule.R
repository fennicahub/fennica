#' Maxrule
#'
#' Moved from funcs.R. Documentation to be added.
#' @keywords internal
#' @export
maxrule <- function(x) {
  
  xx <- suppressWarnings(as.numeric(x))
  
  if (any(is.na(xx))) {
    xx <- suppressWarnings(
      as.numeric(
        unlist(
          strsplit(
            unlist(strsplit(x, "-"), use.names = FALSE),
            " "
          ),
          use.names = FALSE
        )
      )
    )
    
    xx <- xx[!is.na(xx)]
  }
  
  if (length(xx) == 0) {
    return(NA_real_)
  }
  
  max(xx)
}
