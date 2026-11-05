#' Roman2arabic
#'
#' Moved from funcs.R. Documentation to be added.
#' @keywords internal
#' @export
roman2arabic <- function (x) {

  if (length(grep("vj", x)) == 1) {
    x <- gsub("j", "i", x)
  }

  helpf <- function(xi) {

    # Return numeric hits immediately (such as "4387")
    if (grepl("^[0-9]+$", xi)) {
      xr <- xi
    } else if (length(grep("-", xi)) > 0) {
      x2 <- stringr::str_trim(unlist(strsplit(xi, "-"), use.names = FALSE))
      n <- suppressWarnings(as.numeric(as.roman(x2)))
      n[is.na(n)] <- x2[is.na(n)] # vii-160
      xr <- paste(n, collapse = "-")
    } else {
      xr <- suppressWarnings(as.numeric(as.roman(xi)))
    }
    xr
  }

  sapply(x, function (xi) {helpf(xi)}, USE.NAMES = FALSE)

}
