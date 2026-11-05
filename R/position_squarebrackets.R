#' Position Squarebrackets
#'
#' Moved from funcs.R. Documentation to be added.
#' @keywords internal
#' @export
position_squarebrackets <- function (x) {

  indsa <- sort(which(position_arabics(x))) # arabics
  indsb <- sort(unique(c(grep("\\[", x), grep("\\]", x)))) # square brackets
  inds <- sort(setdiff(indsb, indsa)) # square brackets that are not of form 91-[93]

  # Indicate positions in the page count sequence
  positions <- rep(FALSE, length(x))
  positions[inds] <- TRUE

  # Calculation of square bracket pages
  # depends on their position and dashes
  positions

}
