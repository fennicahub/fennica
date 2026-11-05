#' Polish Place Help
#'
#' Moved from funcs.R. Documentation to be added.
#' @keywords internal
#' @export
polish_place_help <- function (x, s, verbose = FALSE) {

  # London i.e. The Hague ->  The Hague
  # In the Yorke at London -> London
  # TODO use handle_ie function here or make an improved version
  x <- splitpick(x, " i.e ", 2)
  x <- splitpick(x, " at ", 2)

  # NOTE: this step may loose info on original country
  # london re/now edinburgh -> london
  x <- splitpick(x, " re ", 1)

  # New York N Y -> New York NY
  if (length(grep(" [a-z] [a-z]$", x))>0) {
    n <- nchar(x)
    x <- paste(substr(x, 1, n-2), substr(x, n, n), sep = "")
  }

  # Remove - may loose considerable information ?
  # However looks very useful in practice
  # If the term is not on synonyme list but all its subterms are,
  # then select the first term
  # ie "zurich cologne" becomes "zurich"
  if (!is.na(x) && any(!is.na(s)) && !(x %in% na.omit(s))) {
    spl <- unlist(strsplit(x, " "), use.names = FALSE)
    inds <- which(!is.na(match(spl, c(s, "new"))))

    if (length(inds) > 0) {
      # Keep only those terms that are on synonyme list
      # and exception terms "new"
      x <- paste(unique(spl[inds]), collapse = " ")
    }
  }



  return(x)

}
