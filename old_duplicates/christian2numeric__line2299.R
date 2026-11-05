christian2numeric <- function (x) {

  inds <- grep("a.d", x)
  if (length(inds) > 0) {
    x[inds] <- as.numeric(stringr::str_trim(gsub("a.d", "", x[inds])))
  }

  inds <- grep("b.c", x)
  if (length(inds) > 0) {
    x[inds] <- -as.numeric(stringr::str_trim(gsub("b.c", "", x[inds])))
  }

  return(x)
}
