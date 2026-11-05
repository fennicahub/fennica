#' Polish Signature Statement
#'
#' Moved from funcs.R. Documentation to be added.
#' @keywords internal
#' @export
polish_signature_statement <- function (s) {

  hit <- any(grepl("[a-z]*?sup?[0-9]*?[a-z]*?", s))
  pages <- NA

  if (hit) {
    item <- str_extract(s, "^[a-z|0-9|-]*")
    pages <- str_extract(s, "[0-9]+")
    pages <- as.numeric(pages)
    names(pages) <- item

    if (str_detect(item, "-")) {
      items <- unlist(str_split(item, "-"))

      ind1 <- match(items[[1]], letters)
      ind2 <- match(items[[2]], letters)
      if (!is.na(ind1) & !is.na(ind2)) {
        items <- letters[ind1:ind2]
        pages <- rep(pages, length(items))
        names(pages) <- items
      } else {
        pages <- NA
      }
    }
  }

  pages

}
