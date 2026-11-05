#' @title Pick multivolume
#' @description Pick volume information for multi-volume documents.
#' @param x Page number field. Vector or factor of strings.
#' @return Volume information
#' @author Leo Lahti \email{leo.lahti@@iki.fi}
#' @examples \dontrun{pick_multivolume("v.1-3, 293")}
#' @keywords utilities
#' @export
pick_multivolume <- function (x) {

  vols <- NA

  if (!is.na(x) && grepl("^[0-9]+ pts in [0-9]+v\\.", x)) {
    x <- gsub("^[0-9]+ pts in ", "", x)
  }

  if (!is.na(x) && grepl("^[0-9]+ pts \\([0-9]+ *v\\.*\\)", x)) {
    x <- gsub("^[0-9]+ pts \\(", "", x)
    x <- gsub("\\)", "", x)
  }

  if (!is.na(x) && x == "v.") {
    vols <- 1
  } else if (!is.na(x) && grepl("^[0-9]* {0,1}v\\.{0,1}$", x)) {
    vols <- as.numeric(stringr::str_trim(gsub("v\\.{0,1}", "", x)))
  } else if (!is.na(x) && grepl("^v\\.", x)) {
    vols <- check_volumes(x)$n
  } else if (!is.na(x) && grepl("v\\.", x)) {
    vols <- sapply(x, function (xx) {
      s2 <- gsub("v\\.", "SPLITMEHERE", xx)
      s2 <- unlist(strsplit(s2, "SPLITMEHERE"))
      s2 <- s2[s2 != ""]
      as.numeric(s2)
    })
    if (grepl(";", x)) {
      vols <- length(strsplit(x, ";")[[1]])
    }
  }

  if (length(vols) == 0) {vols <- NA}

  vols

}
