#' Harmonize Sheets Help
#'
#' Moved from funcs.R. Documentation to be added.
#' @keywords internal
#' @export
harmonize_sheets_help <- function (s) {

  spl <- unlist(strsplit(s, ","))

  for (i in 1:length(spl)) {

    #if (length(grep("^[0-9] sheet", spl[[i]])) > 0) {
    #  xxx <- unlist(strsplit(spl[[i]], "sheet"), use.names = FALSE)
    #  n <- as.numeric(stringr::str_trim(xxx[[1]]))
    #  spl[[i]] <- paste(n, "sheets", sep = " ")
    #}

    if (length(grep("\\[^[0-9]|[a-z]\\] sheets", spl[[i]])) > 0) {
      xxx <- unlist(strsplit(spl[[i]], "sheet"), use.names = FALSE)
      n <- as.numeric(as.roman(stringr::str_trim(gsub("\\[", "", gsub("\\]", "", xxx[[1]])))))
      spl[[i]] <- paste(n, "sheets", sep = " ")
    }

  }

  # Combine again
  s <- paste(spl, collapse = ",")

  s
}
