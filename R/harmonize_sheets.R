#' Harmonize Sheets
#'
#' Moved from funcs.R. Documentation to be added.
#' @keywords internal
#' @export
harmonize_sheets <- function (s, harm) {

  if (length(grep("[0-9]leaf", s))>0) {
    s <- gsub("leaf", " leaf", s)
  }

  # Harmonize
  s <- as.character(map(s, harm, mode = "recursive"))

  # Harmonize '* sheets'
  sheet.inds <- grep("sheet", s)
  s[sheet.inds] <- sapply(s[sheet.inds], function (si) {harmonize_sheets_help(si)})

  # Move into sheet synonyme table (had some problems hence here for now) ?
  s <- gsub("leaf", "sheet", s)
  s <- gsub("leave", "sheet", s)
  s <- gsub("^1 sheets$", "1 sheet", s)
  s <- gsub("^sheet$", "1 sheet", s)
  s <- gsub("^sheets$", "2 sheets", s)
  s <- gsub("1 leaf \\(\\[2\\]p\\.\\)", "1 sheet", s)

  s <- condense_spaces(s)

  s

}
