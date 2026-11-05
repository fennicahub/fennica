#' Clean Name Col
#'
#' Moved from funcs.R. Documentation to be added.
#' @keywords internal
#' @export
clean_name_col <- function(x) {
  x <- as.character(x)
  x <- stringi::stri_trans_nfc(x)
  x <- stringi::stri_trim_both(x)
  x[x %in% c("", "NA", "Na", "na", "NaN", "nan") | is.na(x)] <- NA_character_
  
  out <- lapply(x, function(one) {
    
    if (is.na(one)) {
      return(NA_character_)
    }
    
    parts <- unlist(strsplit(one, ";", fixed = TRUE), use.names = FALSE)
    
    parts <- stringi::stri_trim_both(parts)
    parts <- parts[parts != "" & !is.na(parts)]
    
    parts <- stringi::stri_replace_all_regex(parts, ",+$", "")
    parts <- stringi::stri_replace_all_regex(
      parts,
      "\\b(Kääntäjä|Oppikirjailija|Kirjoittaja|Toimittaja|Suomentaja)\\b",
      "",
      opts_regex = stringi::stri_opts_regex(case_insensitive = TRUE)
    )
    
    parts <- stringi::stri_replace_all_regex(parts, "\\s+", " ")
    parts <- stringi::stri_trim_both(parts)
    parts <- stringi::stri_replace_all_regex(parts, ",+$", "")
    parts <- stringi::stri_trim_both(parts)
    
    parts <- parts[parts != "" & !is.na(parts)]
    parts <- unique(parts)
    
    if (length(parts) == 0) {
      NA_character_
    } else {
      paste(parts, collapse = "; ")
    }
  })
  
  unlist(out, use.names = FALSE)
}
