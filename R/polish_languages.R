#' Polish Languages
#'
#' Moved from funcs.R. Documentation to be added.
#' @keywords internal
#' @export
polish_languages <- function(x) {

  # Convert to polished language names as in
  # http://www.loc.gov/marc/languages/language_code.html
  abrv <- read.csv(system.file("extdata/language_abbreviations.csv", package = "fennica"), sep = "\t", header = TRUE, encoding = "UTF-8")

  # Preprocess input data: replace empty strings with NA
  x[x == "" | x == " "] <- NA  # Replace empty strings with NA

  # Convert pipe '|' to semicolon ';'
  x <- gsub("\\|", ";", x)

  # Create a mapping of abbreviations to full language names using abrv
  # Use the match() function for mapping
  df.transformed <- data.frame(
    language_original = x,

    language_count = sapply(x, function(lang) {
      if (is.na(lang)) return(NA)  # Return NA if the language is NA
      length(unlist(strsplit(lang, "\\;")))  # Count the number of languages separated by ';'
    }),

    multiple = sapply(x, function(lang) {
      if (is.na(lang)) return(NA)  # Return NA if the language is NA
      lang_count <- length(unlist(strsplit(lang, "\\;")))
      return(lang_count > 1)  # TRUE if multiple languages, FALSE otherwise
    }),

    full_language_name = sapply(x, function(lang) {
      if (is.na(lang)) return(NA)  # Return NA if the language is NA
      full_langs <- unlist(strsplit(lang, "\\;"))

      # Map abbreviations to full names, and mark unrecognized abbreviations
      full_names <- sapply(full_langs, function(l) {
        match_idx <- match(l, abrv$synonyme)  # Find the index of the abbreviation in abrv$synonyme
        if (!is.na(match_idx)) {
          return(abrv$name[match_idx])  # Return the full name from abrv$name
        } else {
          return("Unrecognized")  # Mark as unrecognized if no match is found
        }
      })

      paste(full_names, collapse = ";")  # Use ";" to separate full names
    }),

    language_primary = sapply(x, function(lang) {
      if (is.na(lang)) return(NA)  # Return NA if the language is NA
      first_lang <- unlist(strsplit(lang, "\\;"))[1]
      match_idx <- match(first_lang, abrv$synonyme)  # Find the index of the abbreviation in abrv$synonyme
      if (!is.na(match_idx)) {
        return(abrv$name[match_idx])  # Return the full name of the primary language
      } else {
        return("Unrecognized")  # Mark as unrecognized if no match is found
      }
    })
  )

  return(df.transformed)
}
