#' @title Validate Names
#' @description Validation for names.
#' @param df.preprocessed Preprocessed data.frame.
#' @return Modified data.frame
#' @export
#' @author Ville Vaara and Leo Lahti \email{leo.lahti@@iki.fi}
#' @examples # \dontrun{validate_names(df.preprocessed)}
#' @keywords utilities
validate_names <- function(df.preprocessed) {

  message("Validate author names. Set non-valid names to NA")

  # Some basic validation
  # "V. P" -> NA
  df.preprocessed$author_name[grep("^[A-Z|a-z][\\.|\\,]+ *[A-Z|a-z]$", df.preprocessed$author_name)] <- NA

  # "V. P. H" -> NA
  df.preprocessed$author_name[grep("^[A-Z|a-z][\\.|\\,]+ *[A-Z|a-z][\\.|\\,]+ *[A-Z|a-z][\\.|\\,]*$", df.preprocessed$author_name)] <- NA

  # "V P" -> NA
  df.preprocessed$author_name[grep("^[A-Z|a-z] +[A-Z|a-z]$", df.preprocessed$author_name)] <- NA

  # "V P H" -> NA
  df.preprocessed$author_name[grep("^[A-Z|a-z] +[A-Z|a-z] +[A-Z|a-z]$", df.preprocessed$author_name)] <- NA

  return (df.preprocessed)
}
