#' Polish Publication Frequencies
#'
#' Moved from funcs.R. Documentation to be added.
#' @keywords internal
#' @export
polish_publication_frequencies <- function (x) {

  # Convert with different languages. Use the one with least NAs
  # not an optimal hack but works for the time being..
  tmps <- list()
  # tmps[["English"]] <- suppressWarnings(polish_publication_frequency_english(x))
  tmps[["Swedish"]] <- suppressWarnings(polish_publication_frequency_swedish(x))
  tmps[["Finnish"]] <- suppressWarnings(polish_publication_frequency_finnish(x))
  lang <- names(which.min(sapply(tmps, function (tmp) {sum(is.na(tmp))})))
  tmp <- tmps[[lang]]

  # Convert all units to years
  unityears <- tmp$unit
  unityears <- gsub("year", "1", unityears)
  unityears <- gsub("month", as.character(1/12), unityears)
  unityears <- gsub("week", as.character(1/52), unityears)
  unityears <- gsub("day", as.character(1/365), unityears)
  unityears <- gsub("Irregular", NA, unityears)
  unityears <- gsub("Single", NA, unityears)

  suppressWarnings(
    annual <- as.numeric(as.character(tmp$freq)) / as.numeric(unityears)
  )

  # Provide harmonized textual explanations for each frequency
  annual2text <- publication_frequency_text(tmp$unit, annual)

  data.frame(freq = annual2text, annual = annual)

}
