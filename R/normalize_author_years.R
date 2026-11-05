#' Normalize Author Years
#'
#' Moved from funcs.R. Documentation to be added.
#' @keywords internal
#' @export
normalize_author_years <- function(x) {
  x <- as.character(x)
  x <- stringr::str_squish(x)
  
  # Non-lifespan fields
  x[grepl("toiminta[- ]aika", x, ignore.case = TRUE)] <- NA
  x[grepl("-luku", x, ignore.case = TRUE)] <- NA
  
  # Finnish textual cases
  x <- gsub(
    "syntynyt\\s+ehkä\\s+([0-9]{4})-luvulla[,\\.]?\\s+kuollut\\s+([0-9]{4})[,\\.]?",
    "\\1-\\2",
    x,
    ignore.case = TRUE
  )
  
  # death-only
  x <- gsub("kuollut\\s+([0-9]{4})/([0-9]{4})", "-\\1", x, ignore.case = TRUE)
  x <- gsub("kuollut\\s+([0-9]{4})", "-\\1", x, ignore.case = TRUE)
  
  # alternatives: keep first
  x <- gsub("([0-9]{1,4})\\s+tai\\s+[0-9]{1,4}\\??", "\\1", x, ignore.case = TRUE)
  
  # BCE / CE
  x <- gsub("\\beaa\\.?\\b|\\bekr\\.?\\b|\\be\\.kr\\.?\\b|\\bbc\\.?\\b", "BCE", x, ignore.case = TRUE)
  x <- gsub("\\bjaa\\.?\\b|\\bjkr\\.?\\b|\\bj\\.kr\\.?\\b", "CE", x, ignore.case = TRUE)
  
  x <- gsub("\\bnoin\\b", "", x, ignore.case = TRUE)
  x <- gsub("~", "", x)
  
  # [ -0524,-0523 ]-[ -0455,-0454 ] -> -0524--0455
  x <- gsub(
    "\\[\\s*(-?0*[0-9]+)\\s*,\\s*-?0*[0-9]+\\s*\\]-\\[\\s*(-?0*[0-9]+)\\s*,\\s*-?0*[0-9]+\\s*\\]",
    "\\1-\\2",
    x
  )
  
  # [1955,1955]- -> 1955-
  x <- gsub("\\[\\s*(-?0*[0-9]+)\\s*,[^\\]]+\\]", "\\1", x)
  
  # EDTF interval: -0629/-0611 -> -0629
  x <- gsub("(-?[0-9]+)/(-?[0-9]+)", "\\1", x)
  
  # BCE ranges
  x <- gsub(
    "^\\s*([0-9]+)\\s*BCE\\s*-\\s*([0-9]+)\\s*BCE\\s*$",
    "-\\1--\\2",
    x,
    ignore.case = TRUE
  )
  
  # BCE to CE
  x <- gsub(
    "^\\s*([0-9]+)\\s*BCE\\s*-\\s*([0-9]+)\\s*CE\\s*$",
    "-\\1-\\2",
    x,
    ignore.case = TRUE
  )
  
  # single BCE
  x <- gsub("^\\s*([0-9]+)\\s*BCE\\s*$", "-\\1", x, ignore.case = TRUE)
  
  # Remove punctuation/noise
  x <- gsub("\\[blank\\]", "?", x)
  x <- gsub("\\[sic\\.\\]", "", x)
  x <- gsub("^&lt;|&gt;$|&gt;-$", "", x)
  x <- gsub("[\\^\\|]", "", x)
  x <- gsub("\\?$", "", x)
  x <- gsub("^[,.]+|[,.]+$", "", x)
  x <- gsub("\\.$", "", x)
  
  # full dates / long numerics: 19600209 -> 1960
  x <- gsub("\\b([0-9]{4})[0-9]{2,4}\\b", "\\1", x)
  
  # remove leading zeros but keep minus
  x <- gsub("(?<![0-9])(-?)0+([0-9]+)", "\\1\\2", x, perl = TRUE)
  
  stringr::str_squish(x)
}
