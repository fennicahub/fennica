#' @title Polish Publication Frequency
#' @description Harmonize publication frequencies.
#' @param x publication frequency field (a vector)
#' @return data.frame with one row per element of \code{x}
#' @export
#' @author Leo Lahti \email{leo.lahti@@iki.fi}
#' @examples \dontrun{df <- polish_publication_frequency("Kerran vuodessa")}
#' @keywords utilities
polish_publication_frequency <- function(x) {
  
  x <- as.character(x)
  if (length(x) == 0) return(data.frame())
  
  # Work on unique values only; map back to original positions at the end
  xorig <- x
  xuniq <- unique(xorig)
  y <- xuniq
  
  y <- condense_spaces(tolower(y))
  y <- gsub("\\s*\\.$", "", y)        # Remove trailing period
  y <- gsub("^ca ", "", y)
  y <- gsub("\\?", " ", y)
  y <- gsub("'", " ", y)
  y <- gsub(" */ *", "/", y)
  y <- gsub("^[0-9]+ s$", "", y)
  y <- condense_spaces(y)
  
  f <- system.file("extdata/replace_special_chars.csv", package = "fennica")
  spechars <- suppressWarnings(read_mapping(f, sep = ";", mode = "table",
                                            include.lowercase = TRUE))
  y <- as.character(map(y, spechars, mode = "match"))
  
  res <- lapply(y, polish_publication_frequencies)
  
  # Every unique input must yield exactly one row, or the
  # match() below would assign results to the wrong records
  nr <- vapply(res, function(r) if (is.null(r)) 0L else NROW(r), integer(1))
  if (any(nr != 1L)) {
    stop("polish_publication_frequencies() did not return exactly one row for: ",
         paste(shQuote(xuniq[nr != 1L]), collapse = ", "))
  }
  
  df <- do.call(rbind, res)
  
  # Match to original indices and return
  df <- df[match(xorig, xuniq), , drop = FALSE]
  rownames(df) <- NULL
  df
}