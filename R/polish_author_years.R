#' Polish Author Years
#'
#' Moved from funcs.R. Documentation to be added.
#' @keywords internal
#' @export
polish_author_years <- function(x,
                         start_synonyms = NULL,
                         end_synonyms = NULL,
                         verbose = TRUE,
                         check = FALSE,
                         min.year = -3000,
                         max.year = as.numeric(format(Sys.time(), "%Y")) + 50) {
  
  x0 <- as.character(x)
  
  # Remove suspicious long strings
  inds <- which(nchar(x0) > 200 & grepl("\t", x0))
  if (length(inds) > 0) {
    x0[inds] <- NA
    warning(paste(
      "Removed",
      length(inds),
      "suspiciously long year entries"
    ))
  }
  
  x_clean <- normalize_author_years(x0)
  
  xuniq <- unique(tolower(x_clean))
  
  if (verbose) {
    message(paste("Polishing years:", length(xuniq), "unique cases"))
  }
  
  f <- system.file("extdata/months.csv", package = "fennica")
  months <- as.character(read.csv(f, header = TRUE)[, 1])
  months <- unique(c(months, tolower(months)))
  months <- months[rev(order(nchar(months)))]
  
  res <- lapply(xuniq, function(xi) {
    
    direct <- parse_author_year_direct(xi)
    if (!is.null(direct)) {
      return(direct)
    }
    
    a <- try(
      polish_year(
        xi,
        start_synonyms = start_synonyms,
        end_synonyms = end_synonyms,
        months,
        verbose
      ),
      silent = TRUE
    )
    
    if (inherits(a, "try-error")) {
      c(NA_real_, NA_real_)
    } else {
      as.numeric(a[1:2])
    }
  })
  
  res <- do.call(rbind, res)
  
  start_year <- res[, 1]
  end_year   <- res[, 2]
  
  if (check) {
    bad <- which(!is.na(start_year) & !is.na(end_year) & start_year > end_year)
    if (length(bad) > 0) {
      start_year[bad] <- NA
      end_year[bad] <- NA
    }
  }
  
  start_year[is.infinite(start_year)] <- NA
  end_year[is.infinite(end_year)] <- NA
  
  start_year[start_year < min.year | start_year > max.year] <- NA
  end_year[end_year < min.year | end_year > max.year] <- NA
  
  out_unique <- data.frame(
    key = xuniq,
    from = start_year,
    till = end_year
  )
  
  out <- out_unique[match(tolower(x_clean), out_unique$key), c("from", "till")]
  rownames(out) <- NULL
  
  message(paste(
    "Checking that the years are within the accepted range:",
    min.year,
    "-",
    max.year
  ))
  
  out
}
