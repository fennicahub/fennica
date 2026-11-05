#' @title Estimate Missing Dimensions
#' @description Estimate missing dimension information.
#' @param gatherings Available gatherings information
#' @param height Available height information
#' @param width Available width information
#' @param obl Indicates height smaller than width
#' @param dimension.table Document dimension table (from dimension_table())
#' @param sheet.dimension.table Table to estimate sheet area.
#' 	  If not given, the table given by sheet_sizes() is used by default.
#' @return Augmented dimension information
#' @author Leo Lahti \email{leo.lahti@@iki.fi}
#' @examples # estimate_document_dimensions(gatherings = 2, height = 44)
#' @keywords utilities
#' @export
estimate_document_dimensions <- function(
    gatherings = NA,
    height = NA,
    width = NA,
    obl = NULL,
    dimension.table = NULL,
    sheet.dimension.table = NULL
) {
  
  first_or_na <- function(z, type = "character") {
    if (is.null(z) || length(z) == 0) {
      if (type == "numeric") return(NA_real_)
      return(NA_character_)
    }
    z <- z[1]
    if (length(z) == 0 || is.na(z)) {
      if (type == "numeric") return(NA_real_)
      return(NA_character_)
    }
    z
  }
  
  gatherings <- first_or_na(as.character(gatherings), "character")
  height <- suppressWarnings(as.numeric(first_or_na(height, "numeric")))
  width  <- suppressWarnings(as.numeric(first_or_na(width, "numeric")))
  
  if (is.null(obl) || length(obl) == 0) {
    obl <- NA
  } else {
    obl <- obl[1]
  }
  
  if (is.null(dimension.table)) {
    dimension.table <- dimension_table()
  }
  
  if (is.null(sheet.dimension.table)) {
    sheet.dimension.table <- sheet_area(verbose = FALSE)
  }
  
  if (is.na(gatherings) || gatherings == "NA") {
    gatherings <- NA_character_
  }
  
  if (all(is.na(c(gatherings, height, width)))) {
    return(list(gatherings = gatherings, height = height, width = width, obl = obl))
  }
  
  # Height and gatherings given
  if (is.na(width) && !is.na(height) && !is.na(gatherings)) {
    
    if (gatherings %in% colnames(dimension.table)) {
      
      s <- dimension.table[dimension.table$height == round(height), gatherings]
      width <- suppressWarnings(as.numeric(as.character(s[1])))
      
      if (length(width) == 0 || is.na(width)) {
        message(
          paste0(
            "Height (", height, ") does not correspond to the gatherings (",
            gatherings, ") and width is not provided: trying to match width instead"
          )
        )
        
        width <- height
        
        h2 <- dimension.table[
          which(as.character(dimension.table[, gatherings]) == round(width)),
          "height"
        ]
        
        height <- suppressWarnings(median(na.omit(as.numeric(as.character(h2)))))
      }
      
      if (is.na(height) || is.na(width)) {
        ind <- which(as.character(sheet.dimension.table$gatherings) == gatherings)
        
        width <- suppressWarnings(as.numeric(as.character(sheet.dimension.table[ind[1], "width"])))
        height <- suppressWarnings(as.numeric(as.character(sheet.dimension.table[ind[1], "height"])))
      }
    }
    
  } else if (!is.na(width) && is.na(height) && !is.na(gatherings)) {
    
    # Width and gatherings given
    if (gatherings %in% colnames(dimension.table)) {
      h2 <- dimension.table[
        which(as.character(dimension.table[, gatherings]) == round(width)),
        "height"
      ]
      
      height <- suppressWarnings(median(na.omit(as.numeric(as.character(h2)))))
    }
    
  } else if (is.na(width) && !is.na(height) && is.na(gatherings)) {
    
    # Only height given
    hh <- abs(as.numeric(as.character(dimension.table$height)) - height)
    ind <- which(hh == min(hh, na.rm = TRUE))
    
    width <- suppressWarnings(as.numeric(as.character(dimension.table[ind[1], "NA"])))
    
    if (length(width) == 0 || is.na(width)) {
      return(list(
        gatherings = unname(gatherings),
        height = unname(height),
        width = unname(width),
        obl = unname(obl)
      ))
    }
    
    width <- mean(width, na.rm = TRUE)
    
    gatherings <- estimate_document_dimensions(
      gatherings = NA,
      height = round(height),
      width = round(width),
      obl = obl,
      dimension.table = dimension.table,
      sheet.dimension.table = sheet.dimension.table
    )$gatherings
    
  } else if (is.na(width) && is.na(height) && !is.na(gatherings)) {
    
    # Only gatherings given
    ind <- which(as.character(sheet.dimension.table$gatherings) == gatherings)
    
    width <- suppressWarnings(as.numeric(as.character(sheet.dimension.table[ind[1], "width"])))
    height <- suppressWarnings(as.numeric(as.character(sheet.dimension.table[ind[1], "height"])))
    
  } else if (!is.na(width) && !is.na(height) && is.na(gatherings)) {
    
    # Width and height given; estimate gatherings
    hs <- suppressWarnings(as.numeric(as.character(dimension.table$height)))
    hdif <- abs(hs - height)
    
    inds <- which(hdif == min(hdif, na.rm = TRUE))
    
    ws <- dimension.table[inds, , drop = FALSE]
    ginds <- c()
    
    for (wi in seq_len(nrow(ws))) {
      d <- abs(suppressWarnings(as.numeric(as.character(unlist(ws[wi, ], use.names = FALSE)))) - width)
      ginds <- c(ginds, setdiff(which(d == min(d, na.rm = TRUE)), 1:2))
    }
    
    gs <- unique(colnames(dimension.table)[unique(ginds)])
    
    if (length(gs) == 1) {
      gatherings <- gs
    }
    
  } else if (!is.na(width) && is.na(height) && is.na(gatherings)) {
    
    # Only width given
    height <- suppressWarnings(as.numeric(
      dimension.table[
        which.min(abs(as.numeric(dimension.table[, "NA"]) - as.numeric(width))),
        "NA"
      ]
    ))
    
    height <- mean(height, na.rm = TRUE)
    
    gatherings <- estimate_document_dimensions(
      gatherings = NA,
      height = height,
      width = width,
      obl = obl,
      dimension.table = dimension.table,
      sheet.dimension.table = sheet.dimension.table
    )$gatherings
  }
  
  # Final scalar cleanup
  width <- suppressWarnings(as.numeric(first_or_na(width, "numeric")))
  height <- suppressWarnings(as.numeric(first_or_na(height, "numeric")))
  gatherings <- first_or_na(as.character(gatherings), "character")
  
  if (is.na(gatherings) || gatherings == "NA") {
    gatherings <- NA_character_
  }
  
  # In obl, width > height
  if (length(obl) == 1 && !is.na(obl) && isTRUE(as.logical(obl))) {
    if (!is.na(height) && !is.na(width)) {
      vals <- sort(c(height, width))
      height <- vals[1]
      width <- vals[2]
    }
  }
  
  list(
    gatherings = unname(gatherings),
    height = unname(height),
    width = unname(width),
    obl = unname(obl)
  )
}
