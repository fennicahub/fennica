#' @title Polish physical_extent Help Field
#' @description Internal
#' @param s input char
#' @return vector
#' @author Leo Lahti \email{leo.lahti@@iki.fi}
#' @references See citation("bibliographica")
#' @keywords internal
#' @export
polish_physext_help <- function(s, page.harmonize) {
  
  # ------------------------------------------------------------
  # Missing value
  # ------------------------------------------------------------
  
  if (length(s) == 1 && is.na(s)) {
    s <- ""
  }
  
  
  # ------------------------------------------------------------
  # Basic normalization
  # ------------------------------------------------------------
  
  # 141-174. [2] -> 141-174, [2]
  if (grepl("[0-9]+\\.", s)) {
    s <- gsub("\\.", ",", s)
  }
  
  
  # Shortcut for easy cases: "24p."
  if (length(grep("^[0-9]+ *p\\.*$", s)) > 0) {
    
    s <- as.numeric(
      stringr::str_trim(
        gsub(
          " {0,1}p\\.{0,1}$",
          "",
          s
        )
      )
    )
  }
  
  
  # ------------------------------------------------------------
  # Volume / part information
  # ------------------------------------------------------------
  
  voln <- pick_volume(s)
  
  vols <- unname(
    pick_multivolume(s)
  )
  
  parts <- pick_parts(s)
  
  
  # Keep volume count scalar.
  # pick_multivolume() can occasionally return more than one value.
  if (length(vols) == 0) {
    vols <- NA
  } else {
    vols <- vols[1]
  }
  
  
  # ------------------------------------------------------------
  # Multiple parts
  # ------------------------------------------------------------
  
  # "2 pts (96, 110 s.)" -> 96;110
  if (
    length(grep("[0-9]+ pts (*)", s)) > 0 &&
    length(grep(";", s)) == 0
  ) {
    
    s <- gsub(
      ",",
      ";",
      s
    )
  }
  
  
  # ------------------------------------------------------------
  # Remove volume information
  # ------------------------------------------------------------
  
  s <- suppressWarnings(
    remove_volume_info(s)
  )
  
  
  # ------------------------------------------------------------
  # Cleanup
  # ------------------------------------------------------------
  
  s <- gsub(
    "^;*\\(",
    "",
    s
  )
  
  s <- gsub(
    " s\\.*$",
    "",
    s
  )
  
  s <- condense_spaces(s)
  
  
  # Remove trailing separators.
  # Important: "XIX, 183 pages ;" is not a multivolume record.
  s <- gsub(
    "[;:]+[[:space:]]*$",
    "",
    s
  )
  
  s <- condense_spaces(s)
  
  
  # ------------------------------------------------------------
  # Identify comma-separated volumes
  # ------------------------------------------------------------
  
  # Example:
  # 2v (130, 115)
  #
  # If the number of comma-separated units equals the stated
  # number of volumes, interpret them as separate volumes.
  if (
    !is.na(s) &&
    length(vols) == 1 &&
    !is.na(vols) &&
    length(
      unlist(
        strsplit(
          s,
          ","
        ),
        use.names = FALSE
      )
    ) == vols &&
    !grepl(";", s)
  ) {
    
    s <- gsub(
      ",",
      ";",
      s
    )
  }
  
  
  # ------------------------------------------------------------
  # Estimate pages
  # ------------------------------------------------------------
  
  # Semicolon separates individual volumes / components
  if (
    !is.na(s) &&
    grepl(";", s)
  ) {
    
    spl <- unlist(
      strsplit(
        s,
        ";"
      ),
      use.names = FALSE
    )
    
    spl <- trimws(spl)
    
    # Remove empty components
    spl <- spl[
      !is.na(spl) &
        spl != ""
    ]
    
    
    if (length(spl) == 0) {
      
      page.info <- polish_physext_help2(
        "",
        page.harmonize
      )
      
    } else {
      
      page.info <- sapply(
        spl,
        function(x) {
          
          polish_physext_help2(
            x,
            page.harmonize
          )
        }
      )
      
      
      # If there was only one element, make sure it has
      # matrix dimensions before summing rows.
      if (is.null(dim(page.info))) {
        
        page.info <- matrix(
          page.info,
          ncol = 1,
          dimnames = list(
            names(page.info),
            NULL
          )
        )
      }
      
      
      page.info <- apply(
        page.info,
        1,
        function(x) {
          
          sum(
            suppressWarnings(
              as.numeric(x)
            ),
            na.rm = TRUE
          )
        }
      )
      
      
      # Multiplier must not be added across volumes
      page.info[["multiplier"]] <- 1
    }
    
  } else {
    
    page.info <- polish_physext_help2(
      s,
      page.harmonize
    )
  }
  
  
  # ------------------------------------------------------------
  # Extract total page count
  # ------------------------------------------------------------
  
  pagecount <- page.info[["pagecount"]]
  
  
  # polish_physext_help2() returns:
  #
  # multiplier
  # squarebracket
  # plate
  # arabic
  # roman
  # sheet
  # pagecount
  #
  # Remove pagecount before prefixing component names.
  
  page.info <- page.info[
    names(page.info) != "pagecount"
  ]
  
  
  # ------------------------------------------------------------
  # Clean total page count
  # ------------------------------------------------------------
  
  if (length(pagecount) == 0) {
    
    pagecount <- NA_real_
    
  } else {
    
    pagecount <- suppressWarnings(
      as.numeric(pagecount)
    )
    
    if (
      length(pagecount) == 0 ||
      is.infinite(pagecount)
    ) {
      pagecount <- NA_real_
    }
  }
  
  
  # Zero means that no usable pagination was found
  if (
    length(pagecount) == 1 &&
    !is.na(pagecount) &&
    pagecount == 0
  ) {
    pagecount <- NA_real_
  }
  
  
  # ------------------------------------------------------------
  # Construct final output
  # ------------------------------------------------------------
  
  names(page.info) <- paste0(
    "pagecount.",
    names(page.info)
  )
  
  
  page.info[["pagecount"]] <- as.vector(
    pagecount
  )
  
  
  # Keep these fields scalar
  if (length(voln) == 0) {
    voln <- NA
  } else {
    voln <- voln[1]
  }
  
  if (length(parts) == 0) {
    parts <- NA
  } else {
    parts <- parts[1]
  }
  
  
  page.info[["volnumber"]] <- as.vector(
    voln
  )
  
  page.info[["volcount"]] <- as.vector(
    vols
  )
  
  page.info[["parts"]] <- as.vector(
    parts
  )
  
  
  unlist(
    page.info
  )
}
