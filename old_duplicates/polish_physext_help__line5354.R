polish_physext_help <- function(s, page.harmonize) {
  
  if (length(s) == 1 && is.na(s)) {
    s <- ""
  }
  
  # 141-174. [2] -> 141-174, [2]
  if (grepl("[0-9]+\\.", s)) {
    s <- gsub("\\.", ",", s)
  }
  
  # Shortcut for easy cases: "24p."
  if (length(grep("^[0-9]+ *p\\.*$", s)) > 0) {
    s <- as.numeric(stringr::str_trim(gsub(" {0,1}p\\.{0,1}$", "", s)))
  }
  
  # Volume and part information
  voln <- pick_volume(s)
  vols <- unname(pick_multivolume(s))
  parts <- pick_parts(s)
  
  if (length(vols) == 0) {
    vols <- NA
  } else {
    vols <- vols[1]
  }
  
  # "2 pts (96, 110 s.)" -> 96;110
  if (length(grep("[0-9]+ pts (*)", s)) > 0 && length(grep(";", s)) == 0) {
    s <- gsub(",", ";", s)
  }
  
  # Remove volume info
  s <- suppressWarnings(remove_volume_info(s))
  
  # Cleanup
  s <- gsub("^;*\\(", "", s)
  s <- gsub(" s\\.*$", "", s)
  s <- condense_spaces(s)
  
  # Remove trailing separators
  s <- gsub("[;:]+[[:space:]]*$", "", s)
  s <- condense_spaces(s)
  
  # 2v (130, 115) -> 130;115
  if (
    !is.na(s) &&
    length(vols) == 1 &&
    !is.na(vols) &&
    length(unlist(strsplit(s, ","), use.names = FALSE)) == vols &&
    !grepl(";", s)
  ) {
    s <- gsub(",", ";", s)
  }
  
  # Parse semicolon-separated components separately
  if (!is.na(s) && grepl(";", s)) {
    
    spl <- unlist(strsplit(s, ";", fixed = TRUE), use.names = FALSE)
    spl <- trimws(spl)
    spl <- spl[spl != ""]
    
    parsed <- lapply(spl, function(x) {unlist(polish_physext_help2(x, page.harmonize))})
    
    expected <- c(
      "multiplier",
      "squarebracket",
      "plate",
      "arabic",
      "roman",
      "sheet",
      "pagecount"
    )
    
    parsed <- lapply(parsed, function(x) {
      
      out <- setNames(rep(0, length(expected)), expected)
      common <- intersect(names(x), expected)
      out[common] <- suppressWarnings(as.numeric(x[common]))
      
      out
    })
    
    mat <- do.call(cbind, parsed)
    
    page.info <- rowSums(mat, na.rm = TRUE)
    
    # Multiplier should not be summed across components
    page.info[["multiplier"]] <- 1
    
  } else {
    
    page.info <- polish_physext_help2(s, page.harmonize)
  }
  
  # Extract total page count
  pagecount <- page.info[["pagecount"]]
  
  # Remove pagecount before prefixing component names
  page.info <- page.info[names(page.info) != "pagecount"]
  
  if (length(pagecount) == 0) {
    pagecount <- NA_real_
  } else {
    pagecount <- suppressWarnings(as.numeric(pagecount))
  }
  
  if (length(pagecount) == 0 || any(is.infinite(pagecount))) {
    pagecount <- NA_real_
  }
  
  if (length(pagecount) == 1 && !is.na(pagecount) && pagecount == 0) {
    pagecount <- NA_real_
  }
  
  # Final output
  names(page.info) <- paste0("pagecount.", names(page.info))
  
  page.info[["pagecount"]] <- as.vector(pagecount)
  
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
  
  page.info[["volnumber"]] <- as.vector(voln)
  page.info[["volcount"]] <- as.vector(vols)
  page.info[["parts"]] <- as.vector(parts)
  
  unlist(page.info)
}
