#' @title Polish author 
#' @description Polish author. 
#' @param s Vector of author names 
#' @param stopwords Stopwords 
#' @param verbose verbose 
#' @return Polished vector 
#' @author Leo Lahti \email{leo.lahti@@iki.fi} 
#' @references See citation("fennica") 
#' @examples # s2 <- polish_author("Smith, William") 
#' @keywords utilities
#' 
#' @export
polish_author <- function(s, verbose = FALSE) {
  
  s <- as.character(s)
  s <- stringi::stri_trans_nfc(s)
  s <- trimws(s)
  s[s == ""] <- NA
  s <- tolower(s)
  
  # Keep original order for mapping back
  sorig <- s
  suniq <- unique(sorig)
  s <- suniq
  
  if (verbose) {
    message(paste("Polishing author field:", length(suniq), "unique entries"))
  }
  
  # Basic cleaning
  s <- stringr::str_trim(s)
  s <- gsub(",+$", "", s)
  s <- gsub("[0-9]", "", s)
  s <- gsub("[\\[\\]()?]", "", s, perl = TRUE)
  s <- gsub("-+", "-", s)
  s <- stringr::str_trim(s)
  s[s == ""] <- NA
  

  s_clean <- s
  
  first <- last <- rep(NA_character_, length(s_clean))
  
  inds1 <- grep(",", s_clean)
  if (length(inds1) > 0) {
    first[inds1] <- pick_firstname(s_clean[inds1], format = "last, first")
    last[inds1]  <- pick_lastname(s_clean[inds1], format = "last, first")
  }
  
  inds2 <- setdiff(grep(" ", s_clean), inds1)
  if (length(inds2) > 0) {
    first[inds2] <- pick_firstname(s_clean[inds2], format = "first last")
    last[inds2]  <- pick_lastname(s_clean[inds2], format = "first last")
  }
  
  inds3 <- which(is.na(first) & is.na(last) & !is.na(s_clean))
  if (length(inds3) > 0) {
    last[inds3] <- as.character(s_clean[inds3])
  }
  
  inds <- which(!is.na(first) | !is.na(last))
  
  for (i in inds) {
    fi <- first[[i]]
    la <- last[[i]]
    
    fi <- if (!is.na(fi)) unlist(strsplit(fi, " "), use.names = FALSE) else character(0)
    la <- if (!is.na(la)) unlist(strsplit(la, " "), use.names = FALSE) else character(0)
    
    if (length(fi) == 0) fi <- NA_character_
    if (length(la) == 0) la <- NA_character_
    
    if (!all(is.na(fi)) && !all(is.na(la))) {
      fi_last <- tail(fi, 1)
      la_str  <- paste(la, collapse = " ")
      
      if (!is.na(fi_last) && !is.na(la_str) && fi_last == la_str) {
        fi <- fi[-length(fi)]
      }
    }
    
    first[[i]] <- if (length(fi) == 0 || all(is.na(fi))) {
      NA_character_
    } else {
      paste(fi[!is.na(fi)], collapse = " ")
    }
    
    last[[i]] <- if (length(la) == 0 || all(is.na(la))) {
      NA_character_
    } else {
      paste(la[!is.na(la)], collapse = " ")
    }
  }
  
  nametab <- data.frame(
    last = unname(last),
    first = unname(first),
    stringsAsFactors = FALSE
  )
  
  nametab$last  <- capitalize(nametab$last, "all.words")
  nametab$first <- capitalize(nametab$first, "all.words")
  
  nametab$first <- condense_spaces(gsub("\\.", " ", nametab$first))
  nametab$last  <- condense_spaces(gsub("\\.", " ", nametab$last))
  
  nametab$first <- stringr::str_trim(gsub("[,.]+$", "", nametab$first))
  nametab$last  <- stringr::str_trim(gsub("[,.]+$", "", nametab$last))
  
  nametab$first <- sub(",\\s*-$", "", nametab$first)
  nametab$last  <- sub(",\\s*-$", "", nametab$last)
  
  nametab$first[nametab$first %in% c("", "NA")] <- NA
  nametab$last[nametab$last %in% c("", "NA")] <- NA
  
  # nametab$first <- vapply(nametab$first, clean_name_cell, character(1))
  # nametab$last  <- vapply(nametab$last, clean_name_cell, character(1))
  
  nametab$first <- clean_name_col(nametab$first)
  nametab$last <- clean_name_col(nametab$last)
  
  full.name <- dplyr::case_when(
    !is.na(nametab$last) & !is.na(nametab$first) ~ paste(nametab$last, nametab$first, sep = ", "),
    !is.na(nametab$last) ~ nametab$last,
    !is.na(nametab$first) ~ nametab$first,
    TRUE ~ NA_character_
  )
  
  full.name <- sub(",\\s*-$", "", full.name)
  full.name <- clean_name_col(full.name)
  
  idx <- match(sorig, suniq)
  
  out <- data.frame(
    full_name = full.name[idx],
    first = nametab$first[idx],
    last = nametab$last[idx],
    stringsAsFactors = FALSE
  )
  
  rownames(out) <- NULL
  out
}
