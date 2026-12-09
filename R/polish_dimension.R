#' @title Polish Dimension
#' @description Polish dimension field of a single document
#' @param x A dimension note (a single string of one document)
#' @param synonyms synonyms
#' @return Polished dimension information with the original string
#' 	   and gatherings and cm information collected from it
#' @author Leo Lahti \email{leo.lahti@@iki.fi}
#' @examples # polish_dimension("4")
#' @keywords internal
#' @export
polish_dimension <- function(x, synonyms) {
  
  s <- sorig <- as.character(x)
  
  # Harmonize terms
  small <- FALSE
  if (length(grep("sm", s)) > 0) {
    s <- gsub("sm ", "", gsub("sm\\.", "", s))
    small <- TRUE
  }
  
  obl <- FALSE
  if (length(grep("obl", s)) > 0) {
    s <- gsub("obl", "", s)
    obl <- TRUE
  }
  
  long <- FALSE
  if (length(grep("long", s)) > 0 || length(grep("\\+", s)) > 0) {
    long <- TRUE
    s <- gsub("long", "", s)
    s <- gsub("\\+", "", s)
  }
  
  vol <- width <- height <- NA
  s <- condense_spaces(s)
  
  # No units given: assume number refers to gatherings, not cm
  xx <- unique(stringr::str_trim(unlist(strsplit(s, " "), use.names = FALSE)))
  xx[xx == "NA"] <- NA
  xx[xx == "NAto"] <- NA
  
  if (length(grep("cm", xx)) == 0 && length(grep("[0-9]?o", xx)) == 0) {
    if (length(xx) == 1 && !is.na(xx)) {
      xx_num <- suppressWarnings(as.numeric(xx))
      if (!is.na(xx_num)) {
        xx <- paste0(xx_num, "to")
      }
    }
  } else {
    xx <- stringr::str_trim(unlist(strsplit(s, " "), use.names = FALSE))
  }
  
  hits <- unique(c(grep("[0-9]+[a-z]o", xx), grep("bs", xx)))
  
  gatherings <- NA
  if (length(hits) > 0) {
    g <- gsub(";;", "", xx[hits])
    g <- unique(g)
    
    if (length(g) != 1) {
      gatherings <- g
    } else {
      gatherings <- g
      
      if (long) {
        a <- unlist(strsplit(gatherings, ""), use.names = FALSE)
        ind <- min(which(is.na(suppressWarnings(as.numeric(a))))) - 1
        if (is.na(ind)) ind <- length(a)
        gatherings <- paste0(paste(a[1:ind], collapse = ""), "long")
        
      } else if (small) {
        a <- unlist(strsplit(gatherings, ""), use.names = FALSE)
        ind <- min(which(is.na(suppressWarnings(as.numeric(a))))) - 1
        if (is.na(ind)) ind <- length(a)
        gatherings <- paste0(paste(a[1:ind], collapse = ""), "small")
      }
    }
  }
  
  gatherings <- harmonize_dimension(gatherings, synonyms)
  
  if (length(gatherings) == 0) gatherings <- NA
  if (length(unique(gatherings)) > 1) gatherings <- NA
  
  # 4to-4to / 4to-2fo
  inds <- c(
    grep("^[0-9]+.o-[0-9]+.o$", gatherings),
    grep("^[0-9]+.o-[0-9]+.o-[0-9]+.o$", gatherings)
  )
  
  if (length(inds) > 0) {
    li <- lapply(gatherings[inds], function(z) {
      unique(unlist(strsplit(z, "-"), use.names = FALSE))
    })
    
    same_inds <- inds[sapply(li, length) == 1]
    
    if (length(same_inds) > 0) {
      gatherings[same_inds] <- unlist(li[sapply(li, length) == 1], use.names = FALSE)
    }
    
    diff_inds <- setdiff(inds, same_inds)
    if (length(diff_inds) > 0) {
      gatherings[diff_inds] <- NA
    }
  }
  
  gatherings <- unlist(gatherings, use.names = FALSE)
  
  inds <- grep("^[0-9]+.o, [0-9]+.o$", gatherings)
  gatherings[inds] <- gsub("\\.;", "-", gatherings[inds])
  
  # Pick cm dimensions
  xx <- unique(stringr::str_trim(unlist(strsplit(s, " "), use.names = FALSE)))
  
  if (length(grep("x", xx)) > 1) {
    width <- NA
    height <- NA
  }
  
  if (length(grep("cm", xx)) > 0 && length(grep("x", xx)) == 1) {
    
    parts <- unlist(strsplit(xx, "cm"), use.names = FALSE)
    parts <- stringr::str_trim(unlist(strsplit(parts, " "), use.names = FALSE))
    
    i <- which(parts == "x")
    
    if (length(i) == 1 && i > 1 && i < length(parts)) {
      left  <- suppressWarnings(as.numeric(stringr::str_trim(parts[i - 1])))
      right <- suppressWarnings(as.numeric(stringr::str_trim(parts[i + 1])))
      
      if (length(left) == 1 && length(right) == 1 &&
          !is.na(left) && !is.na(right)) {
        height <- left
        width  <- right
      }
    }
    
  } else if (length(grep("cm", xx)) > 0 && length(grep("x", xx)) == 0) {
    
    parts <- stringr::str_trim(unlist(strsplit(xx, " "), use.names = FALSE))
    i <- which(parts == "cm")
    
    if (length(i) == 1 && i > 1) {
      h <- suppressWarnings(as.numeric(stringr::str_trim(parts[i - 1])))
      
      if (length(h) == 1 && !is.na(h)) {
        height <- h
      }
    }
    
    width <- NA
  }
  
  # Force scalar width/height
  if (length(width) != 1) width <- NA
  if (length(height) != 1) height <- NA
  
  # Obl: height < width
  if (!is.na(width) && !is.na(height)) {
    dims <- c(height, width)
    
    if (obl) {
      dims <- rev(sort(dims))
    }
    
    height <- dims[[1]]
    width  <- dims[[2]]
  }
  
  gatherings <- paste(gatherings, collapse = ";")
  
  list(
    original = sorig,
    gatherings = gatherings,
    width = width,
    height = height,
    obl = obl
  )
}
