#' @title Write Summary Table
#' @description Write xtable in a file
#' @param x a vector or matrix
#' @param filename output file
#' @param count Add total count of cases in the beginning
#' @param sort.by Column used for sorting. The Count is the default.
#' @param na.rm Remove NA entries
#' @param add.percentages Add percentage information to the table. This indicates the total fraction of the count, calculated from all input entries if na.rm is FALSE, and from non-NA entries if na.rm is TRUE.
#' @return Table indicating the count for each unique entry in the input  vector or matrix. The function writes the statistics in the file.
#' @export
#' @author Leo Lahti \email{leo.lahti@@iki.fi}, Julia Matveeva \email{yulmat@@utu.fi},
#' @examples \dontrun{tab <- write_xtable(x, "tmp.tab")}
#' @keywords utilities
write_xtable <- function (x, filename = NULL, count = FALSE, sort.by = "Count", na.rm = TRUE, add.percentages = FALSE) {
  
  xorig <- x
  
  if (is.data.frame(x) && ncol(x) == 1) {
    x <- as.vector(x[,1])
  }
  
  if (is.factor(x)) {
    x <- as.character(x)
  }
  
  # Total before removing NAs
  if (is.null(dim(xorig))) {
    ntotal <- length(xorig)
  } else {
    ntotal <- nrow(xorig)
  }
  
  # Remove NAs
  if (na.rm) {
    if (is.null(dim(x))) {
      x <- x[!is.na(x)]
    } else {
      keep <- which(rowMeans(is.na(x)) < 1)
      if (length(keep) > 0) {
        x <- x[keep, , drop = FALSE]
      } else {
        x <- NULL
      }
    }
  }
  
  tab <- NULL
  
  if (is.vector(x)) {
    
    if (length(x) == 0 && !is.null(filename)) {
      write("The input list is empty.", file = filename)
      return(NULL)
    }
    
    if (count) {
      counts <- rev(sort(table(x)))
      tab <- data.frame(Name = names(counts), Count = as.vector(counts))
    }
    
    if (is.null(filename)) {
      return(tab)
    }
    
  } else if (is.matrix(x) || is.data.frame(x)) {
    
    if (is.null(colnames(x))) {
      colnames(x) <- paste0("X", 1:ncol(x))
    }
    
    id <- apply(x, 1, function(x) paste(x, collapse = "-"))
    ido <- rev(sort(table(id)))
    
    tab <- as.data.frame(x)
    
    if (count) {
      idn <- ido[match(id, names(ido))]
      tab[, "Count"] <- idn
    }
    
    tab <- tab[!duplicated(tab), , drop = FALSE]
    
    if (is.null(filename) && count) {
      tab <- tab[rev(order(tab[, "Count"])), , drop = FALSE]
      rownames(tab) <- NULL
      return(tab)
    }
    
    if (nrow(tab) > 0) {
      if (count && !"Count" %in% colnames(tab)) {
        colnames(tab) <- c(colnames(tab), "Count")
      }
      rownames(tab) <- NULL
    } else {
      tab <- NULL
    }
  } else {
    stop("Unsupported input type for write_xtable().")
  }
  
  if (is.null(tab)) {
    if (!is.null(filename)) {
      write("The input list is empty.", file = filename)
    }
    return(NULL)
  }
  
  # Arrange
  if (!sort.by %in% c("Count", colnames(tab))) {
    sort.by <- if ("Name" %in% colnames(tab)) "Name" else colnames(tab)[1]
  }
  
  s <- as.character(tab[, sort.by])
  n <- suppressWarnings(as.numeric(s))
  
  if (all(!is.na(n[!is.na(s)]))) {
    o <- rev(order(n))
  } else {
    o <- order(s)
  }
  
  tab <- tab[o, , drop = FALSE]
  
  # Add fraction
  if (add.percentages && count) {
    tab <- cbind(
      tab,
      Percentage = round(100 * as.numeric(tab[, "Count"]) / ntotal, 2)
    )
  }
  
  if (count) {
    if (!is.null(tab) && nrow(tab) > 1) {
      tab <- as.data.frame(apply(tab, 2, as.character), stringsAsFactors = FALSE)
    }
  }
  
  if (!is.null(filename)) {
    message(paste("Writing", filename))
    write.table(tab, file = filename, quote = FALSE, sep = "\t", row.names = FALSE)
  }
  
  if (!count && ("Count" %in% names(tab))) {
    tab <- tab[, -ncol(tab), drop = FALSE]
  }
  
  tab
}
