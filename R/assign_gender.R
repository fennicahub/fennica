#' @title Assign gender.
#' @description Gender assign based on a first name.
#' @param x Character vector of genders (male, female, unknown)
#' @return Data frame with gender
#' @author Julia Matveeva yulmat@utu.fi
#' @references See citation("fennica")
#' @keywords utilities
#' @export
assign_gender <- function(x, current_gender = NULL,
                          dict_path = "../extdata/fennica_name_genders.csv") {
  # Load dictionary fresh
  dict <- data.table::fread(
    dict_path,
    colClasses = c(name = "character", gender = "character")
  )
  dict[, name_lower := tolower(trimws(name))]
  dict <- unique(dict, by = "name_lower")
  data.table::setkey(dict, name_lower)  # key enables fast join
  
  n <- length(x)
  out <- if (!is.null(current_gender)) as.character(current_gender) else rep(NA_character_, n)
  
  fill_idx <- is.na(out)
  if (!any(fill_idx)) return(out)
  
  # Split authors per record on '|' or legacy ';'
  authors_list <- strsplit(x[fill_idx], "\\s*[|;]\\s*", perl = TRUE)
  
  # Extract first-name token
  extract_firstname_token <- function(s) {
    s <- trimws(s)
    if (identical(s, "") || is.na(s)) return(NA_character_)
    if (grepl(",", s, fixed = TRUE)) {
      after <- trimws(sub(".*?,", "", s))
      tolower(trimws(sub("\\s+.*$", "", after)))
    } else {
      tolower(trimws(sub("\\s+.*$", "", s)))
    }
  }
  
  # Flatten first-name tokens across all records
  tokens <- unlist(lapply(authors_list, function(vec)
    vapply(vec, extract_firstname_token, "", USE.NAMES = FALSE)),
    use.names = FALSE)
  
  # Recombine genders per record (handle edge case: no tokens)
  if (length(tokens) == 0L) {
    recombined <- rep(NA_character_, length(authors_list))
  } else {
    # Lookup genders (correct column name is 'gender')
    genders_flat <- dict[.(tokens), on = "name_lower", gender]
    
    lens <- lengths(authors_list)
    grp  <- rep(seq_along(lens), times = lens)
    
    recombined <- vapply(split(genders_flat, grp), function(v) {
      v[is.na(v)] <- ""                       # preserve author positions
      g <- paste(v, collapse = " | ")
      g <- trimws(g)
      if (g == "" || grepl("^\\s*$", g)) NA_character_ else g
    }, character(1))
  }
  
  # Assign back and clean final output
  out[fill_idx] <- recombined
  out[trimws(out) == ""] <- NA_character_
  
  # Tidy separators: collapse duplicate bars/spaces, strip edge bars; empty -> NA
  clean_pipes <- function(s) {
    s <- trimws(s)
    s <- gsub("(\\s*\\|\\s*){2,}", " | ", s, perl = TRUE)         # collapse repeated separators
    s <- gsub("^\\s*\\|\\s*|\\s*\\|\\s*$", "", s, perl = TRUE)    # drop leading/trailing bar
    s <- trimws(s)
    s[s == ""] <- NA_character_
    s
  }
  
  out <- clean_pipes(out)
  
  out <- trimws(out)
  out <- tolower(out)
  out <- gsub("fmale", "female", out)
  out <- gsub("male ", "male", out)
  out <- gsub("female ", "female", out)
  out <- gsub("nainen", "female", out)
  out <- gsub("mies", "male", out)
  
  out
}
