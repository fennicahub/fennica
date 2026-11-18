#' @title Assign gender.
#' @description Assign author gender from a first-name dictionary. Genders
#'   already known (e.g. from the NLF author table) are kept; only records
#'   without a gender are looked up.
#' @param x Character vector of author names, one element per record. Several
#'   authors in a record are separated by '|' (or legacy ';'). Names are in
#'   the form "Surname, Firstname" or "Firstname Surname".
#' @param current_gender Optional character vector of known genders, same
#'   length as \code{x}. Records with a value here are not looked up.
#' @param dict_path Path to a CSV with columns \code{name} and \code{gender}.
#' @param keep_positions If \code{TRUE}, authors without a gender are kept as
#'   "NA" so that the i-th gender matches the i-th author
#'   ("male | NA | female"). If \code{FALSE} (default, the previous
#'   behaviour), they are dropped ("male | female").
#' @param drop_ambiguous If \code{TRUE}, first names listed with both genders
#'   in the dictionary are left unassigned. If \code{FALSE} (default, the
#'   previous behaviour), the first listed gender is used.
#' @return Character vector of the same length as \code{x}: "male", "female",
#'   several genders separated by " | ", or \code{NA}.
#' @author Julia Matveeva yulmat@utu.fi
#' @references See citation("fennica")
#' @keywords utilities
#' @export
assign_gender <- function(x, current_gender = NULL,
                          dict_path = "../extdata/fennica_name_genders.csv",
                          keep_positions = FALSE,
                          drop_ambiguous = FALSE) {
  
  sep_split <- "\\s*[|;]\\s*"
  
  # Map every spelling to "male" / "female"; anything else becomes NA.
  # Done per value, so separators between authors are never touched.
  normalize <- function(g) {
    g <- tolower(trimws(as.character(g)))
    g[g %in% c("male", "mies", "m")] <- "male"
    # "fmale" is not mapped: its one occurrence (Ibrahim) was a typo for male
    g[g %in% c("female", "nainen", "f")] <- "female"
    g[!g %in% c("male", "female")] <- NA_character_
    g
  }
  
  # Join the genders of one record's authors
  collapse_genders <- function(v) {
    if (length(v) == 0L || all(is.na(v))) return(NA_character_)
    if (keep_positions) v[is.na(v)] <- "NA" else v <- v[!is.na(v)]
    paste(v, collapse = " | ")
  }
  
  # First-name token: text after the first comma, else the first word
  first_name <- function(s) {
    s <- trimws(sub("^name:", "", s))
    s <- ifelse(grepl(",", s, fixed = TRUE), sub("^[^,]*,", "", s), s)
    s <- tolower(sub("\\s.*$", "", trimws(s)))
    s[is.na(s) | s == ""] <- NA_character_
    s
  }
  
  # ---- Dictionary -----------------------------------------------------------
  dict <- data.table::fread(
    dict_path,
    colClasses = c(name = "character", gender = "character")
  )
  dict <- data.table::data.table(
    name_lower = tolower(trimws(dict$name)),
    gender     = normalize(dict$gender)
  )
  dict <- dict[!is.na(dict$name_lower) & dict$name_lower != "" & !is.na(dict$gender)]
  
  n_gender  <- tapply(dict$gender, dict$name_lower, function(g) length(unique(g)))
  ambiguous <- names(n_gender)[n_gender > 1]
  if (length(ambiguous)) {
    message(length(ambiguous), " first names have both genders in the dictionary; ",
            if (drop_ambiguous) "they are left unassigned."
            else "the first listed gender is used.")
    if (drop_ambiguous) dict <- dict[!dict$name_lower %in% ambiguous]
  }
  dict <- unique(dict, by = "name_lower")
  lookup <- stats::setNames(dict$gender, dict$name_lower)
  
  # ---- Known genders --------------------------------------------------------
  x <- as.character(x)
  n <- length(x)
  
  if (!is.null(current_gender)) {
    if (length(current_gender) != n)
      stop("current_gender must have the same length as x")
    out <- vapply(strsplit(as.character(current_gender), sep_split, perl = TRUE),
                  function(v) collapse_genders(normalize(v)),
                  character(1))
  } else {
    out <- rep(NA_character_, n)
  }
  
  # ---- Look up the rest -----------------------------------------------------
  fill_idx <- which(is.na(out) & !is.na(x) & nzchar(trimws(x)))
  if (length(fill_idx) == 0L) return(out)
  
  authors_list <- strsplit(x[fill_idx], sep_split, perl = TRUE)
  lens         <- lengths(authors_list)
  tokens       <- first_name(unlist(authors_list, use.names = FALSE))
  genders_flat <- unname(lookup[tokens])      # NA where name not in dictionary
  
  # factor() keeps one group per record, also for records with no tokens,
  # so results cannot shift to the wrong record
  grp <- factor(rep(seq_along(lens), lens), levels = seq_along(lens))
  out[fill_idx] <- vapply(split(genders_flat, grp), collapse_genders,
                          character(1), USE.NAMES = FALSE)
  
  out
}