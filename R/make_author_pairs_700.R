#' Make Author Pairs 700
#'
#' Moved from funcs.R. Documentation to be added.
#' @keywords internal
#' @export
make_author_pairs_700 <- function(names, ids) {
  
  names <- split_values(names)
  ids   <- split_values(ids)
  
  max_len <- max(length(names), length(ids))
  
  length(names) <- max_len
  length(ids)   <- max_len
  
  data.frame(
    author_name = names,
    author_id = ids,
    author_date = NA_character_,
    stringsAsFactors = FALSE
  )
}
