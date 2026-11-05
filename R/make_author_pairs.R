#' Make Author Pairs
#'
#' Moved from funcs.R. Documentation to be added.
#' @keywords internal
#' @export
make_author_pairs <- function(names, ids, dates) {
  
  names <- split_values(names)
  ids   <- split_values(ids)
  dates <- split_values(dates)
  
  max_len <- max(length(names), length(ids), length(dates))
  
  length(names) <- max_len
  length(ids)   <- max_len
  length(dates) <- max_len
  
  data.frame(
    author_name = names,
    author_id = ids,
    author_date = dates,
    stringsAsFactors = FALSE
  )
}
