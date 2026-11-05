#' Parse Author Year Direct
#'
#' Moved from funcs.R. Documentation to be added.
#' @keywords internal
#' @export
parse_author_year_direct <- function(xi) {
  xi <- stringr::str_squish(as.character(xi))
  
  if (is.na(xi) || xi == "") {
    return(c(NA_real_, NA_real_))
  }
  
  # -383--321
  if (grepl("^-[0-9]+--[0-9]+$", xi)) {
    nums <- regmatches(xi, gregexpr("-?[0-9]+", xi))[[1]]
    return(as.numeric(nums[1:2]))
  }
  
  # -20-40 = BCE to CE
  if (grepl("^-[0-9]+-[0-9]+$", xi)) {
    nums <- regmatches(xi, gregexpr("-?[0-9]+", xi))[[1]]
    return(as.numeric(nums[1:2]))
  }
  
  # 85-165
  if (grepl("^[0-9]{1,4}-[0-9]{1,4}$", xi)) {
    nums <- as.numeric(strsplit(xi, "-", fixed = TRUE)[[1]])
    return(nums[1:2])
  }
  
  # 1955-
  if (grepl("^[0-9]{1,4}-$", xi)) {
    return(c(as.numeric(sub("-", "", xi)), NA_real_))
  }
  
  # -1694 = death only
  if (grepl("^-[0-9]{1,4}$", xi)) {
    return(c(NA_real_, abs(as.numeric(xi))))
  }
  
  # single year
  if (grepl("^[0-9]{1,4}$", xi)) {
    return(c(as.numeric(xi), NA_real_))
  }
  
  NULL
}
