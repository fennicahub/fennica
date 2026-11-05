#' Remove Terms Help
#'
#' Moved from funcs.R. Documentation to be added.
#' @keywords internal
#' @export
remove_terms_help <- function (x, term, where) {

    # remove elements that are identical with the term
    x[x == term] = ""

    # Speedup: return if all handled already
    if (all(x == "")) {return(x)}

    # Here no spaces around the term needed, elsewhere yes
    if ("all" %in% where) {

      # begin
      rms <- paste("^", term, "[ |\\.|\\,]", sep = "")
      x <- gsub(rms, " ", x)

      # middle
      x <- gsub(paste(" ", term, "[ |\\.|\\,]", sep = ""), " ", x)

      # end
      rms <- paste(" ", term, "$", sep = "")
      x <- gsub(rms, " ", x)
    }

    if ("full" %in% where) {

      x <- gsub(term, " ", x)

    }

    if ("begin" %in% where) {

      rms <- paste("^", term, "[ |\\.|\\,]", sep = "")
      x <- gsub(rms, " ", x)

    }

    if ("middle" %in% where) {

      x <- gsub(paste(" ", term, "[ |\\.|\\,]", sep = ""), " ", x)

    }

    if ("end" %in% where) {

      rms <- paste(" ", term, "$", sep = "")
      x <- gsub(rms, " ", x)

    }

    x

}
