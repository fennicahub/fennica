#' @title Enrich Data
#' @description Enrich data.
#' @param data.validated Validated data.frame
#' @param df.orig Original data.frame
#' @return Augmented data.frame
#' @export
#' @author Leo Lahti \email{leo.lahti@@iki.fi}
#' @examples \dontrun{df2 <- enrich_preprocessed_data(df)}
#' @keywords utilities
enrich_preprocessed_data <- function(df.preprocessed, df.orig) {

  # NOT processed:
  # - title
  pagecount <- width <- height <- NULL

  # This could be improved - varies in time !
  printrun <- 1000
  update.fields   <- names(df.preprocessed)

  # Note the source of page counts. Original MARC data by default.
  df.preprocessed$pagecount_from <- rep("original", nrow(df.preprocessed))

  # Always do. New field "author" needed for first edition recognition.
  # This is fast.
  if (any(c("author_name", "author_date") %in% update.fields)) {
    # this seems to take long even with only
    # 100 entries in df.preprocessed? -vv
    df.preprocessed <- enrich_author(df.preprocessed)
  }

  if ("publisher" %in% update.fields) {

    message("Self-published docs where author is known but publisher not")
    # Note: also unknown authors are considered as self-publishers
    message("Add a separate self-published field")
    tmp <- self_published(df.preprocessed)
    df.preprocessed$self_published <- tmp$self_published
    df.preprocessed$publisher <- tmp$publisher

  }

  # -------------------------------------------------------------------

  if (any(c("physical_extent", "physical_dimension") %in% update.fields)) {

    # Enrich dimensions before pagecount (some dimensions reclassified)
    df.preprocessed <- enrich_dimensions(df.preprocessed)

    # Enrich pagecount after dimensions
    df.preprocessed <- enrich_pagecount(df.preprocessed)

    message("Add estimated paper consumption")
    # Estimated print run size for paper consumption estimates
    # Paper consumption in sheets
    # (divide document area by standard sheet area
    sheet.area <- subset(sheet_sizes(), format == "sheet")$area
    df.preprocessed <- mutate(df.preprocessed,
            paper = printrun * (pagecount/2) * (width * height)/sheet.area)

    message("Add estimated print area")
    df.preprocessed <- mutate(df.preprocessed,
            print_area = (pagecount/2) * (width * height)/sheet.area)

  }

  message("Identify issues")
  df.preprocessed$issue <- is.issue(df.preprocessed)

  message("Custom gender information for Fennica")
  # For author names, use primarily the Finnish names database
  # hence use it to replace the genders assigned earlier
  library(fennica)
  firstname <- pick_firstname(df.preprocessed$author_name, format = "last, first")

  # Let us Finnish gender mappings override others
  gender.fi <- get_gender_fi()[, c("name", "gender")] # Finnish
  genderfi  <- get_gender(firstname, gender.fi)
  inds <- which(!is.na(genderfi))
  df.preprocessed$author_gender[inds] <- genderfi[inds]

  # Let us Fennica custom gender mappings override others
  gender.custom <- read_mapping("custom_gender_fennica.csv", sep = "\t",
               from = "name", to = "gender", mode = "table")
  gendercustom <- get_gender(firstname, gender.custom)
  inds <- which(!is.na(gendercustom))
  df.preprocessed$author_gender[inds] <- gendercustom[inds]

  message("-- Fennica publishers")
  df.preprocessed$publisher <- polish_publisher_fennica(df.preprocessed)

  message("Enrichment OK")
  return(df.preprocessed)


}
