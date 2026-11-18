library(arrow)
library(dplyr)
library(stringr)

# NOTE:
# The priority fields dataset (priority_fields_102026.parquet) is generated
# through preprocessing scripts in the "field_picking" folder. The main script,
# pick_fields.py, extracts and structures MARC fields for downstream analysis.
# This script reads the prepared Parquet file and performs further cleaning
# and harmonisation. Comments were generated with AI assistance and validated
# by Julia Matveeva.

url <- "https://a3s.fi/swift/v1/AUTH_3c0ccb602fa24298a6fe3ae224ca022f/fennica-container/priority_fields_102026.parquet"

df.orig <- arrow::read_parquet(url)


names(df.orig) <- c(
  "fikka_id", "id", "leader", "field_008", "other_system_id",          # 001, 999c, LDR, 008, 035a
  "author_name", "author_date", "language_work", "asteri_id",          # 100a, 100d, 100l, 100_0
  "language_041", "language_original",                                 # 041a, 041h
  "title_uniform",                                                     # 240a
  "title", "title_remainder", "title_part_number",                     # 245a, 245b, 245n
  "publication_place", "publisher",                                    # 260a, 260b
  "publication_place_264",                                             # 264a
  "physical_dimensions", "physical_extent",                            # 300c, 300a
  "publication_frequency",                                             # 310a
  "publication_dates",                                                 # 362a
  "UDC", "UDC_aux", "classification_084",                              # 080a, 080x, 084a
  "genre_655", "genre_655_source",                                     # 655a, 655_2
  "subject_650", "note_500",                                           # 650a, 500a
  "content_type_336",                                                  # 336a
  "contents_505",                                                      # 505a
  "summary_520",                                                       # 520a
  "variant_title_246",                                                 # 246a
  "title_uniform_130"                                                  # 130a
)
df.orig <- df.orig[, !is.na(names(df.orig)), drop = FALSE]
df.orig <- slice(df.orig, -(1:2))

df.orig <- df.orig %>%
  filter(!if_all(everything(), ~ is.na(.) | trimws(as.character(.)) == "")) %>%
  distinct() %>%
  mutate(
    fikka_id = as.character(fikka_id),
    id = as.character(id),
    title2 = paste(title, "|", title_remainder),
    physical_dimensions = na_if(trimws(physical_dimensions), ""),
    asteri_id = clean_id(asteri_id),
    asteri_id = str_trim(asteri_id),
    asteri_id = na_if(asteri_id, ""),
    asteri_id = str_remove(asteri_id, "^\\(FI-ASTERI-N\\)\\s*"),
    asteri_id = str_extract(asteri_id, "\\d{9}")
  )


df.orig_19 <- df.orig[df.orig$id %in% ids_19,]
# Store the harmonized dataset as Feather
arrow::write_feather(
  df.orig_19,
  paste0(output.folder, "priority_fields19.feather")
)
