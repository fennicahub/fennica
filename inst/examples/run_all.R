# ------------------------------------------------------------
# run_all.R  —  full Fennica workflow in one run
#
#   nohup Rscript run_all.R > render.log 2>&1 &
#
# 1-2. init.R: setup + raw data (df.orig, df.kanto), refreshes the
#      cache that the qmds load

# 3. build df.harmonized field by field
# 4. authors.R: author database + author fields (gender, profession, ...)
#    joined to df.harmonized by record id
# 5. save harmonized_fennica (.parquet, .feather, .Rds) + 19th c. subset
# 6. optional: upload to Allas, render Quarto
#
# Replaces harmonized_fennica.R. After it finishes, render the qmds:
# each one calls source("init.R"), which now loads the cache in seconds.
# ------------------------------------------------------------

# ---- options -------------------------------------------------

refresh_kanto   <- FALSE   # TRUE = download Kanto again (slow); read by authors.R
upload_to_allas <- TRUE    # skipped automatically if Allas keys are not in ~/.Renviron
render_qmd      <- FALSE   # TRUE = run render_quarto.R at the end

# Step 3 (all field scripts) is slow. Its result is saved to
# cache/df_harmonized_fields.rds. With reuse_fields <- TRUE a rerun
# loads that file and starts from step 4 (authors).
# Set FALSE for a full fresh run, e.g. after changing a field script
# or when the raw data has been updated.
reuse_fields    <- TRUE
fields_cache    <- "cache/df_harmonized_fields.rds"

# ---- 1-2. setup + load data ----------------------------------

t_start <- Sys.time()

use_fields_cache <- reuse_fields && file.exists(fields_cache)

# full run: reload raw data and refresh the qmd cache;
# rerun from step 4: load the raw data from the cache (fast)
refresh_data <- !use_fields_cache
source("init.R")

run <- function(file) {
  message(sprintf("[%s] >> %s", format(Sys.time(), "%H:%M:%S"), file))
  t0 <- Sys.time()
  source(file)
  message(sprintf("   %s done in %.0f s", file,
                  as.numeric(difftime(Sys.time(), t0, units = "secs"))))
}

# Problems found while building df.harmonized are collected here and
# printed at the end, instead of stopping a long run halfway.
build_problems <- character(0)
note_problem <- function(...) {
  msg <- paste0(...)
  build_problems <<- c(build_problems, msg)
  message("   PROBLEM: ", msg)
}

# Add columns from a field script's output to df.harmonized.
# cols = c(new_name = "column_in_src"). Rows are matched by record id,
# so row order or extra rows in src cannot shift values to wrong records.
# A missing source column is reported (the old script silently got NULL
# and dropped such columns, e.g. language and signum).
add_fields <- function(src, cols, what) {
  src <- as.data.frame(src, stringsAsFactors = FALSE)
  missing <- setdiff(unname(cols), names(src))
  if (length(missing)) {
    note_problem(what, ": column(s) not found: ", paste(missing, collapse = ", "),
                 " (available: ", paste(names(src), collapse = ", "), ")")
    cols <- cols[!cols %in% missing]
  }
  if (!length(cols)) return(invisible(FALSE))
  
  if ("id" %in% names(src)) {
    idx <- match(df.harmonized$id, as.character(src$id))
    n_miss <- sum(is.na(idx))
    if (n_miss) note_problem(what, ": ", n_miss, " records not found by id")
  } else if (nrow(src) == nrow(df.harmonized)) {
    idx <- seq_len(nrow(src))
  } else {
    note_problem(what, ": no id column and ", nrow(src), " rows (expected ",
                 nrow(df.harmonized), "); columns skipped")
    return(invisible(FALSE))
  }
  
  for (nm in names(cols)) df.harmonized[[nm]] <<- src[[cols[[nm]]]][idx]
  invisible(TRUE)
}

# Join all columns of a table by id, keeping df.harmonized rows and order
join_by_id <- function(dh, y, what) {
  y <- as.data.frame(y, stringsAsFactors = FALSE)
  y$id <- as.character(y$id)
  if (anyDuplicated(y$id)) {
    note_problem(what, ": ", sum(duplicated(y$id)), " duplicated ids, first row kept")
    y <- y[!duplicated(y$id), , drop = FALSE]
  }
  found <- mean(dh$id %in% y$id)
  message(sprintf("   %s: %.1f%% of records matched by id", what, 100 * found))
  if (found == 0) note_problem(what, ": no record ids matched")
  clash <- setdiff(intersect(names(y), names(dh)), "id")
  if (length(clash)) message("   ", what, ": skipping existing columns ",
                             paste(clash, collapse = ", "))
  left_join(dh, y[, c("id", setdiff(names(y), names(dh))), drop = FALSE], by = "id")
}

# ---- 3. build df.harmonized ----------------------------------

if (use_fields_cache) {
  
  df.harmonized <- readRDS(fields_cache)
  message(sprintf("Step 3 skipped: df.harmonized loaded from %s (saved %s)",
                  fields_cache, format(file.mtime(fields_cache))))
  
} else {
  
  df.harmonized <- data.frame(
    id                 = as.character(df.orig$id),
    id2                = df.orig$other_system_id,
    data_element       = df.orig$data_element_008,
    genre_008          = df.orig$converted_008_33,
    record_type        = df.orig$type_of_record,
    biblio_level       = df.orig$bibliographic_level,
    publication_status = df.orig$publication_status,
    stringsAsFactors   = FALSE
  )
  
  run("author_name.R")
  add_fields(df.tmp, c(author_name_100 = "author_name",
                       first_100       = "first",
                       last_100        = "last"),            # was author_name
             "author_name.R")
  
  run("author_name_700.R")
  df.harmonized <- join_by_id(df.harmonized, df700_harm, "author_name_700.R")
  
  run("author_date.R")
  add_fields(df.tmp, c(author_birth = "author_birth",
                       author_death = "author_death",
                       author_age   = "author_age"), "author_date.R")
  
  run("title.R")
  add_fields(df.tmp, c(title        = "title",
                       title_length = "title_length",
                       title_word   = "title_word_count"), "title.R")
  
  run("title_remainder.R")
  add_fields(df.tmp, c(title_remainder        = "title_remainder",
                       title_remainder_length = "title_remainder_length",
                       title_remainder_word   = "title_remainder_word_count"),
             "title_remainder.R")
  
  run("title2.R")
  add_fields(df.tmp, c(title2        = "title2",
                       title2_length = "title2_length",
                       title2_word   = "title2_word_count"), "title2.R")
  
  # The language scripts rename full_language_name to `language`, so the old
  # df.tmp$full_language_name was NULL and these columns were silently missing.
  # Original values: each from its own MARC field (the old script used
  # language_original for all four).
  run("language_full.R")       # also creates df.orig$language_full (041, else 008)
  add_fields(df.tmp, c(language_full         = "language",
                       language_full_primary = "language_primary",
                       language_full_multi   = "multiple"), "language_full.R")
  df.harmonized$lang_full_orig <- df.orig$language_full
  
  run("language_041a.R")
  add_fields(df.tmp, c(language_041         = "language",
                       language_041_primary = "language_primary",
                       language_041_multi   = "multiple"), "language_041a.R")
  df.harmonized$lang_041_orig <- df.orig$language_041
  
  run("language_008.R")
  add_fields(df.tmp, c(language_008         = "language",
                       language_008_primary = "language_primary",
                       language_008_multi   = "multiple"), "language_008.R")
  df.harmonized$lang_008_orig <- df.orig$language_008   # from 008_field.R
  
  run("language_original.R")
  add_fields(df.tmp, c(language_original         = "language",
                       language_original_primary = "language_primary",
                       language_original_multi   = "multiple"), "language_original.R")
  df.harmonized$lang_original_orig <- df.orig$language_original
  
  run("publication_time.R")
  add_fields(df_pubtime, c(publication_year_from = "publication_year_from",
                           publication_year_till = "publication_year_till",
                           publication_year      = "publication_year",
                           publication_decade    = "publication_decade"),
             "publication_time.R")
  
  run("publication_place.R")
  add_fields(df.tmp, c(publication_place   = "publication_place",
                       publication_country = "publication_country"),
             "publication_place.R")
  
  run("publisher.R")
  add_fields(df.tmp, c(publisher = "publisher"), "publisher.R")
  
  # signum.R names its columns signum_original / signum_harmonized
  # (the old x_original / x_harmonized gave NULL, so these were missing too)
  run("signum.R")
  add_fields(df.tmp, c(signum_original   = "signum_original",
                       signum_harmonized = "signum_harmonized"), "signum.R")
  
  run("genre_655.R")
  add_fields(df.tmp, c(genre_655 = "harmonized"), "genre_655.R")
  
  run("udk.R")
  df.harmonized$udk_orig <- df.orig$UDC
  add_fields(df.tmp, c(udk_harm    = "cleaned",
                       udk_aux     = "udk_aux",
                       udk         = "converted",
                       udk_primary = "primary",
                       udk_multi   = "multi_udk"), "udk.R")
  
  # All columns of these two tables, joined by id
  run("physical_dimensions.R")
  df.harmonized <- join_by_id(df.harmonized, df.tmp, "physical_dimensions.R")
  
  run("physical_extent.R")
  df.harmonized <- join_by_id(df.harmonized, df.tmp, "physical_extent.R")
  
  n0 <- nrow(df.harmonized)
  df.harmonized <- distinct(df.harmonized)
  if (nrow(df.harmonized) < n0) {
    message(sprintf("   removed %d fully duplicated rows", n0 - nrow(df.harmonized)))
  }
  
  dir.create(dirname(fields_cache), showWarnings = FALSE)
  saveRDS(df.harmonized, fields_cache)
  message("   step 3 result saved to ", fields_cache)
  
}  # end of step 3

# ---- 4. authors: database + gender/profession by record ------

# kanto_harmonized.R needs authors_df (all Asteri IDs in Fennica),
# which comes from 700_authors.R (df_700) + author_by_id.R
if (!exists("kanto_harmonized")) {
  run("700_authors.R")
  run("author_by_id.R")
  build_kantofull <- FALSE        # kantofull is not needed here and is slow
  run("kanto_harmonized.R")
}
run("authors.R")
# adds e.g. author_gender_100, author_profession_100, author_genders_all,
# author_professions_all, n_female_authors, author_key_100, ...

# ---- 5. save -------------------------------------------------

df.processed   <- df.harmonized
df.processed19 <- df.processed %>% filter(id %in% as.character(ids_19))

out <- function(name) paste0(output.folder, name)

saveRDS(df.processed, out("harmonized_fennica.Rds"))
write_parquet(df.processed,   out("harmonized_fennica.parquet"),   compression = "zstd")
write_parquet(df.processed19, out("harmonized_fennica19.parquet"), compression = "zstd")
# feather kept so existing qmds that read it keep working
write_feather(df.processed,   out("harmonized_fennica.feather"))
write_feather(df.processed19, out("harmonized_fennica19.feather"))

message(sprintf("Saved harmonized_fennica: %d records, %d columns",
                nrow(df.processed), ncol(df.processed)))

# ---- 6. upload / render --------------------------------------

if (upload_to_allas) {   # after saving, so new files are uploaded
  if (nzchar(Sys.getenv("AWS_ACCESS_KEY_ID"))) {
    run("allas.R")
  } else {
    message("Allas upload skipped: no keys in ~/.Renviron. ",
            "Upload later with source(\"allas.R\").")
  }
}
if (render_qmd)      run("render_quarto.R")

if (length(build_problems)) {
  message("\nPROBLEMS while building df.harmonized (check these):")
  message(paste("  -", build_problems, collapse = "\n"))
} else {
  message("\nNo problems found while building df.harmonized.")
}

message(sprintf("run_all.R: DONE in %.1f min",
                as.numeric(difftime(Sys.time(), t_start, units = "mins"))))