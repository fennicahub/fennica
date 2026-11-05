# ------------------------------------------------------------
# run_all.R  —  full Fennica workflow in one run
#
#   nohup Rscript run_all.R > render.log 2>&1 &
#
# 1. setup (libraries, funcs, output folder)
# 2. load raw data (df.orig, Kanto)
# 3. build df.harmonized field by field
# 4. authors.R: author database + author fields (gender, profession, ...)
#    joined to df.harmonized by record id
# 5. save harmonized_fennica (.parquet, .feather, .Rds) + 19th c. subset
# 6. optional: upload to Allas, render Quarto
#
# Replaces harmonized_fennica.R and the data part of init.R.
# ------------------------------------------------------------

# ---- options -------------------------------------------------

refresh_kanto   <- FALSE   # TRUE = download Kanto again (slow); read by authors.R
upload_to_allas <- FALSE
render_qmd      <- FALSE   # TRUE = run render_quarto.R at the end

# ---- 1. setup ------------------------------------------------

suppressPackageStartupMessages({
  library(devtools); library(dplyr); library(tidyr); library(tm)
  library(stringr); library(knitr); library(R.utils); library(ggplot2)
  library(Cairo); library(purrr); library(stringi); library(parallel)
  library(qdapRegex); library(readxl); library(arrow); library(textutils)
  library(data.table); library(brms); library(finto); library(rnaturalearth)
  library(sf); library(countrycode); library(scales); library(viridis)
  library(fennica)
})

source("funcs.R")

output.folder <- "output.tables/"
dir.create(output.folder, showWarnings = FALSE)

ntop <- 20
book_author <- "Turku Data Science Group"
knit_bookdown <- TRUE
theme_set(theme_bw(20))

t_start <- Sys.time()

run <- function(file) {
  message(sprintf("[%s] >> %s", format(Sys.time(), "%H:%M:%S"), file))
  t0 <- Sys.time()
  source(file)
  message(sprintf("   %s done in %.0f s", file,
                  as.numeric(difftime(Sys.time(), t0, units = "secs"))))
}

# Positional assignment is only safe if the field script returned one row
# per df.harmonized row, in the same order. Stop instead of misaligning.
check_aligned <- function(x, what) {
  n <- if (is.data.frame(x)) nrow(x) else length(x)
  if (n != nrow(df.harmonized)) {
    stop(sprintf("%s: %d rows, df.harmonized has %d", what, n, nrow(df.harmonized)),
         call. = FALSE)
  }
  if (is.data.frame(x) && "id" %in% names(x) &&
      !identical(as.character(x$id), df.harmonized$id)) {
    stop(sprintf("%s: id order differs from df.harmonized", what), call. = FALSE)
  }
  invisible(TRUE)
}

# Join by id without reordering or duplicating df.harmonized rows
join_by_id <- function(dh, y, what) {
  y <- as.data.frame(y) %>% mutate(id = as.character(id))
  if (anyDuplicated(y$id)) stop(sprintf("%s: duplicated ids", what), call. = FALSE)
  clash <- setdiff(intersect(names(y), names(dh)), "id")
  if (length(clash)) message("   ", what, ": skipping existing columns ",
                             paste(clash, collapse = ", "))
  left_join(dh, select(y, id, !any_of(names(dh))), by = "id")
}

# ---- 2. load data --------------------------------------------

run("priority_fields.R")        # df.orig
run("priority_fields_kanto.R")  # df.kanto
run("leader.R")                 # type_of_record, bibliographic_level
run("008_field.R")              # 008 fields, publication_time
run("holdings_add.R")           # signum
run("ids_19.R")                 # ids_19

df.orig$id <- as.character(df.orig$id)

# ---- 3. build df.harmonized ----------------------------------

df.harmonized <- data.frame(
  id                 = df.orig$id,
  id2                = df.orig$other_system_id,
  data_element       = df.orig$data_element_008,
  genre_008          = df.orig$converted_008_33,
  record_type        = df.orig$type_of_record,
  biblio_level       = df.orig$bibliographic_level,
  publication_status = df.orig$publication_status,
  stringsAsFactors   = FALSE
)

run("author_name.R")
check_aligned(df, "author_name.R")
df.harmonized$author_name_100 <- df$author_name
df.harmonized$first_100       <- df$first
df.harmonized$last_100        <- df$last          # was df$author_name

run("author_name_700.R")
df.harmonized <- join_by_id(df.harmonized, df700_harm, "author_name_700.R")

run("author_date.R")
check_aligned(df.tmp, "author_date.R")
df.harmonized$author_birth <- df.tmp$author_birth
df.harmonized$author_death <- df.tmp$author_death
df.harmonized$author_age   <- df.tmp$author_age

run("title.R")
check_aligned(df.tmp, "title.R")
df.harmonized$title        <- df.tmp$title
df.harmonized$title_length <- df.tmp$title_length
df.harmonized$title_word   <- df.tmp$title_word_count

run("title_remainder.R")
check_aligned(df.tmp, "title_remainder.R")
df.harmonized$title_remainder        <- df.tmp$title_remainder
df.harmonized$title_remainder_length <- df.tmp$title_remainder_length
df.harmonized$title_remainder_word   <- df.tmp$title_remainder_word_count

run("title2.R")
check_aligned(df.tmp, "title2.R")
df.harmonized$title2        <- df.tmp$title2
df.harmonized$title2_length <- df.tmp$title2_length
df.harmonized$title2_word   <- df.tmp$title2_word_count

# Original (raw) language values. The old script used
# df.orig$language_original for all four; now each gets its own source.
lang_008_raw <- substr(df.orig$field_008, 36, 38)   # 008/35-37

run("language_full.R")
check_aligned(df.tmp, "language_full.R")
df.harmonized$language_full         <- df.tmp$full_language_name
df.harmonized$language_full_primary <- df.tmp$language_primary
df.harmonized$language_full_multi   <- df.tmp$multiple
df.harmonized$lang_full_orig        <- coalesce(na_if(df.orig$language_041, ""), lang_008_raw)

run("language_041a.R")
check_aligned(df.tmp, "language_041a.R")
df.harmonized$language_041         <- df.tmp$full_language_name
df.harmonized$language_041_primary <- df.tmp$language_primary
df.harmonized$language_041_multi   <- df.tmp$multiple
df.harmonized$lang_041_orig        <- df.orig$language_041

run("language_008.R")
check_aligned(df.tmp, "language_008.R")
df.harmonized$language_008         <- df.tmp$full_language_name
df.harmonized$language_008_primary <- df.tmp$language_primary
df.harmonized$language_008_multi   <- df.tmp$multiple
df.harmonized$lang_008_orig        <- lang_008_raw

run("language_original.R")
check_aligned(df.tmp, "language_original.R")
df.harmonized$language_original         <- df.tmp$full_language_name
df.harmonized$language_original_primary <- df.tmp$language_primary
df.harmonized$language_original_multi   <- df.tmp$multiple
df.harmonized$lang_original_orig        <- df.orig$language_original

run("publication_time.R")
check_aligned(df_pubtime, "publication_time.R")
df.harmonized$publication_year_from <- df_pubtime$publication_year_from
df.harmonized$publication_year_till <- df_pubtime$publication_year_till
df.harmonized$publication_year      <- df_pubtime$publication_year
df.harmonized$publication_decade    <- df_pubtime$publication_decade

run("publication_place.R")
check_aligned(df.tmp, "publication_place.R")
df.harmonized$publication_place   <- df.tmp$publication_place
df.harmonized$publication_country <- df.tmp$publication_country

run("publisher.R")
check_aligned(df.tmp, "publisher.R")
df.harmonized$publisher <- df.tmp$publisher

run("signum.R")
check_aligned(df.tmp, "signum.R")
df.harmonized$signum_original   <- df.tmp$x_original
df.harmonized$signum_harmonized <- df.tmp$x_harmonized

run("genre_655.R")
check_aligned(df.tmp, "genre_655.R")
df.harmonized$genre_655 <- df.tmp$harmonized

run("udk.R")
check_aligned(df.tmp, "udk.R")
df.harmonized$udk_orig    <- df.orig$UDC
df.harmonized$udk_harm    <- df.tmp$cleaned
df.harmonized$udk_aux     <- df.tmp$udk_aux
df.harmonized$udk         <- df.tmp$converted
df.harmonized$udk_primary <- df.tmp$primary
df.harmonized$udk_multi   <- df.tmp$multi_udk

# Joined by id (left join keeps all records and their order;
# the old merge() dropped unmatched records and re-sorted rows,
# which misaligned the udk columns assigned after it)
run("physical_dimensions.R")
df.harmonized <- join_by_id(df.harmonized, df.tmp, "physical_dimensions.R")

run("physical_extent.R")
df.harmonized <- join_by_id(df.harmonized, df.tmp, "physical_extent.R")

n0 <- nrow(df.harmonized)
df.harmonized <- distinct(df.harmonized)
if (nrow(df.harmonized) < n0) {
  message(sprintf("   removed %d fully duplicated rows", n0 - nrow(df.harmonized)))
}

# ---- 4. authors: database + gender/profession by record ------

if (!exists("kanto_harmonized")) run("kanto_harmonized.R")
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

if (upload_to_allas) run("allas.R")   # after saving, so new files are uploaded
if (render_qmd)      run("render_quarto.R")

message(sprintf("run_all.R: DONE in %.1f min",
                as.numeric(difftime(Sys.time(), t_start, units = "mins"))))
