# ------------------------------------------------------------
# init.R  —  setup + raw data, used by run_all.R and every qmd
#
# First run (or refresh_data <- TRUE): loads data from the scripts
# below and saves everything they created to cache/init_data.RData.
# Later runs (e.g. each qmd while rendering): load that cache instead,
# which takes seconds instead of re-downloading and re-processing.
#
# run_all.R sets refresh_data <- TRUE, so a full run always refreshes.
# To refresh by hand: delete cache/init_data.RData.
#
# Author scripts are NOT run here anymore: run_all.R runs authors.R.
# ------------------------------------------------------------

suppressPackageStartupMessages({
  library(devtools); library(dplyr); library(tidyr); library(tm)
  library(stringr); library(knitr); library(R.utils); library(ggplot2)
  library(Cairo); library(purrr); library(stringi); library(parallel)
  library(qdapRegex); library(readxl); library(arrow); library(textutils)
  library(data.table); library(brms); library(finto); library(rnaturalearth)
  library(sf); library(countrycode); library(scales); library(viridis)
  # install_github("fennicahub/fennica") or devtools::load_all() when editing it
  library(fennica)
})

source("funcs.R")

output.folder <- "output.tables/"
dir.create(output.folder, showWarnings = FALSE)

ntop <- 20
book_author <- "Turku Data Science Group"
knit_bookdown <- TRUE
theme_set(theme_bw(20))

# ---- data ----------------------------------------------------

if (!exists("refresh_data")) refresh_data <- FALSE
cache_file <- "cache/init_data.RData"

if (!refresh_data && file.exists(cache_file)) {
  
  load(cache_file, envir = globalenv())
  message("init.R: data loaded from cache (saved ", format(file.mtime(cache_file)), ")")
  
} else {
  
  objs_before <- ls(globalenv(), all.names = TRUE)
  
  source("priority_fields.R")        # df.orig
  source("priority_fields_kanto.R")  # df.kanto
  source("leader.R")                 # type_of_record, bibliographic_level
  source("008_field.R")              # 008 fields, publication_time
  source("holdings_add.R")           # signum
  source("ids_19.R")                 # ids_19
  
  df.orig$id <- as.character(df.orig$id)
  
  # cache everything these scripts created, so qmds get exactly the same objects
  new_objs <- setdiff(ls(globalenv(), all.names = TRUE), c(objs_before, "objs_before"))
  dir.create("cache", showWarnings = FALSE)
  save(list = new_objs, file = cache_file, envir = globalenv())
  message("init.R: data loaded and cached (", length(new_objs), " objects)")
}

