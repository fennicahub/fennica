# ============================================================
# validation.R
# Manual validation of polish functions.
# Takes a NEW random sample of records from one field of df.orig every
# time, runs the polish function on those records only, and writes a
# plain-text review table that opens in the RStudio editor.
#
# Usage:
#   1. Load df.orig and your polish functions as usual.
#   2. source("validation.R")   (defines the helper functions)
#   3. Copy the "FIELD BLOCK" at the bottom for each field/function.
#   4. In the opened .txt file, type yes / no in the 'ok' column
#      (and a note in 'comment' if needed), then save (Ctrl+S).
#   5. Run score_validation() to get the error rate.
# ============================================================

library(dplyr)
library(readr)

# ------------------------------------------------------------
# Text table writer / reader
#   Columns are separated by " | ". Any '|' inside a value is shown
#   as '¦' so the columns can't break. NA in a result column is
#   written as NA; ok and comment start empty.
# ------------------------------------------------------------
write_review_txt <- function(smp, file, title = "") {
  cols <- c("ok", setdiff(names(smp), c("ok", "comment")), "comment")
  m <- as.data.frame(smp[cols], stringsAsFactors = FALSE)
  m[] <- lapply(m, function(v) {
    v <- as.character(v)
    v[is.na(v)] <- "NA"
    gsub("|", "¦", v, fixed = TRUE)
  })
  m$ok <- ""
  m$comment <- ""
  
  pad <- function(v, w) paste0(v, strrep(" ", pmax(0, w - nchar(v, type = "width"))))
  widths <- vapply(names(m), function(n)
    max(nchar(c(n, m[[n]]), type = "width")), numeric(1))
  widths["ok"] <- max(widths["ok"], 3)
  
  header <- paste(mapply(pad, names(m), widths), collapse = " | ")
  sep    <- paste(vapply(widths, function(w) strrep("-", w), ""), collapse = "-|-")
  rows   <- do.call(paste, c(Map(pad, m, widths), sep = " | "))
  
  out <- c(
    paste0("# ", title),
    "# Type yes / no in the 'ok' column, optional note in 'comment', then save (Ctrl+S).",
    "# Alignment does not matter - only the ' | ' separators do.",
    "#",
    header, sep, trimws(rows, which = "right")
  )
  con <- file(file, open = "w", encoding = "UTF-8")
  writeLines(out, con)
  close(con)
}

read_review_txt <- function(file) {
  lines <- readLines(file, encoding = "UTF-8", warn = FALSE)
  lines <- lines[!grepl("^\\s*#", lines) & nzchar(trimws(lines))]
  lines <- lines[!grepl("^[-| ]+$", lines)]          # drop separator line
  
  split_line <- function(l, k) {
    p <- trimws(strsplit(l, "|", fixed = TRUE)[[1]])
    if (length(p) < k) p <- c(p, rep("", k - length(p)))      # empty comment
    if (length(p) > k) p <- c(p[1:(k - 1)],                   # '|' typed in comment
                              paste(p[k:length(p)], collapse = "|"))
    p
  }
  
  hdr  <- trimws(strsplit(lines[1], "|", fixed = TRUE)[[1]])
  body <- lapply(lines[-1], split_line, k = length(hdr))
  df   <- as.data.frame(do.call(rbind, body), stringsAsFactors = FALSE)
  names(df) <- hdr
  df[] <- lapply(df, function(v) { v[v %in% c("", "NA")] <- NA; v })
  as_tibble(df)
}

# ------------------------------------------------------------
# Helper 1: draw random sample, polish only the sample, write review file
# ------------------------------------------------------------
run_validation <- function(df,
                           field,
                           polish_fun,
                           n             = 100,
                           id_col        = "id",
                           extra_cols    = NULL,          # e.g. "other_system_id"
                           out_dir       = "validation",
                           skip_reviewed = TRUE,          # never show the same id twice
                           ...) {                         # passed to polish_fun, e.g. check = TRUE
  
  fun_name <- deparse(substitute(polish_fun))
  dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
  
  # --- raw input (empty strings -> NA, as in the main pipeline)
  raw <- as.character(df[[field]])
  raw[!is.na(raw) & trimws(raw) == ""] <- NA
  
  # --- candidates: non-empty input only
  cand <- tibble(row = seq_along(raw), id = df[[id_col]]) %>%
    bind_cols(if (!is.null(extra_cols)) as_tibble(df[extra_cols]) else NULL) %>%
    mutate(raw_input = raw) %>%
    filter(!is.na(raw_input))
  
  # --- drop ids that were already sampled in earlier review rounds
  prefix <- paste0(field, "_", fun_name, "_")
  if (skip_reviewed) {
    old_files <- list.files(out_dir, pattern = paste0("^", prefix, ".*\\.txt$"),
                            full.names = TRUE)
    if (length(old_files) > 0) {
      old_ids <- unlist(lapply(old_files, function(f) read_review_txt(f)$id))
      cand <- filter(cand, !as.character(id) %in% old_ids)
      message("Skipping ", length(unique(old_ids)),
              " ids already reviewed in ", length(old_files), " earlier file(s).")
    }
  }
  if (nrow(cand) == 0) stop("No unreviewed records left for this field.")
  
  # --- new random seed every run (saved in the file name, so a sample
  #     can be recreated later with set.seed(<seed>))
  seed <- as.integer((as.numeric(Sys.time()) * 1000) %% .Machine$integer.max)
  set.seed(seed)
  
  # --- 1) pick the random records FIRST
  smp <- cand %>%
    slice_sample(n = min(n, nrow(cand))) %>%
    arrange(row)
  
  # --- 2) run the polish function ONLY on the sampled values
  message("Running ", fun_name, "() on ", nrow(smp), " sampled records of '", field, "' ...")
  res <- polish_fun(smp$raw_input, ...)
  
  # works whether the function returns a vector or a data frame
  if (is.atomic(res)) {
    res <- data.frame(cleaned = res, stringsAsFactors = FALSE)
  } else {
    res <- as.data.frame(res, stringsAsFactors = FALSE)
  }
  if (nrow(res) != nrow(smp)) {
    stop(fun_name, "() returned ", nrow(res), " rows but got ",
         nrow(smp), " input values - cannot align results.")
  }
  
  # --- side-by-side: ok | id | extra ids | raw input | cleaned columns | comment
  smp <- bind_cols(smp, as_tibble(res, .name_repair = "unique")) %>%
    select(-row) %>%
    mutate(ok = NA_character_, comment = NA_character_)
  
  # --- write plain-text review file and open it in the RStudio editor
  file <- file.path(out_dir, paste0(prefix,
                                    format(Sys.time(), "%Y%m%d_%H%M%S"),
                                    "_seed", seed, ".txt"))
  write_review_txt(smp, file,
                   title = paste0(field, " / ", fun_name, "()  seed ", seed))
  
  message("Sampled and polished ", nrow(smp), " of ", nrow(cand), " candidate records.")
  message("Review file: ", file)
  if (interactive()) file.edit(file)
  
  invisible(smp)
}

# ------------------------------------------------------------
# Helper 2: summarise the reviewed files for one field/function
#   (after you have filled the 'ok' column with yes / no and saved)
# ------------------------------------------------------------
score_validation <- function(field, fun_name, out_dir = "validation") {
  files <- list.files(out_dir,
                      pattern = paste0("^", field, "_", fun_name, "_.*\\.txt$"),
                      full.names = TRUE)
  if (length(files) == 0) stop("No review files found.")
  
  all <- bind_rows(lapply(files, function(f)
    read_review_txt(f) %>% mutate(file = basename(f))))
  all$ok <- tolower(trimws(all$ok))
  
  done <- filter(all, ok %in% c("yes", "no"))
  errs <- sum(done$ok == "no")
  
  if (nrow(done) > 0) {
    ci <- binom.test(errs, nrow(done))$conf.int
    message(sprintf("%s / %s: %d reviewed, %d errors (%.1f %%, 95%% CI %.1f-%.1f %%)",
                    field, fun_name, nrow(done), errs,
                    100 * errs / nrow(done), 100 * ci[1], 100 * ci[2]))
  }
  message(sum(!all$ok %in% c("yes", "no")), " rows still unreviewed.")
  
  # return the failed rows -> good material for new unit tests
  invisible(filter(done, ok == "no"))
}


# ============================================================
# FIELD BLOCKS - copy one block per field / polish function
# ============================================================
# 
# # ---------------- author_date : polish_author_years ----------------
# field <- "author_date"
# 
# smp <- run_validation(
#   df         = df.orig,
#   field      = field,
#   polish_fun = polish_author_years,
#   n          = 100,
#   extra_cols = "other_system_id",
#   check      = TRUE
# )
# 
# errors <- score_validation(field, "polish_author_years")
# 
# 
# #---------------- author_name / polish_author ----------------
# field <- "author_name"
# polish_fun = "polish_author"
# 
# smp <- run_validation(
# df         = df.orig,
# field      = field,
# polish_fun = polish_author,
# n          = 100
# # , any extra arguments for the polish function
# )
# 
# errors <- score_validation(field, polish_fun)


# #---------------- language_041 / polish_languages ----------------
# field <- "language_041"
# polish_fun = "polish_languages"
# 
# smp <- run_validation(
# df         = df.orig,
# field      = field,
# polish_fun = polish_languages,
# n          = 100
# # , any extra arguments for the polish function
# )
# 
# errors <- score_validation(field, polish_fun)

# #---------------- "physical_dimensions" / polish_dimensions ----------------
# field <- "physical_dimensions"
# polish_fun = "polish_dimensions"
# 
# smp <- run_validation(
# df         = df.orig,
# field      = field,
# polish_fun = "polish_dimensions",
# n          = 100
# # , any extra arguments for the polish function
# )
# 
# errors <- score_validation(field, polish_fun)



