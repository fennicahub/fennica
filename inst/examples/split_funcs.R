# ------------------------------------------------------------
# split_funcs.R  —  split funcs.R into one file per function in R/
#
# Run from the repo root or from the R/ folder:
#   source("../inst/examples/split_funcs.R")     # if you are in R/
#   source("inst/examples/split_funcs.R")        # if you are in the repo root
#
# By default it only prints what it would do (dry run). To write files:
#   dry_run <- FALSE
#   source("../inst/examples/split_funcs.R")
#
# What it does:
#   - writes R/<function_name>.R for every top-level function in funcs.R
#     (roxygen comments above a function go with it)
#   - if funcs.R defines a function twice, keeps the LAST one (same as
#     source()); older versions go to old_duplicates/ for reference
#   - adds #' @export where missing, so everything stays available after
#     library(fennica), like it was with source("funcs.R")
#   - removes old files in R/ whose functions all moved to new files,
#     so no function is defined twice in the package
#   - writes R/imports_funcs.R with the stringr imports the code needs
# ------------------------------------------------------------

if (!exists("dry_run")) dry_run <- TRUE

# ---- find the repo root ----------------------------------------

root <- if (file.exists("DESCRIPTION")) "." else if (file.exists("../DESCRIPTION")) ".." else
  stop("Run this from the fennica repo root or its R/ folder")

funcs_file <- file.path(root, "inst/examples/funcs.R")
r_dir      <- file.path(root, "R")
dup_dir    <- file.path(root, "old_duplicates")
stopifnot(file.exists(funcs_file), dir.exists(r_dir))

# ---- helpers ---------------------------------------------------

# top-level functions in a file: list(name, start, end) using R's own parser
find_functions <- function(lines) {
  exprs <- parse(text = lines, keep.source = TRUE)
  refs  <- attr(exprs, "srcref")
  out <- list()
  for (i in seq_along(exprs)) {
    e <- exprs[[i]]
    is_fun <- is.call(e) &&
      as.character(e[[1]]) %in% c("<-", "=", "<<-") &&
      length(e) == 3 &&
      (is.name(e[[2]]) || is.character(e[[2]])) &&
      is.call(e[[3]]) && identical(e[[3]][[1]], as.name("function"))
    out[[i]] <- list(
      name  = if (is_fun) as.character(e[[2]]) else NA_character_,
      start = refs[[i]][1],
      end   = refs[[i]][3]
    )
  }
  out
}

functions_in_file <- function(path) {
  l <- readLines(path, encoding = "UTF-8", warn = FALSE)
  res <- tryCatch(find_functions(l), error = function(e) NULL)
  if (is.null(res)) return(NA)                 # file does not parse
  n <- vapply(res, `[[`, "", "name")
  n[!is.na(n)]
}

write_utf8 <- function(text, path) {
  con <- file(path, open = "w", encoding = "UTF-8")
  on.exit(close(con))
  writeLines(text, con)
}

# ---- 1. parse funcs.R -----------------------------------------

lines <- readLines(funcs_file, encoding = "UTF-8", warn = FALSE)
items <- find_functions(lines)

# attach comment lines directly above each expression (roxygen etc.)
prev_end <- 0
chunks <- list()
for (it in items) {
  k <- it$start
  while (k - 1 > prev_end && grepl("^\\s*#", lines[k - 1])) k <- k - 1
  chunks[[length(chunks) + 1]] <- c(it, doc_start = k)
  prev_end <- it$end
}

fun_chunks <- Filter(function(x) !is.na(x$name), chunks)
other      <- Filter(function(x)  is.na(x$name), chunks)

all_names <- vapply(fun_chunks, `[[`, "", "name")
new_names <- unique(all_names)

message(sprintf("funcs.R: %d function definitions, %d unique functions",
                length(all_names), length(new_names)))
if (length(other)) {
  message("Top-level code that is NOT a function (not copied, check by hand):")
  for (x in other) message(sprintf("  line %d: %s", x$start, substr(lines[x$start], 1, 80)))
}

dups <- names(which(table(all_names) > 1))
if (length(dups)) {
  message("Defined more than once in funcs.R (last one kept): ",
          paste(dups, collapse = ", "))
}

# ---- 2. build the text of each new file ------------------------

add_export <- function(code, name) {
  if (any(grepl("@export", code, fixed = TRUE))) return(code)
  head_line <- grep(paste0("^", gsub(".", "\\.", name, fixed = TRUE), "\\s*(<-|=)"), code)[1]
  rox <- grep("^#'", code[seq_len(head_line - 1)])
  if (length(rox)) {
    append(code, "#' @export", after = max(rox))
  } else {
    title <- tools::toTitleCase(gsub("[._]", " ", name))
    c(paste("#'", title),
      "#'",
      "#' Moved from funcs.R. Documentation to be added.",
      "#' @keywords internal",
      "#' @export",
      code)
  }
}

new_files <- list()
for (nm in new_names) {
  idx  <- which(all_names == nm)
  last <- fun_chunks[[max(idx)]]
  code <- lines[last$doc_start:last$end]
  new_files[[nm]] <- add_export(code, nm)
}

# ---- 3. check existing package files ---------------------------

existing <- list.files(r_dir, pattern = "\\.[Rr]$", full.names = TRUE)
existing_base <- sub("\\.[Rr]$", "", basename(existing))

to_delete <- character(0)
problems  <- character(0)

for (i in seq_along(existing)) {
  f   <- existing[i]
  fns <- functions_in_file(f)
  if (identical(fns, NA)) {
    if (existing_base[i] %in% new_names)
      problems <- c(problems, sprintf("%s does not parse; it will be replaced", basename(f)))
    next
  }
  moved  <- intersect(fns, new_names)
  staying <- setdiff(fns, new_names)
  
  if (existing_base[i] %in% new_names) {
    # this file gets overwritten: anything else in it would be lost
    if (length(staying))
      problems <- c(problems, sprintf(
        "%s will be overwritten but also defines: %s (would be lost)",
        basename(f), paste(staying, collapse = ", ")))
  } else if (length(moved)) {
    if (length(staying)) {
      problems <- c(problems, sprintf(
        "%s defines %s (moved) AND %s (not in funcs.R): remove the moved ones by hand",
        basename(f), paste(moved, collapse = ", "), paste(staying, collapse = ", ")))
    } else {
      to_delete <- c(to_delete, f)
    }
  }
}

n_replace <- sum(paste0(new_names, ".R") %in% basename(existing))

message(sprintf("\nPlan: write %d files to R/ (%d replace a file with the same name, %d new)",
                length(new_names), n_replace, length(new_names) - n_replace))
if (length(to_delete)) {
  message("Remove old files whose functions all moved:")
  message(paste("  ", basename(to_delete), collapse = "\n"))
}
if (length(problems)) {
  message("\nPROBLEMS (fix these first, nothing was written):")
  message(paste("  ", problems, collapse = "\n"))
}

# ---- 4. write --------------------------------------------------

if (dry_run) {
  message("\nDry run only, nothing written. To write the files run:")
  message("  dry_run <- FALSE; source(\"", file.path(root, "inst/examples/split_funcs.R"), "\")")
} else if (length(problems)) {
  stop("Stopped because of the problems above.", call. = FALSE)
} else {
  
  for (nm in names(new_files)) {
    write_utf8(new_files[[nm]], file.path(r_dir, paste0(nm, ".R")))
  }
  
  write_utf8(c(
    "# Package imports needed by the functions moved from funcs.R.",
    "# devtools::document() turns these into NAMESPACE entries.",
    "#' @importFrom stringr str_detect str_remove str_remove_all str_replace_all",
    "#' @importFrom stringr str_squish str_to_title str_trim str_split str_extract",
    "NULL"
  ), file.path(r_dir, "imports_funcs.R"))
  
  if (length(to_delete)) file.remove(to_delete)
  
  # older duplicate versions, for reference only (outside R/)
  if (length(dups)) {
    dir.create(dup_dir, showWarnings = FALSE)
    for (nm in dups) {
      idx <- which(all_names == nm)
      for (j in head(idx, -1)) {
        ch <- fun_chunks[[j]]
        write_utf8(lines[ch$doc_start:ch$end],
                   file.path(dup_dir, sprintf("%s__line%d.R", nm, ch$start)))
      }
    }
    rb <- file.path(root, ".Rbuildignore")
    if (!file.exists(rb) || !any(readLines(rb, warn = FALSE) == "^old_duplicates$")) {
      cat("^old_duplicates$\n", file = rb, append = TRUE)
    }
  }
  
  message(sprintf("\nDone: %d files written to R/, %d old files removed.",
                  length(new_files) + 1, length(to_delete)))
  message("Next: add stringi and tibble to Imports in DESCRIPTION, then run")
  message("  devtools::document(root)")
  message("  devtools::load_all(root)")
}