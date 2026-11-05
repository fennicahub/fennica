library(aws.s3)
library(tidyverse)
library(dplyr)
library(curl)
library(httr)

Sys.setenv("AWS_ACCESS_KEY_ID" = "287f06cd41b44ef58e135ea32849d3f4",
           "AWS_SECRET_ACCESS_KEY" = "b03af58501684cbd83eb1dc32e39bd71",
           "AWS_S3_ENDPOINT" = "a3s.fi")


# ------------------------------------------------------------
# allas.R  —  upload output.tables/ to Allas (fennica-container)
#
# Credentials are NOT stored here. Put them in ~/.Renviron (not in git):
#
#   AWS_ACCESS_KEY_ID=...
#   AWS_SECRET_ACCESS_KEY=...
#   AWS_S3_ENDPOINT=a3s.fi
#
# and restart R. Make sure .Renviron is listed in .gitignore.
# ------------------------------------------------------------

library(aws.s3)

if (Sys.getenv("AWS_S3_ENDPOINT") == "") Sys.setenv(AWS_S3_ENDPOINT = "a3s.fi")

if (Sys.getenv("AWS_ACCESS_KEY_ID") == "" || Sys.getenv("AWS_SECRET_ACCESS_KEY") == "") {
  stop("Allas credentials missing: set AWS_ACCESS_KEY_ID and AWS_SECRET_ACCESS_KEY in ~/.Renviron",
       call. = FALSE)
}

bucket_name    <- "fennica-container"
local_folder   <- "output.tables/"
s3_folder_path <- "output.tables/"

# csv/tsv tables + the parquet/feather files the qmds read
# (the old script uploaded .csv only, so parquet/feather never reached Allas)
upload_pattern <- "\\.(csv|tsv|parquet|feather)$"

files <- list.files(local_folder, pattern = upload_pattern, full.names = TRUE)
if (!length(files)) stop("Nothing to upload in ", local_folder, call. = FALSE)

upload_file_to_s3 <- function(path, bucket, s3_folder) {
  key  <- paste0(s3_folder, basename(path))
  size <- file.size(path)
  ok <- tryCatch(
    isTRUE(put_object(
      file      = path,
      object    = key,
      bucket    = bucket,
      region    = "",
      multipart = size > 100 * 1024^2   # large files in parts
    )),
    error = function(e) {
      message("  FAILED ", basename(path), ": ", conditionMessage(e))
      FALSE
    }
  )
  if (ok) message(sprintf("  uploaded %s (%.1f MB)", basename(path), size / 1024^2))
  ok
}

message("Uploading ", length(files), " files to ", bucket_name, "/", s3_folder_path)
ok <- vapply(files, upload_file_to_s3, logical(1),
             bucket = bucket_name, s3_folder = s3_folder_path)

if (!all(ok)) {
  warning("Upload failed for: ", paste(basename(files[!ok]), collapse = ", "), call. = FALSE)
}

message(sprintf("allas.R: DONE (%d/%d uploaded)", sum(ok), length(ok)))
