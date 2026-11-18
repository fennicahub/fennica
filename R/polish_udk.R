# Cache for the UDK lookup table so it is downloaded only once per R session
.udk_cache <- new.env(parent = emptyenv())

#' Load UDK synonym table (cached per session)
#' @keywords internal
load_udk_table <- function(
    url = "https://a3s.fi/swift/v1/AUTH_3c0ccb602fa24298a6fe3ae224ca022f/fennica-container/udk.csv",
    refresh = FALSE) {
  if (refresh || is.null(.udk_cache$table)) {
    udk <- utils::read.csv(
      url,
      sep = ";",
      header = FALSE,
      encoding = "UTF-8",
      stringsAsFactors = FALSE
    )
    colnames(udk) <- c("synonyme", "name")
    .udk_cache$table <- udk
  }
  .udk_cache$table
}

#' Polish Udk
#'
#' Moved from funcs.R. Documentation to be added.
#' @param x Character vector of UDK fields.
#' @param chunk_size Ignored; kept for backward compatibility.
#' @param udk Optional data.frame with columns synonyme, name. If NULL, the
#'   table is downloaded once and cached for the session.
#' @keywords internal
#' @export
polish_udk_new <- function(x, chunk_size = 10000, udk = NULL) {
  x0 <- as.character(x)
  n  <- length(x0)
  
  # Replace separators / remove parentheses (vectorised)
  x <- gsub("|", ";", x0, fixed = TRUE)
  x <- gsub("[()]", "", x)
  
  if (is.null(udk)) udk <- load_udk_table()
  syn <- as.character(udk[[1]])
  nm  <- as.character(udk[[2]])
  
  # ---- 1. Split everything once into a long table (row_id, code) ----------
  parts  <- strsplit(x, ";", fixed = TRUE)
  row_id <- rep.int(seq_len(n), lengths(parts))
  codes  <- trimws(unlist(parts, use.names = FALSE))
  
  # drop empty / NA codes, and duplicates within the same row (keeps order)
  keep <- !is.na(codes) & codes != ""
  row_id <- row_id[keep]
  codes  <- codes[keep]
  dup <- duplicated(paste(row_id, codes, sep = "\r"))
  row_id <- row_id[!dup]
  codes  <- codes[!dup]
  
  # ---- 2. Longest-prefix lookup, done once per UNIQUE code, vectorised ----
  ucodes <- unique(codes)
  res <- rep("Undetermined", length(ucodes))
  cur <- ucodes
  idx <- seq_along(ucodes)
  while (length(idx) > 0) {
    m   <- match(cur, syn)
    hit <- !is.na(m) & !is.na(nm[m])
    res[idx[hit]] <- nm[m[hit]]
    cur <- cur[!hit]
    idx <- idx[!hit]
    nc  <- nchar(cur)
    alive <- nc > 1
    cur <- substr(cur[alive], 1, nc[alive] - 1)
    idx <- idx[alive]
  }
  conv <- res[match(codes, ucodes)]
  
  # ---- 3. Per-row aggregates ---------------------------------------------
  grp <- factor(row_id, levels = seq_len(n))
  udk_count <- tabulate(row_id, nbins = n)
  has <- udk_count > 0
  
  cleaned <- vapply(split(codes, grp), paste, character(1), collapse = ";")
  converted <- vapply(split(conv, grp), paste, character(1), collapse = ";")
  cleaned[!has] <- NA_character_
  converted[!has] <- NA_character_
  
  # first non-"Undetermined" mapping per row
  conv_trim <- trimws(conv)
  ok <- conv_trim != "Undetermined"
  rows_ok <- row_id[ok]
  vals_ok <- conv_trim[ok]
  first <- !duplicated(rows_ok)
  primary <- ifelse(has, "Undetermined", NA_character_)
  primary[rows_ok[first]] <- vals_ok[first]
  
  udk_count[!has] <- NA_integer_
  
  result_df <- data.frame(
    original  = x0,
    cleaned   = unname(cleaned),
    converted = unname(converted),
    primary   = primary,
    udk_count = udk_count,
    multi_udk = udk_count > 1,
    stringsAsFactors = FALSE
  )
  
  # ---- 4. Accepted / undetermined tables ---------------------------------
  f <- data.frame(udk = codes, explanation = conv_trim, stringsAsFactors = FALSE)
  is_und <- f$explanation == "Undetermined"
  undetermined <- f[is_und, , drop = FALSE]
  accepted <- f[!is_und, , drop = FALSE]
  rownames(undetermined) <- NULL
  rownames(accepted) <- NULL
  
  list(
    full = result_df,
    undetermined = undetermined,
    accepted = accepted
  )
}