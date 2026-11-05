#' @title Polish physical_extent Field
#' @description Pick page counts, volume counts and volume numbers.
#' @param x Page number field. Vector or factor of strings.
#' @param verbose Print progress info
#' @return Raw and estimated pages per document part
#' @details Document parts are separated by semicolons
#' @title Polish physical_extent Field
#' @description Pick page counts, volume counts and volume numbers.
#' @param x Page number field. Vector or factor of strings.
#' @param verbose Print progress information.
#' @param rm.dim.file Optional remove-dimension mapping table or path to CSV.
#' @return Data frame of estimated page-count components and volume information.
#' @export
#' @details
#' A summary of page counting rules that this function aims to approximately
#' implement is provided in:
#' \url{https://www.libraries.psu.edu/psul/cataloging/training/bpcr/300.html}
#' @author Leo Lahti \email{leo.lahti@@iki.fi}
#' @references See citation("bibliographica")
#' @examples
#' tab <- polish_physical_extent("4p.", verbose = TRUE)
#' @keywords utilities
polish_physical_extent <- function(x, verbose = FALSE, rm.dim.file = NULL) {
  
  # Summary of abbreviations
  # http://ac.bslw.com/community/wiki/index.php5/RDA_4.5
  sorig <- tolower(as.character(x))
  sorig[sorig == ""] <- NA_character_
  
  suniq <- unique(sorig)
  
  if (verbose) {
    message(
      paste(
        "Polishing physical extent field:",
        length(suniq),
        "unique cases"
      )
    )
  }
  
  s <- suniq
  
  
  # ------------------------------------------------------------------
  # Signature statements
  # ------------------------------------------------------------------
  
  if (verbose) {
    message("Signature statements")
  }
  
  inds <- grep("sup", s)
  
  if (length(inds) > 0) {
    pc <- polish_signature_statement_pagecount(s[inds])
    s[inds] <- unname(pc)
  }
  
  
  # ------------------------------------------------------------------
  # Remove commonly used volume / dimension formats
  # ------------------------------------------------------------------
  
  if (verbose) {
    message("Remove commonly used volume formats")
  }
  
  f <- rm.dim.file
  
  if (is.null(rm.dim.file)) {
    f <- read_sysfile(
      "extdata/remove_dimension.csv",
      "fennica"
    )
  }
  
  if (verbose) {
    message(
      paste(
        "Reading",
        f,
        "in polish_physical_extent"
      )
    )
  }
  
  li <- read.csv(f)[, 1]
  terms <- as.character(li)
  
  s <- remove_dimension(s, terms)
  
  
  # ==================================================================
  # NEW: vocabulary extensions
  # ==================================================================
  
  if (verbose) {
    message("Extend physical extent vocabulary")
  }
  
  
  # ------------------------------------------------------------------
  # Obvious spelling / encoding variants
  # ------------------------------------------------------------------
  
  s <- gsub(
    "sívua",
    "sivua",
    s,
    fixed = TRUE
  )
  
  s <- gsub(
    "sívu",
    "sivu",
    s,
    fixed = TRUE
  )
  
  
  # ------------------------------------------------------------------
  # Numbered page terminology
  # ------------------------------------------------------------------
  
  s <- gsub(
    "\\bnumeroitua sivua\\b",
    "sivua",
    s
  )
  
  s <- gsub(
    "\\bnumeroituja sivuja\\b",
    "sivua",
    s
  )
  
  s <- gsub(
    "\\bnumeroitu sivu\\b",
    "sivu",
    s
  )
  
  s <- gsub(
    "\\bnumeroidut sivut\\b",
    "sivut",
    s
  )
  
  
  # ------------------------------------------------------------------
  # Page ranges
  #
  # "sivut 5-295" -> "p5-295"
  # "sivut 767-848" -> "p767-848"
  # ------------------------------------------------------------------
  
  s <- gsub(
    "\\bsivut[[:space:]]+([0-9]+[[:space:]]*-[[:space:]]*[0-9]+)",
    "p\\1",
    s
  )
  
  
  # ------------------------------------------------------------------
  # Additional physical-material terminology
  #
  # Convert newer/less common variants to forms already understood by
  # the existing mapping tables.
  # ------------------------------------------------------------------
  
  s <- gsub(
    "\\bkuvaliite\\b",
    "kuvaliitettä",
    s
  )
  
  s <- gsub(
    "\\bkarttaliite\\b",
    "karttaliitettä",
    s
  )
  
  s <- gsub(
    "\\btaitelehti\\b",
    "lehti",
    s
  )
  
  s <- gsub(
    "\\btaitelehteä\\b",
    "lehteä",
    s
  )
  
  s <- gsub(
    "\\bplanschbl\\.",
    "kuvalehteä",
    s
  )
  
  s <- gsub(
    "\\bplanschblad\\b",
    "kuvalehteä",
    s
  )
  
  
  # ------------------------------------------------------------------
  # Carrier descriptions containing pagination
  #
  # "1 sävelmäkokoelma (149 sivua) :"
  #       -> "149 sivua"
  #
  # "1 sävelmäkokoelma (XLIII, 853 sivua) :"
  #       -> "XLIII, 853 sivua"
  # ------------------------------------------------------------------
  
  inds <- grep(
    "^[0-9]+[[:space:]]+sävelmäkokoelma[a-zåäö]*[[:space:]]*\\(.*\\)",
    s,
    ignore.case = TRUE
  )
  
  if (length(inds) > 0) {
    s[inds] <- sub(
      "^[^(]*\\((.*)\\)[[:space:]]*[:;]?[[:space:]]*$",
      "\\1",
      s[inds]
    )
  }
  
  
  # ------------------------------------------------------------------
  # NEW: digital carriers
  # ------------------------------------------------------------------
  
  digital_pattern <- paste(
    "verkkoaineisto",
    "verkkojulkaisu",
    "online-aineisto",
    "online aineisto",
    "online resource",
    "pdf-tiedosto",
    "pdf tiedosto",
    "e-kirja",
    "ekirja",
    "epub",
    "äänitiedosto",
    "mp3",
    sep = "|"
  )
  
  digital <- grepl(
    digital_pattern,
    s,
    ignore.case = TRUE
  )
  
  
  # Digital records are retained if they actually contain pagination.
  #
  # Examples:
  #
  # 1verkkoaineisto (351 pages)
  # 1verkkoaineisto (159 pages, 32 numeroimatonta pages)
  # 1verkkoaineisto (ix, 65 pages, 87 pages)
  # 1verkkoaineisto (336 sivua)
  #
  digital_has_pages <- digital & grepl(
    paste(
      "pages?",
      "sivua",
      "sivu",
      "[0-9]+[[:space:]]+s\\.?",
      "sheets?",
      "lehteä",
      "lehti",
      "\\[[0-9]+\\]",
      sep = "|"
    ),
    s,
    ignore.case = TRUE
  )
  
  
  # Digital resources with no page/sheet information cannot provide
  # a page extent.
  #
  # Examples:
  #
  # verkkoaineisto
  # 1verkkoaineisto (mp3 ; kesto 9 h 7 min)
  # 1verkkoaineisto (epub kb)
  #
  inds <- which(
    digital &
      !digital_has_pages
  )
  
  if (length(inds) > 0) {
    s[inds] <- NA_character_
  }
  
  
  # For digital resources that contain pagination, retain the contents
  # inside the carrier parentheses.
  #
  # 1verkkoaineisto (351 pages)
  #       -> 351 pages
  #
  inds <- which(
    digital_has_pages &
      !is.na(s) &
      grepl("\\(.*\\)", s)
  )
  
  if (length(inds) > 0) {
    
    s[inds] <- sub(
      "^[^(]*\\((.*)\\)[^)]*$",
      "\\1",
      s[inds]
    )
    
    
    # Example:
    #
    # epub kb; vastaa painettuna 336 pages
    #       -> 336 pages
    #
    s[inds] <- sub(
      "^.*vastaa painettuna[[:space:]]+",
      "",
      s[inds],
      ignore.case = TRUE
    )
  }
  
  
  # Digital carrier followed directly by extent, without parentheses.
  #
  # "1 verkkoaineisto 351 sivua"
  #       -> "351 sivua"
  #
  inds <- which(
    digital_has_pages &
      !is.na(s) &
      !grepl("\\(.*\\)", s)
  )
  
  if (length(inds) > 0) {
    
    s[inds] <- sub(
      paste0(
        "^[0-9]*[[:space:]]*(",
        digital_pattern,
        ")[[:space:]]*[:;,]?[[:space:]]*"
      ),
      "",
      s[inds],
      ignore.case = TRUE
    )
  }
  
  
  # ------------------------------------------------------------------
  # Original cleanup
  # ------------------------------------------------------------------
  
  s <- gsub("^na ", "", s)
  s <- gsub("\\.s$", " s", s)
  s <- gsub("\\. s", " s", s)
  s <- gsub("&", ",", s)
  s <- gsub("\\*", " ", s)
  s <- gsub("\\{", "[", s)
  s <- gsub("\\}", "]", s)
  
  s[
    grep(
      "^[ |;|:|!|?]*$",
      s
    )
  ] <- NA_character_
  
  
  # ------------------------------------------------------------------
  # Remove dimension info
  # ------------------------------------------------------------------
  
  if (verbose) {
    message("Remove dimension info")
  }
  
  s <- gsub(
    "^[0-9]+.o ",
    "",
    s
  )
  
  
  # ------------------------------------------------------------------
  # Finnish page vocabulary
  # ------------------------------------------------------------------
  
  if (verbose) {
    message("In Finnish texts s. is used instead of p.")
  }
  
  f <- read_sysfile(
    "extdata/translation_fi_en_pages.csv",
    "fennica"
  )
  
  if (verbose) {
    message(
      paste(
        "Reading",
        f
      )
    )
  }
  
  page.synonyms <- read_mapping(
    f,
    sep = ";",
    mode = "table",
    fast = TRUE
  )
  
  s <- map(
    s,
    page.synonyms,
    mode = "recursive"
  )
  
  # If a record contains two or more explicitly labelled page components,
  # treat them as separate components to be summed.
  #
  # Example:
  # "85 pages, 26 pages" -> "85 pages; 26 pages"
  
  n.page.labels <- stringr::str_count(s, "\\bpages?\\b")
  n.page.labels[is.na(n.page.labels)] <- 0L
  
  inds <- which(
    !is.na(s) &
      n.page.labels >= 2 &
      grepl(",", s)
  )
  
  if (length(inds) > 0) {
    s[inds] <- vapply(
      strsplit(s[inds], ",", fixed = TRUE),
      function(z) {paste(trimws(z), collapse = "; ")},
      character(1)
    )
  }
  
  rm(page.synonyms)
  
  
  # ------------------------------------------------------------------
  # Finnish numbers
  # ------------------------------------------------------------------
  
  if (verbose) {
    message("numbers_finnish")
  }
  
  f <- read_sysfile(
    "extdata/numbers_finnish.csv",
    "fennica"
  )
  
  char2num <- read_mapping(
    f,
    sep = ",",
    mode = "table",
    from = "character",
    to = "numeric"
  )
  
  s <- map(
    s,
    synonymes = char2num,
    from = "character",
    to = "numeric",
    mode = "match"
  )
  
  rm(char2num)
  
  
  # ------------------------------------------------------------------
  # Volume information
  # ------------------------------------------------------------------
  
  if (verbose) {
    message("Harmonize volume info")
  }
  
  inds <- setdiff(
    seq_along(s),
    grep("^v\\.$", s)
  )
  
  if (length(inds) > 0) {
    s[inds] <- remove_trailing_periods(
      s[inds]
    )
  }
  
  
  s <- unname(
    harmonize_volume(s)
  )
  
  
  # ------------------------------------------------------------------
  # Back to original indices and new unique reduction
  # ------------------------------------------------------------------
  
  sorig <- s[
    match(
      sorig,
      suniq
    )
  ]
  
  s <- suniq <- unique(sorig)
  
  
  # ------------------------------------------------------------------
  # Harmonize i.e.
  # ------------------------------------------------------------------
  
  if (verbose) {
    message("Harmonize ie")
  }
  
  s <- harmonize_ie(s)
  
  s[s == ""] <- NA_character_
  
  
  # ------------------------------------------------------------------
  # Sheets
  # ------------------------------------------------------------------
  
  if (verbose) {
    message("Read the mapping table for sheets")
  }
  
  f <- read_sysfile(
    "extdata/harmonize_sheets.csv",
    "fennica"
  )
  
  sheet.harmonize <- read_mapping(
    f,
    sep = ";",
    mode = "table",
    fast = TRUE
  )
  
  s <- harmonize_sheets(
    s,
    sheet.harmonize
  )
  
  rm(sheet.harmonize)
  
  
  # ------------------------------------------------------------------
  # Page mapping
  # ------------------------------------------------------------------
  
  if (verbose) {
    message("Read the mapping table for pages")
  }
  
  f <- read_sysfile(
    "extdata/harmonize_pages.csv",
    "fennica"
  )
  
  page.harmonize <- read_mapping(
    f,
    sep = "\t",
    mode = "table",
    fast = FALSE
  )
  
  
  # ------------------------------------------------------------------
  # Back to original indices and new unique reduction
  # ------------------------------------------------------------------
  
  s <- s[
    match(
      sorig,
      suniq
    )
  ]
  
  sorig <- s
  
  suniq <- unique(sorig)
  
  s <- suniq
  
  
  # ------------------------------------------------------------------
  # Roman numerals
  # ------------------------------------------------------------------
  
  if (verbose) {
    message("Read the mapping table for romans")
  }
  
  f <- read_sysfile(
    "extdata/harmonize_romans.csv",
    "fennica"
  )
  
  romans.harm <- read_mapping(
    f,
    sep = "\t",
    mode = "table",
    fast = TRUE
  )
  
  s <- map(
    s,
    romans.harm,
    mode = "recursive"
  )
  
  rm(romans.harm)
  
  
  # ------------------------------------------------------------------
  # Page harmonization part 2
  # ------------------------------------------------------------------
  
  if (verbose) {
    message("Page harmonization part 2")
  }
  
  f <- read_sysfile(
    "extdata/harmonize_pages2.csv",
    "fennica"
  )
  
  harm2 <- read_mapping(
    f,
    sep = "|",
    mode = "table",
    fast = TRUE
  )
  
  s <- map(
    s,
    harm2,
    mode = "recursive"
  )
  
  rm(harm2)
  
  
  # ------------------------------------------------------------------
  # Trimming
  # ------------------------------------------------------------------
  
  # p3 -> p 3
  inds <- grep(
    "p[0-9]+",
    s
  )
  
  if (length(inds) > 0) {
    s[inds] <- gsub(
      "p",
      "p ",
      s[inds]
    )
  }
  
  s <- condense_spaces(s)
  
  s[s == "s"] <- NA_character_
  
  
  # 1 score (144 p.) -> 144 pages
  if (
    length(
      grep(
        "[0-9]* *scores* \\([0-9]+ p\\.*\\)",
        s
      )
    ) > 0
  ) {
    
    s <- gsub(
      "[0-9]* *scores*",
      " ",
      s
    )
  }
  
  s <- condense_spaces(s)
  
  
  # ------------------------------------------------------------------
  # Polish unique pages separately for each volume
  # ------------------------------------------------------------------
  
  if (verbose) {
    message(
      "Polish unique pages separately for each volume"
    )
  }
  
  
  # Back to original indices and new unique reduction
  sorig <- s[
    match(
      sorig,
      suniq
    )
  ]
  
  s <- suniq <- unique(sorig)
  
  
  # ------------------------------------------------------------------
  # English numbers
  # ------------------------------------------------------------------
  
  f <- read_sysfile(
    "extdata/numbers_english.csv",
    "fennica"
  )
  
  char2num <- read_mapping(
    f,
    sep = ",",
    mode = "table",
    from = "character",
    to = "numeric"
  )
  
  s <- map(
    s,
    synonymes = char2num,
    from = "character",
    to = "numeric",
    mode = "match"
  )
  
  rm(char2num)
  
  # ------------------------------------------------------------------
  # Parse extents
  # ------------------------------------------------------------------
  
  if (verbose) {
    message(
      paste(
        "Polishing physical extent field 3:",
        length(suniq),
        "unique cases"
      )
    )
  }
  
  
  # Get the expected output structure from the ORIGINAL helper itself.
  # Do not hard-code the names because the original estimate_pages()
  # structure may differ between package versions.
  
  template <- try(
    suppressWarnings(
      polish_physext_help(
        "1 pages",
        page.harmonize
      )
    ),
    silent = TRUE
  )
  
  if (inherits(template, "try-error")) {
    stop("Could not create output template from polish_physext_help().")
  }
  
  template <- unlist(template)
  
  expected_names <- names(template)
  expected_len <- length(template)
  
  if (
    expected_len == 0 ||
    is.null(expected_names)
  ) {
    stop("polish_physext_help() returned an invalid template.")
  }
  
  
  na_ret <- rep(
    NA_real_,
    expected_len
  )
  
  names(na_ret) <- expected_names
  
  
  # ------------------------------------------------------------------
  # Parse each unique value
  # ------------------------------------------------------------------
  
  ret <- lapply(
    s,
    function(si) {
      
      if (
        length(si) == 0 ||
        is.na(si) ||
        trimws(si) == ""
      ) {
        return(na_ret)
      }
      
      
      a <- try(
        suppressWarnings(
          polish_physext_help(
            si,
            page.harmonize
          )
        ),
        silent = TRUE
      )
      
      
      if (inherits(a, "try-error")) {
        
        if (verbose) {
          message(
            "Error in polish_physext_help: ",
            si
          )
        }
        
        return(na_ret)
      }
      
      
      a <- unlist(a)
      
      
      # If all expected fields exist, keep them in the standard order.
      # Extra fields are ignored rather than causing a valid result
      # to be discarded.
      
      if (
        !is.null(names(a)) &&
        all(expected_names %in% names(a))
      ) {
        
        return(
          a[expected_names]
        )
      }
      
      
      # Unexpected structure
      if (verbose) {
        message(
          "Unexpected polish_physext_help output: ",
          si,
          " [length=",
          length(a),
          "]"
        )
      }
      
      na_ret
    }
  )
  
  
  # ------------------------------------------------------------------
  # Make data frame
  # ------------------------------------------------------------------
  
  if (verbose) {
    message("Make data frame")
  }
  
  
  ret <- as.data.frame(
    do.call(
      rbind,
      ret
    ),
    stringsAsFactors = FALSE
  )
  
  names(ret) <- expected_names
  rownames(ret) <- NULL
  
  
  # ------------------------------------------------------------------
  # Convert numeric columns
  # ------------------------------------------------------------------
  
  for (nm in names(ret)) {
    
    ret[[nm]] <- suppressWarnings(
      as.numeric(
        ret[[nm]]
      )
    )
  }
  
  
  # ------------------------------------------------------------------
  # Set zero page counts to NA
  # ------------------------------------------------------------------
  
  if ("pagecount" %in% names(ret)) {
    
    ret$pagecount[
      ret$pagecount == 0
    ] <- NA_real_
  }
  
  
  # ------------------------------------------------------------------
  # Project to original list
  # ------------------------------------------------------------------
  
  if (verbose) {
    message("Project to original list: indices")
  }
  
  
  inds <- match(
    sorig,
    suniq
  )
  
  
  if (verbose) {
    message("Project to original list: mapping")
  }
  
  
  ret[
    inds,
    ,
    drop = FALSE
  ]
}
