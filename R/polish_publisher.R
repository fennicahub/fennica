#' Polish Publisher
#'
#' Moved from funcs.R. Documentation to be added.
#' @keywords internal
#' @export
polish_publisher <- function(x) {
  
  clean_basic <- function(z) {
    z <- trimws(z)
    z <- tolower(z)
    
    # separators
    z <- gsub("\\|", ";", z, perl = TRUE)
    z <- gsub("\\s*:\\s*", ";", z, perl = TRUE)
    
    # Latin cataloguing abbreviations before removing brackets/dots
    z <- gsub("\\[\\s*s\\s*\\.?\\s*n\\s*\\.?\\s*\\]", "kustantaja tuntematon", z, perl = TRUE)
    z <- gsub("\\[\\s*s\\s*\\.?\\s*l\\s*\\.?\\s*\\]", "", z, perl = TRUE)
    z <- gsub("\\[\\s*s\\s*\\.?\\s*a\\s*\\.?\\s*\\]", "", z, perl = TRUE)
    
    # remove brackets and punctuation
    z <- gsub("[\\[\\]\\(\\)\\.?,!'\"]", "", z, perl = TRUE)
    z <- gsub("\\\\", "", z, perl = TRUE)
    z <- gsub("[`~\\{\\}\\*#@%§\\$<>\\^]", "", z, perl = TRUE)
    z <- gsub("[=_&]", " ", z, perl = TRUE)
    z <- gsub("[-–—]", " ", z, perl = TRUE)
    z <- gsub("\\+", " and ", z, perl = TRUE)
    
    # spaces and semicolons
    z <- gsub("\\s+", " ", z, perl = TRUE)
    z <- gsub("\\s*;\\s*", ";", z, perl = TRUE)
    z <- gsub(";+", ";", z, perl = TRUE)
    z <- gsub("^[[:space:][:punct:]]+|[[:space:][:punct:]]+$", "", z, perl = TRUE)
    trimws(z)
  }
  
  dedup_sc <- function(s) {
    if (is.na(s) || !nzchar(trimws(s))) return(NA_character_)
    
    parts <- unlist(strsplit(s, ";", fixed = TRUE))
    parts <- trimws(parts)
    parts <- parts[nzchar(parts)]
    
    if (!length(parts)) return(NA_character_)
    
    parts <- parts[!duplicated(parts)]
    paste(parts, collapse = ";")
  }
  
  x <- as.character(x)
  x <- clean_basic(x)
  
  # values that become empty/noise after cleaning
  x[x %in% c("", "?", "sn", "s n")] <- NA_character_
  x[x %in% c("kustantaja tuntematon")] <- "kustantaja tuntematon"
  
  # distributor / role normalization
  x <- gsub("\\bjakelu\\b", "jakelija", x, perl = TRUE)
  x <- gsub("\\bjakaja\\b", "jakelija", x, perl = TRUE)
  x <- gsub("\\bdistr\\b", "jakelija", x, perl = TRUE)
  x <- gsub("\\bdistributor\\b", "jakelija", x, perl = TRUE)
  x <- gsub("\\bdistribution\\b", "jakelija", x, perl = TRUE)
  x <- gsub("\\bdistributed by\\b", "jakelija", x, perl = TRUE)
  
  # common company forms
  x <- gsub("\\bc:o\\b", "co", x, perl = TRUE)
  x <- gsub("\\ba/b\\b", "ab", x, perl = TRUE)
  x <- gsub("\\ba\\s*b\\b", "ab", x, perl = TRUE)
  x <- gsub("\\bosakeyhti[öo]\\b", "oy", x, perl = TRUE)
  x <- gsub("\\baktiebolag\\b", "ab", x, perl = TRUE)
  
  # author/self-published forms
  x <- gsub(
    "\\bförfattaren\\b|\\bförfattare\\b|\\bförf\\b|\\bförfattarens\\s+förlag\\b|\\btekijät\\b",
    "tekijä",
    x,
    perl = TRUE
  )
  
  # typo fixes
  x <- gsub("\\bsöderstöm\\b", "söderström", x, perl = TRUE)
  x <- gsub("\\bsöderstörm\\b", "söderström", x, perl = TRUE)
  x <- gsub("\\bsödeström\\b", "söderström", x, perl = TRUE)
  x <- gsub("\\bsödesrtröm\\b", "söderström", x, perl = TRUE)
  x <- gsub("\\bgummerrus\\b", "gummerus", x, perl = TRUE)
  x <- gsub("\\bgummerruksen\\b", "gummeruksen", x, perl = TRUE)
  
  # abbreviations
  x <- gsub("\\bnats\\b", "nordisk avisteknisk samarbetsnämnd", x, perl = TRUE)
  x <- gsub("\\bvtt\\b", "valtion teknillinen tutkimuskeskus", x, perl = TRUE)
  x <- gsub("\\bws\\b", "wsoy", x, perl = TRUE)
  x <- gsub("\\bwsoy yhtymä\\b", "wsoy", x, perl = TRUE)
  x <- gsub("\\bwsoy weilin\\b", "wsoy;weilin", x, perl = TRUE)
  x <- gsub("\\bwerner söderström oy\\b", "wsoy", x, perl = TRUE)
  x <- gsub("\\bwerner söderström osakeyhtiö\\b", "wsoy", x, perl = TRUE)
  
  # Weilin & Göös
  x <- gsub(
    "\\bweilin\\s*(ja|and|och|&|\\+|-)\\s*g[öo]ös\\b",
    "weilin and göös",
    x,
    perl = TRUE
  )
  x <- gsub("\\bw\\s*ja\\s*g\\b", "weilin and göös", x, perl = TRUE)
  x <- gsub("\\s*\\band\\b\\s*", " and ", x, perl = TRUE)
  
  # U. W. Telen
  x <- gsub("\\bu\\.?\\s*w\\.?\\s*tel(?:en|én)\\b", "u w telen", x, perl = TRUE)
  x <- gsub("\\bu\\.?\\s*tel(?:en|én)\\b", "u w telen", x, perl = TRUE)
  
  # SKS
  x <- gsub(
    "\\bsuomalaisen\\s+kirjallisuuden\\s+seuran\\s+kirjapaino\\b",
    "suomalaisen kirjallisuuden seura",
    x,
    perl = TRUE
  )
  x <- gsub("\\bsks\\b", "suomalaisen kirjallisuuden seura", x, perl = TRUE)
  
  # other direct normalizations
  x <- gsub("\\bfinska\\s+vetenskapssocieteten\\b", "f vetenskapssocieteten", x, perl = TRUE)
  
  x[grepl("\\byleisradio\\b|\\byle\\b", x, perl = TRUE)] <- "yle"
  x[grepl("\\blondicer\\b", x, perl = TRUE)] <- "londicer"
  x[grepl("\\b(k\\.?\\s*e\\.?|e\\.?\\s*k\\.?)\\s*holm\\b", x, perl = TRUE)] <- "holm"
  x[grepl("\\bk\\.?\\s*holm\\b", x, perl = TRUE)] <- "holm"
  
  canon <- rep(NA_character_, length(x))
  
  # rule-based canonical mappings
  map <- list(
    list(
      pattern = "(viduam\\s+[^;]*\\bfrenckell\\b)|\\bj\\.?\\s*c\\.?\\s*frenckell\\b|\\b(joh|ioh)\\w*\\s*christoph\\w*\\s+frenckell\\b|\\bfrenckell\\b",
      label = "frenckell"
    ),
    list(
      pattern = "\\bwald(?:ius|io|ium|i)?\\b|\\bpetr(?:us|um)\\s+wald\\b|\\bjoh\\w*\\s+wald\\b|viduam\\s+wald",
      label = "waldius"
    ),
    list(
      pattern = "\\bwalli(?:us|o|um|i)\\b|\\b(joh|ioh)\\w*\\s*(l\\.?|laur)\\w*\\s+wall",
      label = "johanne laurentius wallius ac"
    ),
    list(
      pattern = "\\bwinter\\b|viduam\\s+winter|johan winterildä",
      label = "johan winter"
    ),
    list(
      pattern = "\\bhans(?:on|oni|onio|onius|son|sonii|onium)\\b|viduam\\s+hans",
      label = "petro hansonio"
    ),
    list(
      pattern = "\\bsyngman\\w*\\b|viduam\\s+syng",
      label = "matthaeus syngman"
    ),
    list(
      pattern = "\\bhorrn\\b|\\bhornn\\b",
      label = "johanne laurentius horrn"
    )
  )
  
  for (rule in map) {
    hit <- is.na(canon) & !is.na(x) & grepl(rule$pattern, x, perl = TRUE)
    canon[hit] <- rule$label
  }
  
  # Söderström
  hit_soderstrom <- !is.na(x) & (
    grepl("\\bsöderstr(?:ö|o)m\\b", x, perl = TRUE) |
      grepl("\\bsöderstr(?:ö|o)ms\\b", x, perl = TRUE) |
      grepl("\\bsöderstr(?:ö|o)min\\b", x, perl = TRUE) |
      grepl("\\b(w|v)erner\\s+söderstr", x, perl = TRUE) |
      grepl("\\bsöderstr(?:ö|o)m.*(förlag|förlagsaktiebolag|ab|oy|jakelija|suku)", x, perl = TRUE)
  )
  canon[is.na(canon) & hit_soderstrom] <- "söderström"
  
  # Holger Schildt
  hit_hs <- !is.na(x) & (
    grepl("\\bholger\\b[^;]*\\bsch(i)?ldt", x, perl = TRUE) |
      grepl("\\bsch(i)?ldts?\\b", x, perl = TRUE) |
      grepl("\\bsch(i)?ldtin\\b", x, perl = TRUE)
  )
  canon[is.na(canon) & hit_hs] <- "holger schildt"
  
  # G. W. Edlund
  hit_edlund <- !is.na(x) & (
    grepl("\\bg\\.?\\s*w\\.?\\s*edlund(?:in|s)?\\b", x, perl = TRUE) |
      grepl("\\bedlund(?:s|in)?\\b", x, perl = TRUE) |
      grepl("\\bedlundska\\b", x, perl = TRUE) |
      grepl("\\bedlundska\\s+bokhandel(n)?\\b", x, perl = TRUE) |
      grepl("\\bedlund(?:s|in)?\\s+(förlag|förlags(ab|aktiebolag)?|förl|kustannus(?: oy)?|kustannuksella|ab|oy|bokhandel(n)?)\\b", x, perl = TRUE) |
      grepl("\\bedlund\\b.*\\b(jakelija|i\\s*distr|distribut(?:ör|ion))\\b", x, perl = TRUE)
  )
  canon[is.na(canon) & hit_edlund] <- "g w edlund"
  
  # Gummerus
  hit_gummerus <- !is.na(x) & (
    grepl("\\bgummerus\\b", x, perl = TRUE) |
      grepl("\\bgummeruksen\\b", x, perl = TRUE) |
      grepl("\\b(k\\.?\\s*j\\.?|j\\.?\\s*k\\.?)\\s*gummerus\\b", x, perl = TRUE) |
      grepl("\\bgummerus\\s+(oy|ab|osakeyhtiö|aktiebolag|förlag|bokförlag|kustannus(osakeyhtiö)?|kirjapaino|tryckeri)\\b", x, perl = TRUE) |
      grepl("\\b(kj\\s*g|kjg)\\b", x, perl = TRUE) |
      grepl("\\b(k\\s*j|j\\s*k)\\s*gummerus\\b", x, perl = TRUE)
  )
  canon[is.na(canon) & hit_gummerus] <- "gummerus"
  
  x <- ifelse(is.na(canon), x, canon)
  
  # Final cleanup after all substitutions
  x <- clean_basic(x)
  x[x %in% c("sn", "s n")] <- "kustantaja tuntematon"
  x[x %in% c("", "?", "sn", "s n")] <- NA_character_
  
  # Optional: remove fully meaningless punctuation-only values
  x[!is.na(x) & !grepl("[[:alpha:]]", x, perl = TRUE)] <- NA_character_
  
  x <- vapply(x, dedup_sc, character(1L))
  x
}
