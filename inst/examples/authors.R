# ------------------------------------------------------------
# authors.R  —  one script for Fennica authors
#
# Replaces: df_700.R, all_names_by_system_id.R, author_database.R
#           and the Kanto fetch script (author_by_id).
#
# Output:
#   author_database    one row per author (Asteri ID, or polished name if no ID)
#   record_authors     one row per record x author (long table, 100 + 700)
#   record_fields      one row per record, author fields
#   df.harmonized      gets record_fields joined on `id`
#
# Run AFTER df.harmonized is built (run_all.R does this).
# Needs: df.orig, df.harmonized, df.kanto, kanto_harmonized,
#   polish_author(), assign_gender(), polish_years_008(), output.folder
# ------------------------------------------------------------

library(dplyr)
library(tidyr)
library(stringr)
library(data.table)

# ---- settings ------------------------------------------------

url_700 <- "https://a3s.fi/swift/v1/AUTH_3c0ccb602fa24298a6fe3ae224ca022f/fennica-container/authors_700_long.csv"

# Column in authors_700_long.csv that identifies the record. The old scripts
# disagreed (700_authors.R: id1, author_name_700.R: melinda_id,
# author_database.R: field_001), so by default the script tries all of them
# against df.orig (id = 999c, and fikka_id = 001) and uses the best match.
# Set e.g. id_col_700 <- "id1" to force one column.
if (!exists("id_col_700")) id_col_700 <- NULL

# Keep 700 entries that have no $e role at all? (common in older records)
keep_700_without_role <- FALSE

# Kanto fetch: only when refresh_kanto is TRUE (takes hours). Normally
# df.kanto is read from Allas by priority_fields_kanto.R.
kanto_cache   <- "fennica_enriched.parquet"
if (!exists("refresh_kanto")) refresh_kanto <- FALSE   # run_all.R can set it

roles_keep <- c(
  "kirjoittaja", "kirjailija", "tekijä", "författare", "author",
  "runoilija", "käsikirjoittaja", "sanoittaja", "libretisti",
  "alkuperäisteoksen kirjoittaja", "alkuteoksen kirjoittaja",
  "alkuperäistarinan kirjoittaja", "alkuperäistekstin kirjoittaja"
)

female_values <- c("female")   # what assign_gender()/Kanto use for women

# ---- helpers -------------------------------------------------

clean_na <- function(x) {
  x <- str_squish(as.character(x))
  x[x %in% c("", "NA", "NaN")] <- NA_character_
  x
}

# 9-digit Asteri ID, whatever prefix the raw value has
asteri9 <- function(x) str_extract(as.character(x), "\\d{9}")

# Remove standalone "NA" tokens only (gsub("NA", ...) also broke "ANNA")
drop_na_token <- function(x) clean_na(gsub("\\bNA\\b", "", x, perl = TRUE))

first_non_na <- function(x) x[!is.na(x)][1]

most_common <- function(x) {
  x <- x[!is.na(x)]
  if (!length(x)) NA_character_ else names(which.max(table(x)))
}

# Merge values from several "a; b" strings into one unique "a; b; c"
merge_unique <- function(...) {
  v <- unlist(lapply(c(...), function(s) strsplit(as.character(s), ";", fixed = TRUE)))
  v <- trimws(v)
  v <- unique(v[!is.na(v) & v != "" & v != "NA"])
  if (length(v)) paste(v, collapse = "; ") else NA_character_
}

# Aligned list for a record: one slot per author, "NA" kept as placeholder.
# " | " separator, because values (professions, name variants) contain ";"
paste_aligned <- function(x) paste(coalesce(as.character(x), "NA"), collapse = " | ")

# ---- 1. authors per record (MARC 100 + 700) ------------------

authors_100 <- df.orig %>%
  transmute(
    id        = as.character(id),
    role      = "100",
    position  = 1L,
    asteri_id = asteri9(asteri_id),
    name_raw  = clean_na(author_name)
  )

df_700_raw <- read.csv(url_700, stringsAsFactors = FALSE, colClasses = "character")

# --- find which 700 column links to df.orig, and map it to df.orig$id ---
digits_only <- function(x) {
  x <- sub("^0+", "", gsub("\\D", "", as.character(x)))
  x[is.na(x) | x == ""] <- NA_character_
  x
}
in_set <- function(a, b) !is.na(a) & a %in% b[!is.na(b)]
orig_id    <- as.character(df.orig$id)
orig_fikka <- if ("fikka_id" %in% names(df.orig)) as.character(df.orig$fikka_id) else NULL

candidates <- if (is.null(id_col_700)) {
  intersect(c("id1", "melinda_id", "id", "field_001", "fikka_id", "id999c"), names(df_700_raw))
} else id_col_700
if (!length(candidates)) stop("No record id column found in ", url_700,
                              ". Columns: ", paste(names(df_700_raw), collapse = ", "))

link_rates <- do.call(rbind, lapply(candidates, function(cl) {
  v <- unique(df_700_raw[[cl]])
  v <- v[!is.na(v) & v != ""]
  data.frame(
    column = cl,
    target = c("id", "id", "fikka_id", "fikka_id"),
    digits = c(FALSE, TRUE, FALSE, TRUE),
    rate   = c(mean(in_set(v, orig_id)),
               mean(in_set(digits_only(v), digits_only(orig_id))),
               if (is.null(orig_fikka)) 0 else mean(in_set(v, orig_fikka)),
               if (is.null(orig_fikka)) 0 else mean(in_set(digits_only(v), digits_only(orig_fikka)))),
    stringsAsFactors = FALSE
  )
}))
best <- link_rates[which.max(link_rates$rate), ]
message(sprintf("700 records linked with column '%s' -> df.orig$%s%s: %.1f%% of 700 record ids found",
                best$column, best$target, if (best$digits) " (digits only)" else "", 100 * best$rate))
if (best$rate < 0.9) {
  print(link_rates)
  warning("Low 700 link rate: check which column of authors_700_long.csv is the record id")
}

key_700  <- df_700_raw[[best$column]]
key_orig <- if (best$target == "id") orig_id else orig_fikka
if (best$digits) { key_700 <- digits_only(key_700); key_orig <- digits_only(key_orig) }
key_700[!is.na(key_700) & key_700 == ""] <- NA
df_700_raw$record_id <- orig_id[match(key_700, key_orig, incomparables = NA)]

role_ok <- vapply(
  strsplit(as.character(df_700_raw$author_700e), "\\|"),
  function(x) {
    x <- tolower(gsub("^[[:punct:] ]+|[[:punct:] ]+$", "", trimws(x)))
    x <- x[!is.na(x) & x != ""]
    if (!length(x)) return(keep_700_without_role)
    any(x %in% roles_keep)
  },
  logical(1)
)

authors_700 <- df_700_raw[role_ok, ] %>%
  transmute(
    id        = record_id,
    role      = "700",
    asteri_id = asteri9(author_7000),
    name_raw  = clean_na(author_700a)
  ) %>%
  group_by(id) %>%
  mutate(position = row_number() + 1L) %>%
  ungroup()

n_700_unlinked <- sum(is.na(authors_700$id))
if (n_700_unlinked) message(n_700_unlinked, " 700 author rows not linked to a Fennica record (dropped)")

record_authors <- bind_rows(authors_100, authors_700) %>%
  filter(!is.na(id), !is.na(asteri_id) | !is.na(name_raw))

# Polish names once, for both 100 and 700, so name-only keys line up
u_names <- unique(na.omit(record_authors$name_raw))
pa <- polish_author(u_names)
name_lookup <- tibble(
  name_raw    = u_names,
  author_name = drop_na_token(pa$full_name),
  first_fen   = drop_na_token(pa$first),
  last_fen    = drop_na_token(pa$last)
)

record_authors <- record_authors %>%
  left_join(name_lookup, by = "name_raw") %>%
  mutate(
    author_name = coalesce(author_name, name_raw),
    author_key  = if_else(!is.na(asteri_id),
                          paste0("id:", asteri_id),
                          paste0("name:", author_name))
  ) %>%
  distinct(id, role, author_key, .keep_all = TRUE)

# ---- 2. Kanto fetch (optional, cached) -----------------------
# Fixed: the old script used `asteri_row`, so all 700 IDs were dropped
# and never fetched from Kanto.

if (isTRUE(refresh_kanto)) {
  ids <- tibble(author_ID = sort(unique(na.omit(record_authors$asteri_id))))
  kanto_raw <- finto::get_kanto(ids) %>%
    distinct(author_ID, .keep_all = TRUE) %>%
    mutate(asteri_id = author_ID)   # priority_fields_kanto.R selects asteri_id
  arrow::write_parquet(kanto_raw, kanto_cache, compression = "zstd")
  message("Kanto refreshed and saved to ", kanto_cache, ". priority_fields_kanto.R reads ",
          "fennica_enriched.parquet from Allas (bucket root), so upload this file there ",
          "and rerun to use the new data.")
}

# ---- 3. Kanto lookup: one row per Asteri ID ------------------

dk <- df.kanto %>%
  mutate(asteri_id = asteri9(asteri_id)) %>%
  filter(!is.na(asteri_id)) %>%
  distinct(asteri_id, .keep_all = TRUE) %>%
  transmute(
    asteri_id,
    title          = title,
    language       = gsub("http://lexvo.org/id/iso639-3/", "", language),
    country        = country,
    field_activity = fieldOfActivityOfPerson,
    place          = placeAssociatedWithPerson,
    related_person = relatedPerson,
    related_person2 = relatedPersonOfPerson
  )

kh <- kanto_harmonized %>%
  # kanto_harmonized has the cleaned values: profession via polish_profession(),
  # birth/death = Kanto dates with MARC 100$d as fallback
  rename(any_of(c(author_name_kan = "author_name", birth = "from", death = "till"))) %>%
  select(-any_of(c("kanto_all", setdiff(names(dk), "asteri_id")))) %>%
  mutate(asteri_id = asteri9(asteri_id)) %>%
  filter(!is.na(asteri_id)) %>%
  distinct(asteri_id, .keep_all = TRUE)

kanto <- full_join(dk, kh, by = "asteri_id")

# ---- 4. author_database: one row per author ------------------

author_database <- record_authors %>%
  group_by(author_key) %>%
  summarise(
    asteri_id     = first_non_na(asteri_id),
    author_name   = most_common(author_name),
    name_variants = merge_unique(author_name),
    first_fen     = merge_unique(first_fen),
    last_fen      = merge_unique(last_fen),
    source        = merge_unique(sort(role)),
    n_records     = n_distinct(id),
    .groups = "drop"
  )

# Activity years from publication year of the author's records
if ("publication_year" %in% names(df.harmonized)) {
  pub <- df.harmonized %>%
    transmute(id = as.character(id), publication_year)
} else {
  tmp <- polish_years_008(df.orig$publication_time)
  pub <- tibble(id = as.character(df.orig$id),
                publication_year = tmp$publication_year)
}

pub <- pub %>%
  mutate(
    publication_year = suppressWarnings(as.numeric(publication_year)),
    publication_year = if_else(publication_year < 1200, NA_real_, publication_year)
  ) %>%
  filter(!is.na(publication_year)) %>%
  distinct(id, .keep_all = TRUE)

author_activity <- record_authors %>%
  distinct(id, author_key) %>%
  inner_join(pub, by = "id") %>%
  group_by(author_key) %>%
  summarise(
    first_publication_year = min(publication_year),
    last_publication_year  = max(publication_year),
    activity_span          = last_publication_year - first_publication_year + 1,
    .groups = "drop"
  )

author_database <- author_database %>%
  left_join(kanto, by = "asteri_id", na_matches = "never") %>%
  left_join(author_activity, by = "author_key")

for (v in c("first", "last", "gender", "birth", "death", "profession")) {
  if (!v %in% names(author_database)) author_database[[v]] <- NA_character_
}

author_database <- author_database %>%
  mutate(
    first = mapply(merge_unique, first, first_fen, USE.NAMES = FALSE),
    last  = mapply(merge_unique, last,  last_fen,  USE.NAMES = FALSE)
  ) %>%
  select(-first_fen, -last_fen)

# Gender: keep Kanto gender, fill only missing ones from first name
first_given <- str_trim(sub(";.*", "", author_database$first))
gender_name <- assign_gender(first_given)
gender_name <- trimws(sapply(strsplit(as.character(gender_name), "\\|"), `[`, 1))

# Organisations: company/association suffix as a separate word
is_org <- grepl(
  "(^|\\s)(ab|oy|oyj|ry)\\.?$|liitto|kirjat|kääntöpiiri|seura|yhdistys|tuote",
  tolower(author_database$author_name), perl = TRUE
)

author_database <- author_database %>%
  mutate(
    gender_source = case_when(
      is_org         ~ NA_character_,
      !is.na(gender) ~ "kanto",
      !is.na(gender_name) ~ "first_name",
      TRUE           ~ NA_character_
    ),
    gender = case_when(
      is_org         ~ NA_character_,
      !is.na(gender) ~ gender,
      TRUE           ~ gender_name
    ),
    is_organisation = is_org
  ) %>%
  arrange(author_name, asteri_id)

stopifnot(!anyDuplicated(author_database$author_key))

author_database_1809_1917 <- author_database %>%
  filter(
    !is.na(first_publication_year),
    last_publication_year  >= 1809,
    first_publication_year <= 1917
  )

# ---- 5. record-level fields -> df.harmonized -----------------

ra <- record_authors %>%
  left_join(
    author_database %>% select(author_key, gender, birth, death, profession),
    by = "author_key"
  ) %>%
  arrange(id, position)

record_fields <- ra %>%
  group_by(id) %>%
  summarise(
    n_authors             = n_distinct(author_key),
    author_keys           = paste_aligned(author_key),
    author_names_all      = paste_aligned(author_name),
    author_genders_all    = paste_aligned(gender),
    author_births_all     = paste_aligned(birth),
    author_professions_all = paste_aligned(profession),
    n_female_authors      = sum(tolower(gender) %in% female_values),
    n_authors_with_gender = sum(!is.na(gender)),
    author_key_100        = first_non_na(author_key[role == "100"]),
    author_name_db_100    = first_non_na(author_name[role == "100"]),
    author_gender_100     = first_non_na(gender[role == "100"]),
    author_birth_100      = first_non_na(birth[role == "100"]),
    author_death_100      = first_non_na(death[role == "100"]),
    author_profession_100 = first_non_na(profession[role == "100"]),
    .groups = "drop"
  )

n_before <- nrow(df.harmonized)
df.harmonized <- df.harmonized %>%
  mutate(id = as.character(id)) %>%
  select(-any_of(setdiff(names(record_fields), "id"))) %>%
  left_join(record_fields, by = "id")
stopifnot(nrow(df.harmonized) == n_before)

# ---- 6. write ------------------------------------------------

fwrite(author_database,           paste0(output.folder, "author_database.csv"),    sep = "\t")
fwrite(author_database_1809_1917, paste0(output.folder, "author_database_19.csv"), sep = "\t")
fwrite(record_authors,            paste0(output.folder, "record_authors.csv"),     sep = "\t")
arrow::write_parquet(author_database, paste0(output.folder, "author_database.parquet"),
                     compression = "zstd")

message(sprintf("authors.R: DONE (%d authors, %d records with authors)",
                nrow(author_database), nrow(record_fields)))