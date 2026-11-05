# in terminal nohup Rscript init.R > render.log 2>&1 &


library(devtools)
library(dplyr)
library(tidyr)
library(tm)
library(stringr)
library(knitr)
library(R.utils)
library(ggplot2)
library(Cairo)
library(purrr)
library(stringi)
library(parallel)
library(qdapRegex)
library(readxl)
library(arrow)
library(textutils)
library(data.table)
library(brms)
library(rnaturalearth)
library(sf)
library(countrycode)
library(scales)
library(viridis)


# Install latest version from Github
# install_github("fennicahub/fennica") # or
#devtools::load_all() # if you are working from the clone and modifying it
library(fennica)

# Load misc functions needed for harmonization
source("funcs.R")

# Define create the output folder
output.folder <- "output.tables/"
if (!file.exists(output.folder)) {
  dir.create(output.folder)
}

library(arrow)
library(dplyr)
library(stringr)

# NOTE:
# The priority fields dataset (priority_fields_062026.parquet) is generated
# through preprocessing scripts in the "field_picking" folder. The main script,
# pick_fields.py, extracts and structures MARC fields for downstream analysis.
# This script reads the prepared Parquet file and performs further cleaning
# and harmonisation. Comments were generated with AI assistance and validated
# by Julia Matveeva.

library(arrow)
library(dplyr)

url <- "https://a3s.fi/swift/v1/AUTH_3c0ccb602fa24298a6fe3ae224ca022f/fennica-container/priority_fields.parquet"



df.orig <- arrow::read_parquet(url)

 names(df.orig) <- c(
   "id", "leader", "field_008",
   "author_name", "author_date", "asteri_id",
   "language_041", "language_original",
   "title_uniform", "title", "title_remainder", "title_part_number",
   "publication_place", "publisher", "physical_dimensions", "physical_extent",
   "publication_frequency", "publication_dates", "signum", "signum2",
   "UDC", "UDC_aux", "unknown", "genre_655", "subject_650", "note_500",
   "unknown1", "unknown2", "unknown3"
 )
 df.orig <- df.orig[, !is.na(names(df.orig)), drop = FALSE]
 df.orig <- slice(df.orig, -(1:2))
 
 df.orig <- df.orig %>%
   filter(!if_all(everything(), ~ is.na(.) | trimws(as.character(.)) == "")) %>%
   distinct()

 #extract from leader-> type_of_record and bibliographic_level and add to data
 source("leader.R")
 
 #extract from 008 -> date_entered, publication_status, publication_time,
 source("008_field.R") 
 
 df.new <- df.orig %>%
  dplyr::select(
       id, leader, field_008,
       author_name, author_date, asteri_id, 
       title, title_remainder,title_part_number,
       language_041, language_original,
       publication_dates, signum, 
       UDC, UDC_aux, genre_655
     )
 arrow::write_parquet(df.new, "subset_raw_2024.parquet")
 
url <- "https://a3s.fi/swift/v1/AUTH_3c0ccb602fa24298a6fe3ae224ca022f/fennica-container/subset_raw_2024.parquet"

url <- "https://a3s.fi/swift/v1/AUTH_3c0ccb602fa24298a6fe3ae224ca022f/fennica-container/harmonized_fennica_subsets.csv"
names(arrow::read_parquet(url))
 
df.orig <- arrow::read_parquet(url)

#extract from leader-> type_of_record and bibliographic_level and add to data
source("leader.R")

#extract from 008 -> date_entered, publication_status, publication_time,
source("008_field.R")


# #initialize df.harmonized
df.harmonized <- data.frame(id = df.orig$id,
                            data_element = df.orig$data_element_008,
                            genre_008 = df.orig$converted_008_33,
                            record_type = df.orig$type_of_record,
                            biblio_level = df.orig$bibliographic_level,
                            publication_status = df.orig$publication_status)

field <- "author_name"
df.orig$author_name[df.orig$author_name == ""] <- NA
# Full author name (Last, First, Full)
author <- polish_author(df.orig[[field]], verbose = TRUE)


# Collect the results into a data.frame
df.tmp <- data.frame(id = df.orig$id, 
                     orig = df.orig$author_name,
                     author_name = author$full_name, 
                     first = author$first, 
                     last= author$last)

df.tmp$author_name[trimws(df.tmp$author_name) == ""] <- NA
df.tmp$author_name[trimws(df.tmp$author_name) == "NA"] <- NA
df.tmp$author_name[trimws(df.tmp$author_name) == "-"] <- NA

df.tmp$first[trimws(df.tmp$first) == ""] <- NA
df.tmp$first[trimws(df.tmp$first) == "-"] <- NA
df.tmp$first[trimws(df.tmp$first) == "NA"] <- NA


df.tmp$last[trimws(df.tmp$last) == ""] <- NA
df.tmp$last[trimws(df.tmp$last) == "-"] <- NA
df.tmp$last[trimws(df.tmp$last) == "NA"] <- NA
df.harmonized$author_name_100 <- df$author_name
df.harmonized$first_100 <- df$first
df.harmonized$last_100 <- df$author_name


field <- "author_date"

# Empty strings to NA
df.orig[[field]][df.orig[[field]] == ""] <- NA

# TODO make a tidy cleanup function to shorten the code here
df.tmp <- polish_author_years(df.orig[[field]], check = TRUE)

df.tmp <- df.tmp %>%
  dplyr::rename(
    author_birth = from,
    author_death = till
  ) %>%
  mutate(
    author_age = author_death - author_birth,
    
    # fix BCE→CE crossing (no year 0)
    author_age = ifelse(
      !is.na(author_birth) & !is.na(author_death) &
        author_birth < 0 & author_death > 0,
      author_age - 1,
      author_age
    ),
    
    # remove impossible / implausible ages
    author_age = ifelse(
      author_age < 10 | author_age > 110,
      NA,
      author_age
    ),
    
    # remove zero just in case
    author_age = na_if(author_age, 0)
  )         # Replace 0 age with NA

harm <- paste0(
  ifelse(is.na(df.tmp$author_birth), "", df.tmp$author_birth),
  "-",
  ifelse(is.na(df.tmp$author_death), "", df.tmp$author_death)
)
harm <- dplyr::na_if(trimws(harm), "")
harm <- dplyr::na_if(harm, "-")

# Add melinda id info as first column
df.tmp <- bind_cols(id = df.orig$id,
                    author_date = harm,
                    df.tmp)
rownames(df.tmp) <- NULL

df_date <- df.tmp

df.harmonized$author_birth <- df.tmp$author_birth
df.harmonized$author_death <- df.tmp$author_death
df.harmonized$author_age <- df.tmp$author_age

# Define the field to harmonize
field <- "language_041"

# Harmonize the raw data
out <- polish_languages(df.orig[[field]])
df.tmp <- out
# Reset the index to convert it into a single-index DataFrame
row.names(df.tmp) <- NULL

# Collect the results into a data.frame
df.tmp$id <- df.orig$id

df.tmp <- df.tmp %>%
  dplyr::rename(language = full_language_name)

df.harmonized$language <- df.tmp$full_language_name
df.harmonized$language_primary <- df.tmp$language_primary
df.harmonized$language_multi <- df.tmp$multiple


# Define the field to harmonize
field <- "language_original"

# Harmonize the raw data
out <- polish_languages(df.orig[[field]])
df.tmp <- out
# Reset the index to convert it into a single-index DataFrame
row.names(df.tmp) <- NULL

# Collect the results into a data.frame
df.tmp$id <- df.orig$id

df.tmp <- df.tmp %>%
  dplyr::rename(language = full_language_name)

df.harmonized$language_original <- df.tmp$full_language_name
df.harmonized$language_original_primary <- df.tmp$language_primary
df.harmonized$language_original_multi <- df.tmp$multiple
df.harmonized$lang_original_orig <- df.orig$language_original


field <- "publication_time"

#polish full data
tmp  <- polish_years_008(df.orig[[field]])

# Make data.frame
# Make sure if it called df_pubtime for publication_time, other fields have df.tmp 
# because publication_time field is sourced in other field processing files 
df_pubtime <- data.frame(id = df.orig$id,
                         original = tmp$original,
                         publication_year_from = tmp$from,
                         publication_year_till = tmp$till, 
                         publication_year = tmp$publication_year, 
                         publication_decade = tmp$decade)

df.harmonized$publication_year_from <- df_pubtime$publication_year_from 
df.harmonized$publication_year_till <- df_pubtime$publication_year_till
df.harmonized$publication_year <- df_pubtime$publication_year
df.harmonized$publication_decade <- df_pubtime$publication_decade

#Genre/form data or focus term (NR)

field <- "genre_655"

df.orig[[field]][df.orig[[field]] == ""] <- NA
df.orig[[field]][df.orig[[field]] == " "] <- NA

df.tmp <- polish_genre_655(df.orig[[field]])
df.tmp$id <- df.orig$id
df.tmp <- select(df.tmp, id, everything())


# Ensure the column is character
df.tmp$harmonized <- as.character(trimws(df.tmp$harmonized))
df.tmp$harmonized[df.tmp$harmonized == ""] <- NA

# Reset the index to convert it into a single-index DataFrame
row.names(df.tmp) <- NULL

df.harmonized$genre_655 <- df.tmp$harmonized


#080 - Universal Decimal Classification Number (R)

field <- "UDC"

# Harmonize the raw data
out <- polish_udk(df.orig[[field]])


df.tmp <- out$full
df.tmp$id <- df.orig$id
df.tmp$udk_aux <- polish_udk_aux(df.orig$UDC_aux)
df.tmp <- dplyr::select(df.tmp, id, everything())
df.tmp$id2 <- df.orig$other_system_id


df.tmp1 <- out$undetermined

# Reset the index to convert it into a single-index DataFrame
row.names(df.tmp) <- NULL
row.names(df.tmp1) <- NULL

df.harmonized$udk_orig <- df.orig$UDC 
df.harmonized$udk_harm <- df.tmp$cleaned
df.harmonized$udk_aux <- df.tmp$udk_aux
df.harmonized$udk <- df.tmp$converted
df.harmonized$udk_primary <- df.tmp$primary 
df.harmonized$udk_multi <- df.tmp$multi_udk



df.harmonized <- unique(df.harmonized)


# Clean the corresponding columns in the other dataframe (df.harmonized)
df.harmonized$signum <- gsub("\\s+", "", df.harmonized$signum)  # Remove all spaces
df.harmonized$id <- as.character(df.harmonized$id)  # Convert to character
df.harmonized$signum <- gsub("1972", "", df.harmonized$signum)
df.harmonized$signum <- gsub("[[:space:];-]", "",df.harmonized$signum)
df.harmonized$signum <- tolower(df.harmonized$signum)
df.harmonized$signum <- gsub(" ", "", df.harmonized$signum) 
df.harmonized$udk <- trimws(as.character(df.harmonized$udk)) 
df.harmonized$title <- gsub("/", "",df.harmonized$title)
df.harmonized$title <- trimws(as.character(df.harmonized$title))
df.harmonized <- df.harmonized %>%
  mutate(
    title_3 = case_when(
      !is.na(title) & !is.na(title_remainder) ~ str_trim(paste(title, title_remainder)),
      !is.na(title) ~ str_trim(title),
      !is.na(title_remainder) ~ str_trim(title_remainder),
      TRUE ~ NA_character_
    )
  )
df.harmonized$title_3 <- gsub("/", "",df.harmonized$title_3)
df.harmonized$title_3 <- trimws(as.character(df.harmonized$title_3))

#df.harmonized19 <- df.harmonized[df.harmonized$melinda_id %in% melindas_19,]

df.harmonized <- unique(df.harmonized)
# # Store the data
# data.file <- paste0(field, ".Rds")
# saveRDS(df.harmonized, file = data.file)
# #Load the RDS file
# df.harmonized <- readRDS(data.file)
# # Convert to CSV and store in the output.tables folder
# write.csv(df.harmonized,
#            file = "for_automated_subset_selection.csv",
#            row.names=FALSE,
#            quote = FALSE,
#        fileEncoding = "UTF-8")
##########################
#Apply criteria 



library(readr)
url <- "https://a3s.fi/swift/v1/AUTH_3c0ccb602fa24298a6fe3ae224ca022f/fennica-container/harmonized_fennica_subsets.csv"
df <- read_tsv(
  url,
  quote = "",
  show_col_types = FALSE
)

dim(df)

df.harmonized <- df
#1. 1809-1917
list <- df.harmonized %>% filter(publication_year >= 1809 & publication_year <= 1917)
list
#2. Books
# Start with filtering for "Language material"
list <- list %>%
  filter(record_type == "Language material")


list <- list %>%
  filter(biblio_level == "Monograph/Item")


#3. Finnish/Swedish
# Keep only rows where `language` contains "fin" or "swe", or is NA
list <- list[grepl("Finnish|Swedish", list$language) | is.na(list$language), ]


list <- list[
  sapply(strsplit(list$language, ";"), function(x) {
    langs <- trimws(x)
    all(langs %in% c("Finnish", "Swedish"))
  }) | is.na(list$language),
]

list <- list %>%
  filter(is.na(language_original))
list


#4. Genre

# Convert the signum column to lowercase for case-insensitive matching
kauno_rows <- grepl(
  "suom\\.\\s*kaunokirj\\.\\s*1|suom\\.\\s*kaunokirj\\.\\s*3|suom\\.\\s*kaunokirj\\.\\s*4|k\\.\\s*suom\\.\\s*kaunokirj\\.|k\\.\\s*suom\\.\\s*kaunokirj\\.\\s*1|k\\.\\s*suomal\\.\\s*kaunokirj\\.|\
k\\.\\s*suom\\.\\s*kaunok\\.|k\\.\\s*ruots\\.\\s*kaunok\\.|k\\.\\s*ruots\\.\\s*kaunokirj\\.|ruots\\.\\s*kaunokirj\\.\\s*1|\
ruots\\.\\s*kaunokirj\\.\\s*3|ruots\\.\\s*kaunokirj\\.\\s*4",
  tolower(list$signum)
)
# 
exclusion <- list %>%
     filter(kauno_rows)

# Identify rows where `udk` matches specific classification codes
udk_rows <- grepl("839\\.79|894\\.541", list$udk_orig)

# Identify rows where `udk` matches the values "Suomenkielinen kirjallisuus" or "Suomenruotsalainen kirjallisuus"
udk_value_rows <- grepl("Suomenkielinen kirjallisuus|Suomenruotsalainen kirjallisuus", list$udk)

# Apply fiction filtering, include rows that match kauno_rows, udk_rows, or the specific udk values
list <- list %>% 
  filter(
    (kauno_rows | udk_rows | udk_value_rows)  # Include kauno_rows, udk_rows, or udk_value_rows match
  )

genres_to_keep <- c("Kaunokirjallisuus", "Draama", "Esseet", "Romaanit", "Huumori, satiiri", 
                    "Novellit, kertomukset", "Runot", "Yhdistelmä", "Tuntematon", "Ei koodattu")

list <- list %>%
  filter(genre_008 %in% genres_to_keep | is.na(genre_008))

#5. Exclude children's literature and translations

list <- list %>%
  filter(
    !grepl("lasten|barn", signum, ignore.case = TRUE) &  
      !grepl("lasten|barn", udk, ignore.case = TRUE) &    
      !grepl("\\(024\\.7\\)", udk, ignore.case = TRUE) &  
      !grepl("\\(024\\.7\\)", udk_aux, ignore.case = TRUE) &  
      (!grepl("käännö", genre_655, ignore.case = TRUE) | is.na(genre_655)) &  # Keep NA values
      (!grepl("lasten|barn|child", genre_655, ignore.case = TRUE) | is.na(genre_655)) # Keep NA values
  )


list[list == ""] <- NA


# 6. Keep unique titles with the earliest publication_time


list <- list %>%
  group_by(title_2, author_name) %>%
  filter(publication_year == min(publication_year)) %>%
  distinct(title_2, author_name, .keep_all = TRUE) %>%
  arrange(publication_year)

# Count how many signums are empty
empty_signums <- is.na(list$signum) | list$signum == ""

# Count how many signums are empty
empty_count <- sum(empty_signums)

# Output the counts
empty_count

kauno_rows1 <- grepl(
  "suom\\.\\s*kaunokirj\\.\\s*1|suom\\.\\s*kaunokirj\\.\\s*3|suom\\.\\s*kaunokirj\\.\\s*4|k\\.\\s*suom\\.\\s*kaunokirj\\.|k\\.\\s*suom\\.\\s*kaunokirj\\.\\s*1|k\\.\\s*suomal\\.\\s*kaunokirj\\.|\
k\\.\\s*suom\\.\\s*kaunok\\.|k\\.\\s*ruots\\.\\s*kaunok\\.|k\\.\\s*ruots\\.\\s*kaunokirj\\.|ruots\\.\\s*kaunokirj\\.\\s*1|\
ruots\\.\\s*kaunokirj\\.\\s*3|ruots\\.\\s*kaunokirj\\.\\s*4",
  list$signum)

num_non_matching_kauno_rows <- sum(!kauno_rows1)

num_non_matching_kauno_rows

##################################################################################################

library(ggplot2)

# Create the data frame with ordered factors
data <- data.frame(
  Category = factor(c("Primary", "Primary", "Exclusion", "Exclusion", "Enrichment", "Enrichment"),
                    levels = c("Primary", "Exclusion", "Enrichment")),
  ListType = factor(c("Manual", "Automated", "Manual", "Automated", "Manual", "Automated"), 
                    levels = c("Manual", "Automated")),
  Count = c(9211, nrow(prim), 4468, nrow(exclusion), 2788, nrow(list))
)

# Create the horizontal grouped bar chart
pl <- ggplot(data, aes(x = Category, y = Count, fill = ListType)) +
  geom_bar(stat = "identity", position = position_dodge(width = 0.6), color = "black", width = 0.5) +
  geom_text(aes(label = Count), 
            position = position_dodge(width = 0.6), 
            hjust = 1.1, 
            size = 5.5) +
  scale_fill_manual(values = c("darkgray", "lightgray"), name = "") +
  labs(title = "",
       x = "Type of Criteria",
       y = "Number of Entries") +
  coord_flip() +  # Flips to horizontal bars
  theme_minimal(base_size = 15) +
  theme(legend.position = "right",
        axis.text = element_text(size = 14),
        axis.title = element_text(size = 16)) +
  expand_limits(y = max(data$Count) * 1.1)  # Room for text outside bars

pl

list$melinda_id <- as.character(list$melinda_id)
write.table(
  list,
  file = "automated_first_edition_gender.csv",
  sep = "\t",
  row.names = FALSE,
  quote = FALSE,
  fileEncoding = "UTF-8"
)

############analytics##############

list_count <- data.frame(decade = list$publication_decade, gender = list$gender)
list_count %>%
  count(decade, gender) %>%
  pivot_wider(
    names_from = gender,
    values_from = n,
    values_fill = 0
  ) %>%
  mutate(total = female + male)




tbl_with_total <- addmargins(table(list$gender, useNA = "ifany"))
tbl_with_total

library(dplyr)

female_1830 <- list %>%
  filter(gender == "female",
         publication_decade == 1830)

female_1840 <- list %>%
  filter(gender == "female",
         publication_decade == 1840)
############vizualize gender##################


# Filter your data to only include those genres
df_selected <- list %>%
  filter(
    !is.na(publication_decade),
    !is.na(gender),
    publication_decade >= 1800 & publication_decade <= 1920
  )

# Summarize counts by decade and genre
df_summary <- df_selected %>%
  group_by(publication_decade, gender) %>%
  summarise(n = n(), .groups = "drop")

ggplot(df_summary, aes(x = publication_decade,y = n, fill = gender)) +
  geom_col(position = "stack", width = 8) +  # width makes bars a bit narrower
  labs(x = "Publication Decade", y = "Gender count", fill = "Gender") +
  scale_fill_brewer(palette = "Set2") +
  scale_x_continuous(limits = c(1800, 1920),breaks = seq(1800, 1920, by = 10)) +
  theme_minimal()
