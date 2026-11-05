# # Download the csv file
url <- "https://a3s.fi/swift/v1/AUTH_3c0ccb602fa24298a6fe3ae224ca022f/fennica-container/output.tables/harmonized_fennica19.csv"
# 
# Read the CSV file, explicitly setting the first column to character
# Count the number of columns in the file
column_count <- ncol(read.csv(url, nrows = 1, sep = "\t"))
#Create colClasses with 'character' for the first column and 'default' for the rest
col_classes <- c("character", rep(NA, column_count - 1))

# Read the file with the specified colClasses
df  <- read.csv(url, header = TRUE, sep = "\t", quote = "", stringsAsFactors = FALSE, colClasses = col_classes)
field <- "gender"
# Only replace gender if it's currently NA
gender_100 <- assign_gender(as.character(df$first_100))
gender_700 <- assign_gender(as.character(df$first_700))
df$gender_100 <- gender_100
df$gender_700 <- gender_700
df$gender <- paste(df$gender_100, df$gender_700, sep = "|")
df$gender <- gsub("NA", "", df$gender)
df$gender <- gsub("^\\|+", "", df$gender)
df$gender <- gsub("\\|+$", "", df$gender)
df$gender <- trimws(df$gender)
df$gender_primary <- sub("\\|.*$", "", df$gender)
df$gender_primary <- trimws(df$gender_primary)
df$gender[df$gender == ""] <- NA
df$gender_primary[df$gender_primary == ""] <- NA

df_gender <- subset(df, select = c(melinda_id, data_element, genre_008, author_name_100, first_100, last_100, gender_100, 
                                   author_name_700, first_700, last_700, gender_700, gender, gender_primary, language_primary, publication_year, 
                                   publication_decade, publisher, signum, udk_primary))
df2 <- df

df1 <- df_gender 

df1 <- df1 %>%
  mutate(
    gender_primary = fct_na_value_to_level(gender_primary, NA),
    language = fct_na_value_to_level(language_primary, NA),
    publication_decade = as.factor(publication_decade),
    publication_year = as.factor(publication_year),
    genre_008 = as.factor(genre_008)
  )

tab_gender <- df1 %>%
  count(gender_primary, genre_008) %>%
  group_by(gender_primary) %>%
  mutate(prop = n / sum(n))

tab_lang <- df1 %>%
  count(language_primary, genre_008) %>%
  group_by(language_primary) %>%
  mutate(prop = n / sum(n))

tab_dec <- df1 %>%
  count(publication_decade, genre_008) %>%
  group_by(publication_decade) %>%
  mutate(prop = n / sum(n))

tab_year <- df1 %>%
  count(publication_year, genre_008) %>%
  group_by(publication_year) %>%
  mutate(prop = n / sum(n))


## Step 2

tab_gender_dec <- df1 %>%
  count(publication_decade, gender_primary, genre_008) %>%
  group_by(publication_decade, gender_primary) %>%
  mutate(prop = n / sum(n))

tab_lang_dec <- df1 %>%
  count(publication_decade, language_primary, genre_008) %>%
  group_by(publication_decade, language_primary) %>%
  mutate(prop = n / sum(n))

tab_gender_lang <- df1 %>%
  count(language_primary, gender_primary, genre_008) %>%
  group_by(language_primary, gender_primary) %>%
  mutate(prop = n / sum(n))

tab_full <- df1 %>%
  count(publication_decade, language_primary, gender_primary, genre_008) %>%
  group_by(publication_decade, language_primary, gender_primary) %>%
  mutate(prop = n / sum(n))

genre_target <- "Romaanit"
overall_gender <- df1 %>%
  mutate(is_target = genre_008 == genre_target) %>%
  group_by(gender_primary) %>%
  summarise(prop = mean(is_target, na.rm = TRUE))

within_dec <- df1 %>%
  mutate(is_target = genre_008 == genre_target) %>%
  group_by(publication_decade, gender_primary) %>%
  summarise(prop = mean(is_target, na.rm = TRUE))

within_lang <- df1 %>%
  mutate(is_target = genre_008 == genre_target) %>%
  group_by(language_primary, gender_primary) %>%
  summarise(prop = mean(is_target, na.rm = TRUE))


library(tidyr)

check_simpson <- within_dec %>%
  pivot_wider(names_from = gender_primary, values_from = prop) %>%
  mutate(direction = sign(female - male))

overall_dir <- overall_gender %>%
  pivot_wider(names_from = gender_primary, values_from = prop) %>%
  mutate(direction = sign(female - male)) %>%
  pull(direction)

check_simpson %>%
  ungroup() %>%
  summarise(prop_opposite = mean(direction != overall_dir, na.rm = TRUE))


################################
library(dplyr)
library(tidyr)
library(forcats)
library(ggplot2)
library(readr)
library(broom)

# ------------------------------------------------------------

# ------------------------------------------------------------
# 2. Prepare 1809-1917 data
# ------------------------------------------------------------

df3 <- df_gender %>%
  mutate(
    publication_year = suppressWarnings(as.numeric(publication_year)),
    publication_decade = suppressWarnings(as.numeric(publication_decade))
  ) %>%
  filter(
    publication_year >= 1809,
    publication_year <= 1917
  ) %>%
  mutate(
    gender_primary = as.character(gender_primary),
    language_primary = as.character(language_primary),
    genre_008 = as.character(genre_008)
  )

# For Simpson analysis: remove missing/unknown gender and missing genre
df_simpson <- df3 %>%
  filter(
    gender_primary %in% c("female", "male"),
    !is.na(genre_008),
    !is.na(publication_decade)
  )

# ------------------------------------------------------------
# 3. Choose target genre
# ------------------------------------------------------------

genre_target <- "Romaanit"

df_simpson <- df_simpson %>%
  mutate(
    is_target = genre_008 == genre_target,
    gender_primary = factor(gender_primary, levels = c("male", "female")),
    publication_decade = factor(publication_decade),
    language_primary = fct_na_value_to_level(
      factor(language_primary),
      "Unknown"
    )
  )

# ------------------------------------------------------------
# 4. Overall gender difference
# ------------------------------------------------------------

overall_gender <- df_simpson %>%
  group_by(gender_primary) %>%
  summarise(
    n = n(),
    prop = mean(is_target),
    .groups = "drop"
  )

overall_diff <- overall_gender %>%
  select(gender_primary, prop) %>%
  pivot_wider(
    names_from = gender_primary,
    values_from = prop
  ) %>%
  mutate(diff_female_minus_male = female - male)

overall_diff
#Within-decade Simpson check
within_dec <- df_simpson %>%
  group_by(publication_decade, gender_primary) %>%
  summarise(
    n = n(),
    prop = mean(is_target),
    .groups = "drop"
  )

within_dec_diff <- within_dec %>%
  select(publication_decade, gender_primary, prop, n) %>%
  pivot_wider(
    names_from = gender_primary,
    values_from = c(prop, n)
  ) %>%
  mutate(
    diff_female_minus_male = prop_female - prop_male,
    overall_diff = overall_diff$diff_female_minus_male,
    opposite_direction = sign(diff_female_minus_male) != sign(overall_diff),
    small_group = n_female < 10 | n_male < 10
  )

within_dec_diff
#Summary table
simpson_summary_decade <- within_dec_diff %>%
  summarise(
    genre = genre_target,
    overall_diff = first(overall_diff),
    n_decades = n(),
    n_opposite = sum(opposite_direction, na.rm = TRUE),
    prop_opposite = mean(opposite_direction, na.rm = TRUE),
    mean_within_decade_diff = mean(diff_female_minus_male, na.rm = TRUE)
  )

simpson_summary_decade
#Plot 1: overall difference vs within-decade differences
ggplot(
  within_dec_diff,
  aes(
    x = publication_decade,
    y = diff_female_minus_male,
    group = 1
  )
) +
  geom_hline(yintercept = 0, linetype = 2) +
  geom_hline(
    yintercept = overall_diff$diff_female_minus_male,
    linetype = 1
  ) +
  geom_line() +
  geom_point(aes(shape = small_group), size = 2.5) +
  labs(
    title = paste("Possible Simpson effect for", genre_target),
    subtitle = "Points show within-decade female minus male difference; horizontal line shows overall difference",
    x = "Publication decade",
    y = "Female - male probability",
    shape = "Small group size"
  ) +
  theme_bw()
#Plot 2: proportions by gender and decade
ggplot(
  within_dec,
  aes(
    x = publication_decade,
    y = prop,
    group = gender_primary,
    linetype = gender_primary
  )
) +
  geom_line() +
  geom_point() +
  labs(
    title = paste("Share of", genre_target, "by gender and decade"),
    x = "Publication decade",
    y = paste("Probability of", genre_target),
    linetype = "Gender"
  ) +
  theme_bw()
#Plot 3: composition plot

#This helps explain why Simpson’s paradox may happen.

gender_decade_composition <- df_simpson %>%
  count(publication_decade, gender_primary) %>%
  group_by(publication_decade) %>%
  mutate(prop = n / sum(n)) %>%
  ungroup()

ggplot(
  gender_decade_composition,
  aes(
    x = publication_decade,
    y = prop,
    fill = gender_primary
  )
) +
  geom_col(position = "fill") +
  labs(
    title = "Gender composition by decade",
    x = "Publication decade",
    y = "Share of records",
    fill = "Gender"
  ) +
  theme_bw()

glm(
  is_target ~ gender_primary + publication_decade,
  family = binomial,
  data = df_simpson
)

glm(
  is_target ~ gender_primary +
    publication_decade +
    language_primary,
  family = binomial,
  data = df_simpson
)

#Model-based check
model_unadjusted <- glm(
  is_target ~ gender_primary,
  data = df_simpson,
  family = binomial
)

model_decade <- glm(
  is_target ~ gender_primary + publication_decade,
  data = df_simpson,
  family = binomial
)

model_decade_language <- glm(
  is_target ~ gender_primary + publication_decade + language_primary,
  data = df_simpson,
  family = binomial
)

model_results <- bind_rows(
  purr::tidy(model_unadjusted, exponentiate = TRUE, conf.int = TRUE) %>%
    mutate(model = "Unadjusted"),
  purr::tidy(model_decade, exponentiate = TRUE, conf.int = TRUE) %>%
    mutate(model = "Adjusted for decade"),
  purr::tidy(model_decade_language, exponentiate = TRUE, conf.int = TRUE) %>%
    mutate(model = "Adjusted for decade + language")
) %>%
  filter(term == "gender_primaryfemale") %>%
  select(model, term, estimate, conf.low, conf.high, p.value)

model_results

decade_novels <- df_simpson %>%
  group_by(publication_decade) %>%
  summarise(
    novel_share = mean(is_target)
  )

ggplot(decade_novels,
       aes(publication_decade,
           novel_share,
           group = 1)) +
  geom_line() +
  geom_point() +
  theme_bw() +
  labs(
    x = "Decade",
    y = "Share of novels"
  )





library(dplyr)
library(tidyr)
library(forcats)
library(broom)
library(purrr)

genres_core <- c(
  "Romaanit",
  "Runot",
  "Novellit, kertomukset",
  "Draama"
)

df_simpson_base <- df3 %>%
  filter(
    gender_primary %in% c("female", "male"),
    !is.na(genre_008),
    !is.na(publication_decade)
  ) %>%
  mutate(
    gender_primary = factor(gender_primary, levels = c("male", "female")),
    publication_decade = factor(publication_decade),
    language_primary = fct_na_value_to_level(
      factor(language_primary),
      "Unknown"
    )
  )

run_genre_model <- function(target_genre) {
  
  df_tmp <- df_simpson_base %>%
    mutate(is_target = genre_008 == target_genre)
  
  model <- glm(
    is_target ~ gender_primary +
      publication_decade +
      language_primary,
    family = binomial,
    data = df_tmp
  )
  
  broom::tidy(model) %>%
    filter(term == "gender_primaryfemale") %>%
    mutate(
      genre = target_genre,
      odds_ratio = exp(estimate),
      conf_low = exp(estimate - 1.96 * std.error),
      conf_high = exp(estimate + 1.96 * std.error)
    ) %>%
    select(
      genre,
      estimate,
      std.error,
      statistic,
      p.value,
      odds_ratio,
      conf_low,
      conf_high
    )
}

genre_model_results <- map_dfr(
  genres_core,
  run_genre_model
)

genre_model_results

genre_model_results_clean <- genre_model_results %>%
  mutate(
    estimate = round(estimate, 3),
    odds_ratio = round(odds_ratio, 2),
    conf_low = round(conf_low, 2),
    conf_high = round(conf_high, 2),
    p.value = signif(p.value, 3)
  )

genre_model_results_clean

genre_model_results_clean %>%
  mutate(
    interpretation = case_when(
      odds_ratio > 1 ~ "women higher than men",
      odds_ratio < 1 ~ "women lower than men",
      TRUE ~ "no difference"
    )
  )


#And for Simpson-style decade summaries for all genres:

check_simpson_genre <- function(target_genre) {
  
  df_tmp <- df_simpson_base %>%
    mutate(is_target = genre_008 == target_genre)
  
  overall_diff <- df_tmp %>%
    group_by(gender_primary) %>%
    summarise(
      prop = mean(is_target),
      .groups = "drop"
    ) %>%
    pivot_wider(
      names_from = gender_primary,
      values_from = prop
    ) %>%
    mutate(diff_female_minus_male = female - male) %>%
    pull(diff_female_minus_male)
  
  df_tmp %>%
    group_by(publication_decade, gender_primary) %>%
    summarise(
      n = n(),
      prop = mean(is_target),
      .groups = "drop"
    ) %>%
    pivot_wider(
      names_from = gender_primary,
      values_from = c(prop, n)
    ) %>%
    mutate(
      genre = target_genre,
      diff_female_minus_male = prop_female - prop_male,
      overall_diff = overall_diff,
      opposite_direction =
        sign(diff_female_minus_male) != sign(overall_diff),
      small_group = n_female < 10 | n_male < 10
    )
}



simpson_all_genres <- map_dfr(
  genres_core,
  check_simpson_genre
)

simpson_summary_all <- simpson_all_genres %>%
  group_by(genre) %>%
  summarise(
    overall_diff = first(overall_diff),
    n_decades = n(),
    n_opposite = sum(opposite_direction, na.rm = TRUE),
    prop_opposite = mean(opposite_direction, na.rm = TRUE),
    mean_within_decade_diff = mean(diff_female_minus_male, na.rm = TRUE),
    n_small_groups = sum(small_group, na.rm = TRUE),
    .groups = "drop"
  )

simpson_summary_all

library(ggplot2)

plot_df <- genre_model_results %>%
  mutate(
    genre = factor(
      genre,
      levels = c(
        "Novellit, kertomukset",
        "Romaanit",
        "Draama",
        "Runot"
      )
    )
  )

ggplot(plot_df,
       aes(x = genre, y = odds_ratio)) +
  geom_hline(yintercept = 1, linetype = "dashed") +
  geom_point(size = 3) +
  geom_errorbar(
    aes(ymin = conf_low,
        ymax = conf_high),
    width = 0.15
  ) +
  coord_flip() +
  labs(
    title = "Gender effect after controlling for decade and language",
    x = NULL,
    y = "Odds ratio (female vs male)"
  ) +
  theme_minimal()


simpson_all_genres %>%
  filter(genre == "Runot") %>%
  select(
    publication_decade,
    diff_female_minus_male,
    n_female,
    n_male,
    opposite_direction
  )
df_simpson %>%
  group_by(publication_decade, gender_primary) %>%
  summarise(
    prop = mean(genre_008 == "Romaanit"),
    .groups = "drop"
  )
df_simpson %>%
  group_by(publication_decade, gender_primary) %>%
  summarise(
    prop = mean(genre_008 == "Runot"),
    .groups = "drop"
  )
simpson_summary_all %>%
  ggplot(
    aes(
      x = reorder(genre, prop_opposite),
      y = prop_opposite
    )
  ) +
  geom_col() +
  coord_flip() +
  labs(
    title = "Evidence for Simpson-type reversals by genre",
    x = NULL,
    y = "Proportion of decades with opposite direction"
  ) +
  theme_minimal()


plot_paradox_decade <- function(target_genre) {
  
  overall_diff <- df_simpson %>%
    mutate(is_target = genre_008 == target_genre) %>%
    group_by(gender_primary) %>%
    summarise(prop = mean(is_target), .groups = "drop") %>%
    pivot_wider(names_from = gender_primary, values_from = prop) %>%
    mutate(diff = female - male) %>%
    pull(diff)
  
  plot_df <- df_simpson %>%
    mutate(is_target = genre_008 == target_genre) %>%
    group_by(publication_decade, gender_primary) %>%
    summarise(
      prop = mean(is_target),
      n = n(),
      .groups = "drop"
    ) %>%
    pivot_wider(
      names_from = gender_primary,
      values_from = c(prop, n)
    ) %>%
    mutate(
      diff = prop_female - prop_male,
      small_group = n_female < 50
    )
  
  ggplot(plot_df,
         aes(x = publication_decade,
             y = diff,
             group = 1)) +
    geom_hline(yintercept = 0,
               linetype = "dashed") +
    geom_hline(yintercept = overall_diff,
               colour = "red") +
    geom_line() +
    geom_point(aes(shape = small_group),
               size = 3) +
    labs(
      title = paste(target_genre, "- decade paradox check"),
      x = "Decade",
      y = "Female - male proportion"
    ) +
    theme_minimal()
}
plot_paradox_decade("Romaanit")
plot_paradox_decade("Runot")
plot_paradox_decade("Novellit, kertomukset")
plot_paradox_decade("Draama")

plot_paradox_language <- function(target_genre) {
  
  overall_diff <- df_simpson %>%
    filter(language_primary %in% c("Finnish", "Swedish")) %>%
    mutate(is_target = genre_008 == target_genre) %>%
    group_by(gender_primary) %>%
    summarise(prop = mean(is_target), .groups = "drop") %>%
    pivot_wider(names_from = gender_primary, values_from = prop) %>%
    mutate(diff = female - male) %>%
    pull(diff)
  
  plot_df <- df_simpson %>%
    filter(language_primary %in% c("Finnish", "Swedish")) %>%
    mutate(is_target = genre_008 == target_genre) %>%
    group_by(language_primary, gender_primary) %>%
    summarise(
      prop = mean(is_target),
      n = n(),
      .groups = "drop"
    ) %>%
    pivot_wider(
      names_from = gender_primary,
      values_from = c(prop, n)
    ) %>%
    mutate(
      diff = prop_female - prop_male
    )
  
  ggplot(plot_df,
         aes(
           x = language_primary,
           y = diff
         )) +
    geom_hline(yintercept = 0,
               linetype = "dashed") +
    geom_hline(yintercept = overall_diff,
               colour = "red") +
    geom_point(size = 4) +
    labs(
      title = paste(target_genre, "- language paradox check"),
      x = NULL,
      y = "Female - male proportion"
    ) +
    theme_minimal()
}

plot_paradox_language("Romaanit")
plot_paradox_language("Runot")
plot_paradox_language("Novellit, kertomukset")
plot_paradox_language("Draama")