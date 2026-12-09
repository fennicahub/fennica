library(arrow)
library(dplyr)

url   <- "https://a3s.fi/swift/v1/AUTH_3c0ccb602fa24298a6fe3ae224ca022f/fennica-container/output.tables/harmonized_fennica.feather"
url19 <- "https://a3s.fi/swift/v1/AUTH_3c0ccb602fa24298a6fe3ae224ca022f/fennica-container/output.tables/harmonized_fennica19.feather"

df <- read_feather(url)


maarat <- df %>%
  filter(
    between(publication_year, 1800, 2026),
    record_type == "Language material",
    biblio_level == "Monograph/Item"
    # Ei genre_008-rajausta: kaikki luokat, myös "Ei koodattu".
  ) %>%
  mutate(
    vuosikymmen = floor(publication_year / 10) * 10,
    sukupuoli = case_when(
      author_gender_100 == "female" ~ "Nainen",
      author_gender_100 == "male" ~ "Mies",
      TRUE ~ "Tieto puuttuu / muu arvo"
    )
  ) %>%
  count(vuosikymmen, sukupuoli, name = "tietueita") %>%
  complete(
    vuosikymmen = seq(1800, 2020, by = 10),
    sukupuoli = c("Nainen", "Mies", "Tieto puuttuu / muu arvo"),
    fill = list(tietueita = 0L)
  )

print(maarat %>% pivot_wider(names_from = sukupuoli,
                             values_from = tietueita))

kuva <- ggplot(maarat, aes(x = vuosikymmen, y = tietueita,
                           colour = sukupuoli, group = sukupuoli)) +
  annotate("rect", xmin = 2018, xmax = 2027, ymin = 1, ymax = Inf,
           fill = "#e9edf3", alpha = 0.7) +
  geom_line(linewidth = 1.15) +
  geom_point(size = 1.7) +
  scale_color_manual(
    values = c("Nainen" = "#bc476a", "Mies" = "#245782",
               "Tieto puuttuu / muu arvo" = "#8c969c")
  ) +
  scale_x_continuous(breaks = seq(1800, 2020, by = 20),
                     limits = c(1799, 2027)) +
  scale_y_log10(
    limits = c(1, 1e5), breaks = c(1, 10, 100, 1000, 10000, 100000),
    labels = scales::label_number(big.mark = " ", decimal.mark = ",")
  ) +
  labs(
    title = "Päätekijän sukupuoli Fennican tietueissa 1800–2026",
    subtitle = "Kaikki 008/33-luokat · tekstimuotoiset monografiat",
    x = "Julkaisuvuosikymmen", y = "Bibliografisia tietueita (log10-asteikko)",
    colour = NULL,
    caption = paste(
      "2020-luku käsittää vuodet 2020–2026; vuosikymmen on kesken.",
      "Sukupuolitieto puuttuu monesta tietueesta, erityisesti varhaisilta vuosilta.",
      "Tietueiden määrät eivät ole ensipainosten tai yksilöllisten tekijöiden määriä.",
      sep = "\n"
    )
  ) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "bottom", plot.caption.position = "plot")

print(kuva)
ggsave("fennica_sukupuoli_vuosikymmenittain.png", kuva,
       width = 12, height = 7, dpi = 200)



luvut <- df %>%
  filter(
    between(publication_year, 1800, 2026),
    record_type == "Language material",
    biblio_level == "Monograph/Item"
  ) %>%
  mutate(
    vuosikymmen = floor(publication_year / 10) * 10,
    genre = if_else(is.na(genre_008), "008 puuttuu", genre_008),
    sukupuoli = case_when(
      author_gender_100 == "female" ~ "Nainen",
      author_gender_100 == "male" ~ "Mies",
      TRUE ~ "Tieto puuttuu / muu arvo"
    )
  ) %>%
  count(genre, vuosikymmen, sukupuoli, name = "tietueita")

# Järjestetään paneelit yleisimmästä harvinaisimpaan.
genrejarjestys <- luvut %>%
  group_by(genre) %>%
  summarise(yhteensa = sum(tietueita), .groups = "drop") %>%
  arrange(desc(yhteensa)) %>%
  pull(genre)

luvut <- luvut %>%
  mutate(genre = factor(genre, levels = genrejarjestys)) %>%
  complete(
    nesting(genre),
    vuosikymmen = seq(1800, 2020, by = 10),
    sukupuoli = c("Nainen", "Mies", "Tieto puuttuu / muu arvo"),
    fill = list(tietueita = 0L)
  )

print(luvut)

# Nollaa ei voi kuvata logaritmisella asteikolla. Nollat jätetään
# piirtämättä mutta säilytetään tulostetussa lukutaulukossa.
kuva <- ggplot(
  filter(luvut, tietueita > 0),
  aes(vuosikymmen, tietueita, colour = sukupuoli, group = sukupuoli)
) +
  annotate("rect", xmin = 2018, xmax = 2027, ymin = 1, ymax = Inf,
           fill = "#e9edf3", alpha = 0.7) +
  geom_line(linewidth = 0.75) +
  geom_point(size = 1.2) +
  facet_wrap(~genre, ncol = 4, scales = "free_y") +
  scale_color_manual(values = c(
    "Nainen" = "#bc476a", "Mies" = "#245782",
    "Tieto puuttuu / muu arvo" = "#8c969c"
  )) +
  scale_x_continuous(breaks = c(1800, 1850, 1900, 1950, 2000),
                     limits = c(1799, 2027)) +
  scale_y_log10(labels = scales::label_number(big.mark = " ")) +
  labs(
    title = "Päätekijän sukupuoli 008/33-luokittain, 1800–2026",
    subtitle = "Fennican tekstimuotoiset monografiat · jokaisessa paneelissa oma logaritminen y-asteikko",
    x = "Julkaisuvuosikymmen", y = "Bibliografisia tietueita (log10)",
    colour = NULL,
    caption = paste(
      "2020-luku kattaa vuodet 2020–2026 ja on kesken. Nollia ei esitetä logaritmisessa kuvassa.",
      "Harmaa viiva: puuttuva tai muu sukupuolitieto. Tietueiden määrä ei tarkoita ensipainosten tai eri tekijöiden määrää.",
      sep = "\n"
    )
  ) +
  theme_minimal(base_size = 11) +
  theme(
    legend.position = "bottom",
    panel.grid.minor = element_blank(),
    axis.text.x = element_text(angle = 45, hjust = 1),
    strip.text = element_text(face = "bold")
  )

print(kuva)
ggsave("fennica_008_genret_sukupuoli.png", kuva,
       width = 18, height = 16, dpi = 180)

# Samat luvut myös yksi genre kerrallaan, yksi PDF-sivu kutakin kohti.
pdf("fennica_008_genret_erilliset_kuvat.pdf", width = 11, height = 7)
for (g in genrejarjestys) {
  yksittainen <- ggplot(
    filter(luvut, genre == g, tietueita > 0),
    aes(vuosikymmen, tietueita, colour = sukupuoli, group = sukupuoli)
  ) +
    annotate("rect", xmin = 2018, xmax = 2027,
             ymin = 1, ymax = Inf, fill = "#e9edf3", alpha = 0.7) +
    geom_line(linewidth = 1.1) +
    geom_point(size = 2) +
    scale_color_manual(values = c(
      "Nainen" = "#bc476a", "Mies" = "#245782",
      "Tieto puuttuu / muu arvo" = "#8c969c"
    ), limits = c("Nainen", "Mies", "Tieto puuttuu / muu arvo"),
    drop = FALSE) +
    scale_x_continuous(breaks = seq(1800, 2020, by = 20),
                       limits = c(1799, 2027)) +
    scale_y_log10(labels = scales::label_number(big.mark = " ")) +
    labs(
      title = paste0("008/33: ", g),
      subtitle = "Päätekijän sukupuoli vuosikymmenittäin, 1800–2026",
      x = "Julkaisuvuosikymmen",
      y = "Bibliografisia tietueita (log10)",
      colour = NULL,
      caption = paste(
        "2020-luku on kesken. Nollia ei näytetä logaritmisella asteikolla.",
        "Tämä ei ole ensipainosten tai eri tekijöiden määrä."
      )
    ) +
    theme_minimal(base_size = 13) +
    theme(legend.position = "bottom", panel.grid.minor = element_blank())
  print(yksittainen)
}
dev.off()
