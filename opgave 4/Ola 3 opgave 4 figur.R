
# OLA3 - FIGURER TIL OPGAVE 4
# Kør hele opgave 4.1 først.

library(tidyverse)


# FIGUR 9 - INDIKATORENS STABILITET

figur9_data <- vores_stabilitet %>%
  select(metode, fjernet, placering) %>%
  rename(plac = placering)

figur9 <- ggplot(figur9_data,
                 aes(x = fjernet, y = plac, color = metode)) +
  geom_line(linewidth = 0.8) +
  geom_point(size = 1.5) +
  scale_y_reverse() +
  scale_color_manual(values = c(
    "Fra slut" = "#1f9bd1",
    "Fra start" = "grey40",
    "Begge ender" = "#9ecae1"
  )) +
  labs(
    title = "Min indikator holder sig i toppen, men falder, når årene efter 2020 fjernes",
    subtitle = "Placering af F4, F7, F9, F10 og F12, når kvartaler fjernes fra slut, start eller begge ender",
    x = "Antal fjernede kvartaler",
    y = "Placering (nr. 1 = højest R²)",
    color = NULL,
    caption = "Kilde: Danmarks Statistik (FORV1 og NKN1) og egne beregninger"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", size = 17,
                              margin = margin(b = 10)),
    plot.subtitle = element_text(size = 13,
                                 margin = margin(b = 25)),
    plot.caption = element_text(size = 11),
    legend.position = "bottom"
  )

figur9

ggsave("figur9_ola3.png", figur9,
       width = 12, height = 7, dpi = 200, bg = "white")


# FIGUR 10 - FEJL I TESTEN

foerste_kvt <- paste0(reg_data$aar[41], "K",
                      reg_data$kvartal[41])

figur10_data <- rmse4 %>%
  mutate(
    navn = ifelse(model == "vores",
                  "Min indikator (F4, F7, F9, F10, F12)",
                  ifelse(model == "streng",
                         "Streng test (valgt på ny hver gang)",
                         ifelse(model == "DI",
                                "DI's indikator",
                                ifelse(model == "DST",
                                       "DST's indikator",
                                       "Gennemsnit af fortiden"))))
  )

figur10_data$label <- format(
  round(figur10_data$rmse, 2),
  decimal.mark = ","
)

figur10_data$farve <- ifelse(
  figur10_data$model %in% c("vores", "streng"),
  "#1f9bd1", "grey60"
)

bedste_model <- figur10_data$navn[which.min(figur10_data$rmse)]

figur10 <- ggplot(figur10_data,
                  aes(x = reorder(navn, -rmse), y = rmse)) +
  geom_col(fill = figur10_data$farve, width = 0.6) +
  geom_text(aes(label = label), hjust = -0.15, size = 4) +
  coord_flip() +
  scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
  labs(
    title = paste0(bedste_model, " har den laveste fejl"),
    subtitle = paste0(
      "RMSE (procentpoint), når hvert kvartal fra ",
      foerste_kvt,
      " forudsiges kun ud fra kvartalerne før"
    ),
    x = NULL,
    y = "RMSE (procentpoint)",
    caption = "Kilde: Danmarks Statistik (FORV1 og NKN1) og egne beregninger"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", size = 17,
                              margin = margin(b = 10)),
    plot.subtitle = element_text(size = 13,
                                 margin = margin(b = 25)),
    plot.caption = element_text(size = 11)
  )

figur10

ggsave("figur10_ola3.png", figur10,
       width = 12, height = 6, dpi = 200, bg = "white")
