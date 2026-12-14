
# ===============================================================
# OLA3 - OPGAVE 3: FIGURER
# Kør opgave 3.1 og 3.2 først.
# ===============================================================

library(tidyverse)


# ===============================================================
# FIGUR 7 - LOGISTISK REGRESSION OG JULEHANDEL
# ===============================================================

# Beregn sandsynlighedskurven.

kurve <- data.frame(
  x = seq(min(jul$x), max(jul$x), length.out = 100)
)

kurve$p <- predict(
  model_jul,
  newdata = kurve,
  type = "response"
)

tekst_2026 <- paste0(
  "2026: ", round(sandsynlighed * 100), " %"
)


# Lav figur 7.

figur7 <- ggplot() +
  geom_hline(
    yintercept = 50,
    linetype = "dashed",
    color = "grey30"
  ) +
  geom_line(
    data = kurve,
    aes(x = x, y = p * 100),
    color = "#1f9bd1",
    linewidth = 1
  ) +
  geom_point(
    data = jul_kendt,
    aes(x = x, y = y * 100),
    color = "grey40",
    size = 2
  ) +
  annotate(
    "point",
    x = jul_2026$x,
    y = sandsynlighed * 100,
    color = "#1f9bd1",
    size = 4
  ) +
  annotate(
    "text",
    x = jul_2026$x,
    y = sandsynlighed * 100,
    label = tekst_2026,
    vjust = -1.2,
    size = 4
  ) +
  labs(
    title = paste0(
      "Grundmodellen giver ",
      round(sandsynlighed * 100),
      " % sandsynlighed for større julehandel i 2026"
    ),
    subtitle = "Kurve = modellens sandsynlighed. Grå punkter = faktiske år (100 = større, 0 = ikke større)",
    x = "DST's forbrugertillid i 3. kvartal (nettotal)",
    y = "Sandsynlighed for større julehandel (%)",
    caption = "Kilde: Danmarks Statistik (FORV1 og NKN1) og egne beregninger"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(
      face = "bold",
      size = 17,
      margin = margin(b = 10)
    ),
    plot.subtitle = element_text(
      size = 13,
      margin = margin(b = 25)
    ),
    plot.caption = element_text(size = 11)
  )

figur7

ggsave(
  "figur7_ola3.png",
  figur7,
  width = 12,
  height = 7,
  dpi = 200,
  bg = "white"
)


# ===============================================================
# FIGUR 8 - VALIDERING AF MODELLERNE
# ===============================================================

# Giv modellerne læsevenlige navne.

figur8_data <- maal %>%
  mutate(
    navn = case_when(
      model == "grund" ~ "Grundmodel (DST i 3. kvartal)",
      model == "alle_kv" ~ "Alle kvartaler",
      model == "aendring" ~ "Ændring i tilliden",
      model == "alle_kv_aend" ~ "Alle kvartaler + ændring",
      model == "graense" ~ "Grænse = andel ja",
      model == "oktober" ~ "Oktober",
      model == "lineaer" ~ "Lineær model",
      model == "gaet" ~ "Simpelt gæt"
    ),
    label = paste0(rigtige, " af ", nrow(test)),
    farve = case_when(
      model %in% c("gaet", "lineaer") ~ "grey60",
      model == "grund" ~ "#9ecae1",
      TRUE ~ "#1f9bd1"
    )
  )

figur8_data


# Lav figur 8.

figur8 <- ggplot(
  figur8_data,
  aes(x = reorder(navn, accuracy), y = accuracy)
) +
  geom_col(
    fill = figur8_data$farve,
    width = 0.6
  ) +
  geom_text(
    aes(label = label),
    hjust = -0.15,
    size = 4
  ) +
  coord_flip() +
  scale_y_continuous(
    limits = c(0, 110),
    breaks = seq(0, 100, 25)
  ) +
  labs(
    title = "Modellerne med ændring i tilliden rammer flest år i testen",
    subtitle = "Andel rigtige år, når 4. kvartal i hvert år 2010-2025 forudsiges kun ud fra tiden før",
    x = NULL,
    y = "Rigtige år (%)",
    caption = "Kilde: Danmarks Statistik (FORV1 og NKN1) og egne beregninger"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(
      face = "bold",
      size = 17,
      margin = margin(b = 10)
    ),
    plot.subtitle = element_text(
      size = 13,
      margin = margin(b = 25)
    ),
    plot.caption = element_text(size = 11)
  )

figur8

ggsave(
  "figur8_ola3.png",
  figur8,
  width = 12,
  height = 6,
  dpi = 200,
  bg = "white"
)


# ===============================================================
# VIS BEGGE FIGURER
# ===============================================================

figur7
figur8
