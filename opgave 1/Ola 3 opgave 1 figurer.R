
# OLA3 - OPGAVE 1: FIGURER OG TABELLER
# Kør opgave 1.1 til 1.5 først.

library(tidyverse)


# ===============================================================
# FIGUR 1 - KVARTALSGENNEMSNIT FOR DE 11 SPØRGSMÅL
# ===============================================================

figur1_tabel <- forv1_kvt %>%
  select(aar, kvartal, all_of(spm_navne)) %>%
  mutate(across(all_of(spm_navne), ~ round(.x, 1))) %>%
  head(5)

View(figur1_tabel)


# ===============================================================
# FIGUR 2 - EKSEMPLER PÅ KOMBINATIONSALGORITMEN
# ===============================================================

figur2_tabel <- indikatorer[1:5, c(
  "F2",
  "F2, F3",
  "F2, F3, F4",
  "F2, F3, F4, F5, F9"
)]

round(figur2_tabel, 1)

View(round(figur2_tabel, 1))


# ===============================================================
# FIGUR 3 - SAMMENLIGNING MED DI OG DST
# ===============================================================

figur3_tabel <- resultat %>%
  filter(spm %in% c(bedste, di, dst)) %>%
  mutate(
    r2 = round(r2 * 100, 1),
    korrelation = round(sqrt(r2 / 100), 2)
  )

View(figur3_tabel)


# ===============================================================
# FIGUR 4 - DE FEM BEDSTE KOMBINATIONER
# ===============================================================

figur4_tabel <- resultat %>%
  head(5) %>%
  mutate(r2 = round(r2 * 100, 1))

View(figur4_tabel)


# ===============================================================
# FIGUR 5 - HYPPIGHED BLANDT DE 100 BEDSTE KOMBINATIONER
# ===============================================================

# Beskrivelser af de 11 spørgsmål.

korte_tekster <- c(
  F2  = "F2 Familiens økonomi, seneste år",
  F3  = "F3 Familiens økonomi om et år",
  F4  = "F4 Danmarks økonomi, seneste år",
  F5  = "F5 Danmarks økonomi om et år",
  F6  = "F6 Priser, seneste år (vendt)",
  F7  = "F7 Priser om et år",
  F8  = "F8 Arbejdsløshed om et år (vendt)",
  F9  = "F9 Godt tidspunkt for større køb",
  F10 = "F10 Planer om større køb",
  F12 = "F12 Kan spare op næste år",
  F13 = "F13 Familiens økonomi lige nu"
)

figur5_data <- hyppighed %>%
  mutate(beskrivelse = korte_tekster[spm])

# Mikro- og makrospørgsmålenes andel af forekomsterne.

pct_mikro <- fordeling %>%
  filter(type == "Mikro") %>%
  pull(procent)

pct_makro <- fordeling %>%
  filter(type == "Makro") %>%
  pull(procent)

# Tegn figuren.

figur5 <- ggplot(figur5_data,
                 aes(x = reorder(beskrivelse, antal),
                     y = antal,
                     fill = type)) +
  geom_col(width = 0.7) +
  geom_text(aes(label = paste0(antal, " %")),
            hjust = -0.2, size = 4) +
  coord_flip() +
  scale_y_continuous(
    limits = c(0, 115),
    breaks = seq(0, 100, 20)
  ) +
  scale_fill_manual(
    values = c("Mikro" = "steelblue",
               "Makro" = "grey70"),
    breaks = c("Mikro", "Makro"),
    labels = c(
      paste0("Mikro i alt: ",
             format(pct_mikro, decimal.mark = ","),
             " % af forekomsterne"),
      paste0("Makro i alt: ",
             format(pct_makro, decimal.mark = ","),
             " % af forekomsterne")
    )
  ) +
  labs(
    title = "Prisforventninger (F7) er med i alle 100 bedste kombinationer",
    subtitle = "Fordeling af mikro- og makroøkonomiske spørgsmål | 2000K1–2026K3",
    x = NULL,
    y = "Andel af de 100 bedste kombinationer (%)",
    fill = NULL,
    caption = "Kilde: Danmarks Statistik (FORV1 og NKN1) og egne beregninger"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(
      face = "bold", size = 17,
      margin = margin(b = 10)
    ),
    plot.subtitle = element_text(
      size = 13, margin = margin(b = 25)
    ),
    plot.caption = element_text(
      size = 11, hjust = 0,
      margin = margin(t = 20)
    ),
    axis.text.y = element_text(size = 11),
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank(),
    legend.position = "bottom",
    legend.text = element_text(size = 11),
    plot.margin = margin(20, 25, 20, 20)
  )

figur5

ggsave("figur5_top100.png", figur5,
       width = 13, height = 8,
       dpi = 300, bg = "white")


# ===============================================================
# FIGUR 6 - SAMMENLIGNING AF DE FEM INDIKATORER
# ===============================================================

figur6_tabel <- resultat %>%
  filter(spm %in% c(bedste, valgt_tekst,
                    bedste_mikro, di, dst))

# Beregn andelen af mikrospørgsmål.

figur6_tabel$andel_mikro <- 0

for (i in 1:nrow(figur6_tabel)) {
  
  spm <- strsplit(figur6_tabel$spm[i], ", ")[[1]]
  
  figur6_tabel$andel_mikro[i] <-
    mean(spm %in% mikro) * 100
}

figur6_tabel <- figur6_tabel %>%
  mutate(
    r2 = round(r2 * 100, 1),
    andel_mikro = round(andel_mikro, 1)
  )

View(figur6_tabel)


# ===============================================================
# FIGUR 7 - FORKLARINGSGRAD FOR DE FEM INDIKATORER
# ===============================================================

r2_bedste <- resultat$r2[1]

r2_valgt <- resultat$r2[
  resultat$spm == valgt_tekst
]

r2_mikro <- resultat_mikro$r2[1]

r2_di <- resultat$r2[
  resultat$spm == di
]

r2_dst <- resultat$r2[
  resultat$spm == dst
]

figur1_data <- data.frame(
  indikator = c(
    paste0("Bedste (", bedste, ")"),
    paste0("Valgt (", valgt_tekst, ")"),
    paste0("Bedste mikro (", bedste_mikro, ")"),
    "DI (F2, F4, F9, F10)",
    "DST (F2, F3, F4, F5, F9)"
  ),
  r2 = c(r2_bedste, r2_valgt,
         r2_mikro, r2_di, r2_dst) * 100
)

figur1_data$r2_afrundet <- round(figur1_data$r2, 1)

figur1_data$label <- paste0(
  format(figur1_data$r2_afrundet, decimal.mark = ","),
  " %"
)

figur1 <- ggplot(figur1_data,
                 aes(x = reorder(indikator, r2),
                     y = r2)) +
  geom_col(
    fill = c("#1f9bd1", "#1f9bd1",
             "#9ecae1", "grey60", "grey60"),
    width = 0.7
  ) +
  geom_text(aes(label = label),
            hjust = -0.15, size = 4) +
  coord_flip() +
  scale_y_continuous(
    expand = expansion(mult = c(0, 0.15))
  ) +
  labs(
    title = "Vores indikator forklarer forbruget bedre end både DI og DST",
    subtitle = paste0(
      "Forklaringsgrad (R²) for årlig realvækst i husholdningernes forbrug, 2000K1–",
      tail(reg_data$aar, 1),
      "K",
      tail(reg_data$kvartal, 1)
    ),
    x = NULL,
    y = "R² (%)",
    caption = "Kilde: Danmarks Statistik (FORV1 og NKN1) og egne beregninger"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(
      face = "bold", size = 17,
      margin = margin(b = 10)
    ),
    plot.subtitle = element_text(
      size = 13, margin = margin(b = 25)
    ),
    plot.caption = element_text(size = 11)
  )

figur1

ggsave("figur1_ola3.png", figur1,
       width = 12, height = 6,
       dpi = 200, bg = "white")


# ===============================================================
# FIGUR 8 - FAKTISK FORBRUGSVÆKST OG PROGNOSE
# ===============================================================

reg_data$model <- fitted(model_valgt)

reg_data$x <- reg_data$aar +
  (reg_data$kvartal - 1) / 4

ny_figur <- cbind(
  ny %>% select(aar, kvartal),
  prognose
) %>%
  mutate(x = aar + (kvartal - 1) / 4)

figur3 <- ggplot(reg_data, aes(x = x)) +
  geom_hline(yintercept = 0, color = "grey70") +
  geom_line(
    aes(y = vaekst, color = "Faktisk vækst"),
    linewidth = 0.6
  ) +
  geom_line(
    aes(y = model, color = "Modellen"),
    linewidth = 0.6
  ) +
  geom_errorbar(
    data = ny_figur,
    aes(ymin = lwr, ymax = upr),
    width = 0.3, color = "#1f9bd1"
  ) +
  geom_point(
    data = ny_figur,
    aes(y = fit),
    color = "#1f9bd1", size = 2
  ) +
  scale_color_manual(
    values = c(
      "Faktisk vækst" = "grey40",
      "Modellen" = "#1f9bd1"
    )
  ) +
  scale_x_continuous(
    breaks = seq(2000, 2026, 2)
  ) +
  labs(
    title = "Indikatoren følger forbrugets udsving, men rammer ikke de største chok",
    subtitle = "Årlig realvækst i husholdningernes forbrug og modellens værdier. Punkt = prognose med 95 %-interval",
    x = "Årstal",
    y = "Årlig realvækst (%)",
    color = NULL,
    caption = "Kilde: Danmarks Statistik (FORV1 og NKN1) og egne beregninger"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(
      face = "bold", size = 17,
      margin = margin(b = 10)
    ),
    plot.subtitle = element_text(
      size = 13, margin = margin(b = 25)
    ),
    plot.caption = element_text(size = 11),
    legend.position = "bottom"
  )

figur3

ggsave("figur3_ola3.png", figur3,
       width = 12, height = 7,
       dpi = 200, bg = "white")




# ===============================================================
# FIGUR 9 - BETYDNINGEN AF F7 FØR OG EFTER 2016
# ===============================================================


# 1. BEREGN INDIKATOREN UDEN F7

reg_data <- reg_data %>%
  mutate(uden_F7 = (F4 + F9 + F10 + F12) / 4)


# 2. OPDEL DATA I TO PERIODER

foer <- reg_data %>%
  filter(aar < 2016 | (aar == 2016 & kvartal <= 2))

efter <- reg_data %>%
  filter(aar > 2016 | (aar == 2016 & kvartal > 2))


# 3. REGRESSION FØR 2016K3

foer_med <- lm(vaekst ~ indikator, data = foer)

foer_uden <- lm(vaekst ~ uden_F7, data = foer)


# 4. REGRESSION FRA 2016K3

efter_med <- lm(vaekst ~ indikator, data = efter)

efter_uden <- lm(vaekst ~ uden_F7, data = efter)


# 5. BEREGN FORKLARINGSGRADERNE

figur9_data <- data.frame(
  periode = c("Før 2016", "Før 2016",
              "Efter 2016", "Efter 2016"),
  
  type = c("Med F7", "Uden F7",
           "Med F7", "Uden F7"),
  
  r2 = c(
    summary(foer_med)$r.squared,
    summary(foer_uden)$r.squared,
    summary(efter_med)$r.squared,
    summary(efter_uden)$r.squared
  ) * 100
)

figur9_data


# 6. BEREGN FORSKELLEN MED OG UDEN F7

forskel_foer <- (summary(foer_med)$r.squared -
                   summary(foer_uden)$r.squared) * 100

forskel_efter <- (summary(efter_med)$r.squared -
                    summary(efter_uden)$r.squared) * 100

round(forskel_foer, 2)

round(forskel_efter, 2)


# 7. KORRELATION MELLEM F7 OG FORBRUGSVÆKSTEN

cor(foer$F7, foer$vaekst)

cor(efter$F7, efter$vaekst)


# 8. DI'S FORKLARINGSGRAD I DEN OPRINDELIGE PERIODE

foer <- foer %>%
  mutate(DI = (F2 + F4 + F9 + F10) / 4)

model_di_foer <- lm(vaekst ~ DI, data = foer)

summary(model_di_foer)$r.squared * 100


# 9. KLARGØR FIGUREN

figur9_data <- figur9_data %>%
  mutate(
    periode = factor(
      periode,
      levels = c("Før 2016", "Efter 2016")
    ),
    label = paste0(
      format(round(r2, 1),
             nsmall = 1,
             decimal.mark = ","),
      " %"
    )
  )


# 10. TEGN FIGUREN

figur9 <- ggplot(figur9_data,
                 aes(x = periode, y = r2, fill = type)) +
  
  geom_col(
    position = position_dodge(width = 0.8),
    width = 0.7
  ) +
  
  geom_text(
    aes(label = label),
    position = position_dodge(width = 0.8),
    vjust = -0.5,
    size = 4.5
  ) +
  
  scale_fill_manual(
    values = c(
      "Med F7" = "steelblue",
      "Uden F7" = "grey65"
    ),
    labels = c(
      "Med F7 (priser om et år)",
      "Uden F7"
    )
  ) +
  
  scale_x_discrete(
    labels = c(
      "Før 2016" = "Første periode\n(2000K1–2016K2)",
      "Efter 2016" = "Anden periode\n(2016K3–2026K3)"
    )
  ) +
  
  scale_y_continuous(
    limits = c(0, 70),
    breaks = seq(0, 70, 10)
  ) +
  
  labs(
    title = "Prisforventninger (F7) styrker især indikatorens forklaringsgrad efter 2016",
    subtitle = "Sammenligning af vores indikator med og uden F7",
    x = "Periode",
    y = "Forklaringsgrad, R² (%)",
    fill = NULL,
    caption = "Kilde: Danmarks Statistik (FORV1 og NKN1) og egne beregninger"
  ) +
  
  theme_minimal(base_size = 12) +
  
  theme(
    plot.title = element_text(
      face = "bold", size = 17,
      margin = margin(b = 10)
    ),
    plot.subtitle = element_text(
      size = 13, margin = margin(b = 20)
    ),
    plot.caption = element_text(
      size = 11, hjust = 0
    ),
    legend.position = "top",
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank()
  )

figur9


# 11. GEM FIGUREN

ggsave("figur9_F7.png", figur9,
       width = 12, height = 7,
       dpi = 300, bg = "white")

