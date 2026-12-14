
# ===============================================================
# OLA3 - OPGAVE 2: FIGURER
# Kør opgave 1.1 til 2.4 først.
# ===============================================================

library(tidyverse)
library(pls)


# ===============================================================
# FIGUR 1 - KORRELATIONSMATRIX
# ===============================================================

raekkefoelge <- c(
  "F2", "F3", "F4", "F5", "F9", "F6",
  "F7", "F8", "F10", "F12", "F13"
)

kor_data <- as.data.frame(as.table(kor))

names(kor_data) <- c("spm1", "spm2", "korrelation")

kor_data <- kor_data %>%
  filter(spm1 != spm2) %>%
  mutate(
    spm1 = factor(spm1, levels = raekkefoelge),
    spm2 = factor(spm2, levels = rev(raekkefoelge)),
    label = format(round(korrelation, 2),
                   nsmall = 2, decimal.mark = ",")
  )

figur_pca1 <- ggplot(
  kor_data,
  aes(x = spm1, y = spm2, fill = korrelation)
) +
  geom_tile(color = "white") +
  geom_text(aes(label = label), size = 4) +
  scale_fill_gradient2(
    low = "grey40",
    mid = "white",
    high = "steelblue",
    midpoint = 0,
    limits = c(-1, 1)
  ) +
  scale_x_discrete(position = "top") +
  coord_fixed() +
  labs(
    title = "Spørgsmålene ligner hinanden meget, mens F7 skiller sig ud",
    subtitle = "Korrelation mellem de 11 spørgsmål, 2000K1–2026K3",
    x = NULL,
    y = NULL,
    fill = "Korrelation",
    caption = "Kilde: Danmarks Statistik (FORV1) og egne beregninger. F6 og F8 er vendt."
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", size = 17),
    plot.subtitle = element_text(size = 13, margin = margin(b = 20)),
    panel.grid = element_blank(),
    plot.caption = element_text(hjust = 0, size = 11)
  )

figur_pca1

ggsave("figur_pca1_korrelation.png", figur_pca1,
       width = 13, height = 8, dpi = 300, bg = "white")


# Nøgletal til præsentationen

kor["F2", "F3"]

kor["F12", "F13"]

range(kor["F7", spm_navne[spm_navne != "F7"]])

sum(koef_tabel$signifikant)

koef_tabel %>% filter(signifikant)


# ===============================================================
# FIGUR 2 - SAMMENLIGNING AF FORKLARINGSGRADER
# ===============================================================

# Indikator med lige vægt for alle 11 spørgsmål.

reg_data$lige_vaegt <- rowMeans(
  reg_data %>% select(all_of(spm_navne))
)

model_lige <- lm(vaekst ~ lige_vaegt, data = reg_data)

summary(model_lige)$r.squared * 100


# Saml modellernes forklaringsgrader.

figur_pca2_data <- data.frame(
  model = c(
    "Alle 11 i én regression",
    "Vores indikator",
    "PLS, 1 komponent",
    "Lige vægt, alle 11",
    "PCR, 1 komponent"
  ),
  r2 = c(
    summary(multi)$r.squared * 100,
    summary(model_valgt)$r.squared * 100,
    r2_pls1,
    summary(model_lige)$r.squared * 100,
    komp$r2_alene[1]
  ),
  metode = c(
    "Med forbruget",
    "Med forbruget",
    "Med forbruget",
    "Uden forbruget",
    "Uden forbruget"
  )
)

figur_pca2_data <- figur_pca2_data %>%
  mutate(
    label = paste0(
      format(round(r2, 1), nsmall = 1, decimal.mark = ","),
      " %"
    )
  )

figur_pca2_data


# Lav figuren.

figur_pca2 <- ggplot(
  figur_pca2_data,
  aes(x = reorder(model, r2), y = r2, fill = metode)
) +
  geom_col(width = 0.6) +
  geom_text(aes(label = label), hjust = -0.2, size = 4.5) +
  coord_flip() +
  scale_fill_manual(
    values = c(
      "Med forbruget" = "steelblue",
      "Uden forbruget" = "grey65"
    ),
    labels = c(
      "Med forbruget" = "Model eller indikator valgt med forbruget",
      "Uden forbruget" = "Komponent eller vægte valgt uden forbruget"
    )
  ) +
  scale_y_continuous(
    limits = c(0, 70),
    breaks = seq(0, 70, 10)
  ) +
  labs(
    title = "PCA samler spørgsmålene godt, men forklarer mindre af forbruget",
    subtitle = "Sammenligning af modellernes forklaringsgrad, 2000K1–2026K3",
    x = NULL,
    y = "Forklaringsgrad, R² (%)",
    fill = NULL,
    caption = "Kilde: Danmarks Statistik (FORV1 og NKN1) og egne beregninger"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", size = 17),
    plot.subtitle = element_text(size = 13, margin = margin(b = 20)),
    plot.caption = element_text(hjust = 0, size = 11),
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank(),
    legend.position = "bottom"
  )

figur_pca2

ggsave("figur_pca2_forklaringsgrad.png", figur_pca2,
       width = 13, height = 7, dpi = 300, bg = "white")


# Nøgletal til præsentationen.

komp$x_forklaret[1]


# ===============================================================
# FIGUR 3 - PCA-VÆGTE OG PLS-VÆGTE
# ===============================================================

figur_pca3_data <- vaegt_tabel %>%
  arrange(desc(pls)) %>%
  mutate(
    navn = paste0(spm, "\n", tolower(type)),
    navn = factor(navn, levels = navn)
  ) %>%
  select(navn, vaegt, pls) %>%
  pivot_longer(
    cols = c(vaegt, pls),
    names_to = "metode",
    values_to = "procent"
  )

figur_pca3 <- ggplot(
  figur_pca3_data,
  aes(x = navn, y = procent, fill = metode)
) +
  geom_col(
    position = position_dodge(width = 0.8),
    width = 0.75
  ) +
  geom_hline(
    yintercept = 100 / 11,
    linetype = "dashed",
    color = "grey30"
  ) +
  annotate(
    "text",
    x = 11,
    y = 100 / 11 + 0.8,
    label = "Lige vægt 9,1 %",
    hjust = 1,
    size = 4
  ) +
  scale_fill_manual(
    values = c(vaegt = "grey65", pls = "steelblue"),
    breaks = c("vaegt", "pls"),
    labels = c("PCA (uden forbruget)", "PLS (med forbruget)")
  ) +
  scale_y_continuous(
    limits = c(0, 23),
    breaks = seq(0, 20, 5)
  ) +
  labs(
    title = "F10 vægter tungt i begge metoder, mens F7 næsten intet vejer i PCA",
    subtitle = "Kvadrerede vægte i første komponent",
    x = "Spørgsmål (sorteret efter PLS-vægt)",
    y = "Vægt i 1. komponent (%)",
    fill = NULL,
    caption = "Kilde: Danmarks Statistik (FORV1 og NKN1) og egne beregninger"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", size = 17),
    plot.subtitle = element_text(size = 13, margin = margin(b = 20)),
    plot.caption = element_text(hjust = 0, size = 11),
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank(),
    legend.position = "top"
  )

figur_pca3

ggsave("figur_pca3_vaegte.png", figur_pca3,
       width = 13, height = 7, dpi = 300, bg = "white")


# Nøgletal til præsentationen.

vaegt_tabel %>%
  group_by(type) %>%
  summarise(
    pca = round(sum(vaegt), 2),
    pls = round(sum(pls), 2)
  )

length(mikro) / length(spm_navne) * 100


# ===============================================================
# FIGUR 4 - HISTORISKE PROGNOSER FOR 2026K3
# ===============================================================

# Beregn prognosen med første PCA-komponent.

reg_data$pc1 <- scores(pcr_fit)[, 1]

traen_pc <- reg_data %>%
  filter(!(aar == 2026 & kvartal == 3))

test_pc <- reg_data %>%
  filter(aar == 2026 & kvartal == 3)

model_pc1 <- lm(vaekst ~ pc1, data = traen_pc)

pc1_prognose <- predict(
  model_pc1,
  newdata = test_pc,
  interval = "prediction"
)

pc1_prognose


# Saml de tre prognoser.

figur_pca4_data <- data.frame(
  model = c(
    "PCR, 1 komponent",
    "PCA-vægtet indikator",
    "Vores indikator"
  ),
  fit = c(
    pc1_prognose[1, "fit"],
    pca_prognose[1, "fit"],
    vores_prognose[1, "fit"]
  ),
  lwr = c(
    pc1_prognose[1, "lwr"],
    pca_prognose[1, "lwr"],
    vores_prognose[1, "lwr"]
  ),
  upr = c(
    pc1_prognose[1, "upr"],
    pca_prognose[1, "upr"],
    vores_prognose[1, "upr"]
  ),
  r2 = c(
    summary(model_pc1)$r.squared * 100,
    summary(model_pca)$r.squared * 100,
    summary(model_vores)$r.squared * 100
  ),
  type = c("PCA", "PCA", "Vores")
)

figur_pca4_data <- figur_pca4_data %>%
  mutate(
    model = paste0(
      model, "\nR² ",
      format(round(r2, 1), nsmall = 1, decimal.mark = ","),
      " %"
    ),
    model = factor(model, levels = rev(model)),
    label = paste0(
      format(round(fit, 2), nsmall = 2, decimal.mark = ","),
      " %"
    ),
    label_lwr = paste0(
      format(round(lwr, 2), nsmall = 2, decimal.mark = ","),
      " %"
    ),
    label_upr = paste0(
      format(round(upr, 2), nsmall = 2, decimal.mark = ","),
      " %"
    )
  )

figur_pca4_data


# Lav figuren.

figur_pca4 <- ggplot(
  figur_pca4_data,
  aes(x = fit, y = model, color = type)
) +
  geom_vline(
    xintercept = 0,
    linetype = "dashed",
    color = "grey60"
  ) +
  geom_vline(
    xintercept = test$vaekst,
    linetype = "dashed",
    color = "steelblue"
  ) +
  geom_errorbar(
    aes(xmin = lwr, xmax = upr),
    width = 0.15,
    linewidth = 0.9
  ) +
  geom_point(size = 4) +
  geom_text(
    aes(label = label),
    vjust = -1.5,
    color = "black",
    fontface = "bold",
    size = 4.5
  ) +
  geom_text(
    aes(x = lwr, label = label_lwr),
    hjust = 1.15,
    color = "grey30",
    size = 3.8
  ) +
  geom_text(
    aes(x = upr, label = label_upr),
    hjust = -0.15,
    color = "grey30",
    size = 3.8
  ) +
  scale_color_manual(
    values = c(PCA = "grey60", Vores = "steelblue")
  ) +
  scale_x_continuous(
    limits = c(-8, 8),
    breaks = seq(-8, 8, 2)
  ) +
  labs(
    title = "Vores indikator rammer tættere på den faktiske forbrugsvækst",
    subtitle = paste0(
      "Historisk test af 2026K3. Blå stiplet linje = faktisk vækst på ",
      format(round(test$vaekst, 2), decimal.mark = ","),
      " %"
    ),
    x = "Forudsagt årlig realvækst i husholdningernes forbrug (%)",
    y = NULL,
    caption = "Kilde: Danmarks Statistik (FORV1 og NKN1) og egne beregninger. Linjer viser 95 %-prædiktionsintervaller."
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", size = 17),
    plot.subtitle = element_text(size = 13, margin = margin(b = 20)),
    plot.caption = element_text(hjust = 0, size = 11),
    axis.text.y = element_text(face = "bold"),
    panel.grid.minor = element_blank(),
    legend.position = "none"
  )

figur_pca4

ggsave("figur_pca4_prognoser.png", figur_pca4,
       width = 13, height = 7, dpi = 300, bg = "white")


# ===============================================================
# VIS ALLE FIRE FIGURER
# ===============================================================

figur_pca1
figur_pca2
figur_pca3
figur_pca4
