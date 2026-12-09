# OLA3 – Opgave 1.5: Mikroøkonomisk indikator
# Kør OLA3_opgave1_1.R til OLA3_opgave1_4.R først, så data og resultater ligger i R

# ===============================================================
# OVERBLIK
#   Trin 20: find kombinationer med KUN mikrospørgsmål (63 stk.)     -> SVAR 1.5
#   Trin 21: Figur 1 samler svarene fra 1.2 og 1.5 i samme figur
#
# Mikro = husholdningens egen økonomi og køb: F2, F3, F9, F10, F12, F13
# ===============================================================

library(dplyr)
library(ggplot2)

# 20. KOMBINATIONER MED KUN MIKROSPØRGSMÅL

resultat$kun_mikro <- FALSE

for (i in 1:nrow(resultat)) {
  med <- strsplit(resultat$spm[i], ", ")[[1]]
  resultat$kun_mikro[i] <- all(med %in% mikro)    # TRUE hvis ALLE spørgsmål i kombinationen er mikro
}

sum(resultat$kun_mikro)                    # skal være 2^6 - 1 = 63

resultat_mikro <- resultat %>%
  mutate(placering = row_number()) %>%
  filter(kun_mikro)

head(resultat_mikro, 5)                    # de 5 bedste mikroindikatorer
# >>> SVAR 1.5: bedste mikro = F10 alene, R² = 43,9 %, nr. 126. Under vores 50,1 %, men over DI og DST
# >>> Nr. 2 er F10 + F13 med 40,2 % (nr. 293): flere mikrospørgsmål gør det ikke bedre


# 21. FIGUR 1: R² FOR DE VIGTIGSTE INDIKATORER

# R² for de fem indikatorer
r2_bedste <- resultat$r2[1]
valgt_tekst <- paste(valgt, collapse = ", ")          # fx "F4, F7, F9, F10, F12"
r2_valgt  <- resultat$r2[resultat$spm == valgt_tekst]
r2_mikro  <- resultat_mikro$r2[1]
r2_di     <- resultat$r2[resultat$spm == "F2, F4, F9, F10"]
r2_dst    <- resultat$r2[resultat$spm == "F2, F3, F4, F5, F9"]

figur1_data <- data.frame(
  indikator = c(paste0("Bedste (", resultat$spm[1], ")"),
                paste0("Valgt (", valgt_tekst, ")"),
                paste0("Bedste mikro (", resultat_mikro$spm[1], ")"),
                "DI (F2, F4, F9, F10)",
                "DST (F2, F3, F4, F5, F9)"),
  r2 = c(r2_bedste, r2_valgt, r2_mikro, r2_di, r2_dst) * 100
)

figur1_data$r2_afrundet <- round(figur1_data$r2, 1)
figur1_data$label <- paste0(format(figur1_data$r2_afrundet, decimal.mark = ","), " %")   # fx "50,1 %"

figur1 <- ggplot(figur1_data, aes(x = reorder(indikator, r2), y = r2)) +
  geom_col(fill = c("#1f9bd1", "#1f9bd1", "#9ecae1", "grey60", "grey60"), width = 0.7) +
  geom_text(aes(label = label), hjust = -0.15, size = 4) +
  coord_flip() +
  scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
  labs(title = "Vores indikator forklarer forbruget bedre end både DI og DST",
       subtitle = paste0("Forklaringsgrad (R²) for årlig realvækst i husholdningernes forbrug, 2000K1–",
                         tail(reg_data$aar, 1), "K", tail(reg_data$kvartal, 1)),
       x = NULL, y = "R² (%)",
       caption = "Kilde: Danmarks Statistik (FORV1 og NKN1) og egne beregninger") +
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold", size = 17, margin = margin(b = 10)),
        plot.subtitle = element_text(size = 13, margin = margin(b = 25)),
        plot.caption = element_text(size = 11))

figur1
ggsave("figur1_ola3.png", figur1, width = 12, height = 6, dpi = 200, bg = "white")
