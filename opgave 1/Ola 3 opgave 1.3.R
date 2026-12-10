# OLA3 – Opgave 1.3: Hvilke spørgsmål er vigtigst?
# Kør OLA3_opgave1_1.R til OLA3_opgave1_2.R først, så data og resultater ligger i R

# ===============================================================
# OVERBLIK
#   Trin 14: tæl hvor tit hvert spørgsmål er med i top 100           -> SVAR 1.3
#   Trin 15: Figur 2
#   Trin 16: vores valgte indikator (HER skiftes X, hvis eksaminator beder om det)
#   Trin 16b: kan F9 undværes?
# ===============================================================

library(dplyr)
library(ggplot2)

# 14. HVOR TIT ER HVERT SPØRGSMÅL MED I TOP 100?
# HVORFOR: et spørgsmål, der går igen i mange gode kombinationer, er mere sikkert end et enkelt bedste resultat
# Ydre løkke = hvert spørgsmål, indre løkke = de 100 bedste kombinationer

hyppighed <- data.frame(spm = spm_navne, antal = 0)

for (j in 1:length(spm_navne)) {
  for (i in 1:100) {
    med <- strsplit(resultat$spm[i], ", ")[[1]]       # spørgsmålene i kombination nr. i
    if (spm_navne[j] %in% med) {
      hyppighed$antal[j] <- hyppighed$antal[j] + 1     # tæl 1 op, hvis spørgsmålet er med
    }
  }
}

hyppighed <- hyppighed %>%
  mutate(type = ifelse(spm %in% mikro, "Mikro", "Makro")) %>%
  arrange(desc(antal))

hyppighed
hyppighed %>% group_by(type) %>% summarise(i_alt = sum(antal))
# >>> SVAR 1.3: F7 100, F4 80, F12 73, F10 70, F9 63. F5 og F6 er aldrig med
# >>> SVAR 1.3: mikro 362 gange, makro 225 gange


# 15. FIGUR 2: SPØRGSMÅL I TOP 100

figur2 <- ggplot(hyppighed, aes(x = reorder(spm, -antal), y = antal, fill = type)) +
  geom_col(width = 0.7) +
  geom_text(aes(label = antal), vjust = -0.5, size = 4) +
  scale_fill_manual(values = c(Mikro = "#1f9bd1", Makro = "grey60")) +
  labs(title = paste(hyppighed$spm[1], "går igen i flest af de 100 bedste kombinationer"),
       subtitle = "Antal gange hvert spørgsmål indgår i de 100 kombinationer med højest R²",
       x = "Spørgsmål", y = "Antal i top 100", fill = NULL,
       caption = "Kilde: Danmarks Statistik (FORV1 og NKN1) og egne beregninger") +
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold", size = 17, margin = margin(b = 10)),
        plot.subtitle = element_text(size = 13, margin = margin(b = 25)),
        plot.caption = element_text(size = 11))

figur2
ggsave("figur2_ola3.png", figur2, width = 12, height = 7, dpi = 200, bg = "white")


# 16. VORES VALGTE INDIKATOR

# nr. 1 uden F13: kun 0,2 procentpoint lavere R² med et spørgsmål mindre -> den enkleste vælges
valgt <- c("F4", "F7", "F9", "F10", "F12")     # >>> EKSAMEN: skift X her. valgt bruges i 1.4 og 1.5

which(resultat$spm == paste(valgt, collapse = ", "))  # placering med de nye data
resultat %>% filter(spm == paste(valgt, collapse = ", "))
# >>> SVAR 1.3: nr. 2 med R² = 50,1 % (kun 0,2 procentpoint under den bedste)


# 16b. KAN F9 UNDVÆRES? (F9 og F10 handler begge om større køb)

cor(reg_data$F9, reg_data$F10)             # hvor ens er de to spørgsmål?

resultat %>%
  mutate(placering = row_number()) %>%
  filter(spm %in% c("F4, F7, F9, F10, F12", "F4, F7, F10, F12"))   # med og uden F9
# >>> SVAR: F9 og F10 korrelation 0,71. Uden F9: R² 48,1 % og nr. 15 (med F9: 50,1 % og nr. 2) -> F9 beholdes