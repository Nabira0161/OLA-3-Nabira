# OLA3 – Opgave 1.2: R² for alle kombinationer
# Kør OLA3_opgave1_1.R først, så data og kombinationer ligger i R

# ===============================================================
# OVERBLIK
#   Trin 11: en regression pr. kombination og gem R²                 -> SVAR 1.2
#   Trin 12: find DI, DST og F10 alene i resultatet
#   Trin 13: samme periode som DI's artikel (2000K1-2016K2)
#
# VIGTIGT OBJEKT
#   resultat = alle 2047 kombinationer sorteret efter R² (række 1 = bedste)
# ===============================================================

library(dplyr)
library(ggplot2)

# 11. EN REGRESSION PR. KOMBINATION
# For hver kombination: gennemsnit af spørgsmålene = X -> regression vaekst ~ X -> gem R²
# R² = andel af variationen i Y (væksten), som modellen forklarer. Ikke niveauet af forbruget

resultat <- data.frame()

for (i in 1:length(kombinationer)) {
  spm       <- kombinationer[[i]]
  indikator <- rowMeans(reg_data[, spm])              # gennemsnit = lige vægte
  model     <- summary(lm(reg_data$vaekst ~ indikator))
  resultat  <- rbind(resultat, data.frame(spm   = paste(spm, collapse = ", "),
                                          antal = length(spm),
                                          r2    = model$r.squared))
}

resultat <- resultat %>% arrange(desc(r2))
head(resultat, 10)                         # de 10 bedste
# >>> SVAR 1.2: bedste = F4, F7, F9, F10, F12, F13 med R² = 50,3 %


# 12. SAMMENLIGN MED DI, DST OG F10 ALENE

sammenlign <- resultat %>%
  mutate(placering = row_number()) %>%
  filter(spm %in% c(resultat$spm[1], "F10", "F2, F4, F9, F10", "F2, F3, F4, F5, F9")) %>%
  mutate(r2 = round(r2 * 100, 1))

sammenlign                                 # bedste, F10 alene, DI og DST
# >>> SVAR 1.2: DI 37,2 % (nr. 554), DST 25,5 % (nr. 1521), F10 alene 43,9 % (nr. 126)


# 13. DI'S EGEN PERIODE (2000K1–2016K2) SOM I ARTIKLEN
# HVORFOR: DI valgte deres spørgsmål på data til 2016K2. Er de stadig bedst i den periode?

p16 <- reg_data %>% filter(aar < 2016 | (aar == 2016 & kvartal <= 2))

p16$vores <- rowMeans(p16[, c("F4", "F7", "F9", "F10", "F12")])  # vores valgte indikator

summary(lm(vaekst ~ DI, data = p16))$r.squared      # DI
summary(lm(vaekst ~ vores, data = p16))$r.squared   # vores
# >>> SVAR: DI 44,5 % og vores 42,0 % -> DI er bedst før 2016 (artiklen: DI 54 %, DST 42 %)
