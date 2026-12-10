# OLA3 – Opgave 3.2: Validering af modellen
# Kør OLA3_opgave1_1.R til OLA3_opgave3_1.R først, så jul_kendt, kv og model_jul ligger i R

# ===============================================================
# OVERBLIK
#   Trin 44: confusion matrix for HELE grundmodellen (alle år)        -> feedback
#   Trin 44b: confusion matrix for hele den valgte model (alle kvartaler + ændring)
#   Trin 45: test: forudsig 4. kvartal i hvert år 2010-2025 kun ud fra tiden før
#   Trin 46: mål for hver model i testen                              -> SVAR 3.2
#   Trin 47: Figur 8
#
# To slags validering (feedback):
#   Validering af MODELLEN   = hvor godt rammer den? (confusion matrix, test)
#   Validering af RESULTATET = giver andre modeller det samme? (forbedringerne, lineær model, simpelt gæt)
#
# Mål:  accuracy    = andel rigtige af alle
#       sensitivity = andel af årene MED større julehandel, som modellen fanger
#       specificity = andel af årene UDEN større julehandel, som modellen fanger
# ===============================================================

library(dplyr)
library(ggplot2)


# 44. CONFUSION MATRIX FOR HELE GRUNDMODELLEN

jul_kendt$p    <- fitted(model_jul)                      # sandsynlighed for hvert år
jul_kendt$pred <- ifelse(jul_kendt$p >= 0.5, 1, 0)      # grænse 50 %

table(faktisk = jul_kendt$y, forudsagt = jul_kendt$pred)

tp <- sum(jul_kendt$y == 1 & jul_kendt$pred == 1)       # rigtigt ja
tn <- sum(jul_kendt$y == 0 & jul_kendt$pred == 0)       # rigtigt nej
fp <- sum(jul_kendt$y == 0 & jul_kendt$pred == 1)       # forkert ja
fn <- sum(jul_kendt$y == 1 & jul_kendt$pred == 0)       # forkert nej

(tp + tn) / nrow(jul_kendt) * 100           # accuracy (%)
tp / (tp + fn) * 100                        # sensitivity (%)
tn / (tn + fp) * 100                        # specificity (%)
# >>> SVAR: hele grundmodellen: 22 af 26 rigtige = 84,6 %, sensitivity 95,2 %, specificity 40 %
# >>> Den fanger 20 af 21 ja-år, men kun 2 af 5 nej-år (2000, 2008, 2009 kaldes forkert ja eller nej)
# >>> I testen falder den til 75 % -> modellen ser bedre ud på data, den har set


# 44b. CONFUSION MATRIX FOR HELE DEN VALGTE MODEL (alle kvartaler + ændring)
# Feedback: confusion matrix for hele modellen, først på alle data og derefter i testen

kv_valgt <- kv %>% filter(!is.na(x_aendring))
kv_valgt$p    <- predict(m_kv_aend, newdata = kv_valgt, type = "response")
kv_valgt$pred <- ifelse(kv_valgt$p >= 0.5, 1, 0)

table(faktisk = kv_valgt$y, forudsagt = kv_valgt$pred)       # alle kvartaler
mean(kv_valgt$y == kv_valgt$pred) * 100                      # accuracy, alle kvartaler (%)

k4_valgt <- kv_valgt %>% filter(kvartal == 4)
table(faktisk = k4_valgt$y, forudsagt = k4_valgt$pred)       # kun 4. kvartaler
mean(k4_valgt$y == k4_valgt$pred) * 100                      # accuracy, 4. kvartaler (%)

# >>> SVAR: (skriv accuracy for alle kvartaler og for 4. kvartaler)


# 45. TEST: FORUDSIG 4. KVARTAL I HVERT ÅR 2010-2025 KUN UD FRA TIDEN FØR
# Som at stå i hvert år og gætte julehandlen uden at kende svaret
# Testen starter i 2010, så modellen har mindst 10 år at lære af. Starter den senere, bliver der færre testår

test <- data.frame()

for (t in 2010:2025) {
  traen_aar <- jul_kendt %>% filter(aar < t)            # kun 4. kvartaler før år t
  aaret     <- jul_kendt %>% filter(aar == t)           # året der skal forudsiges
  traen_kv  <- kv %>% filter(aar < t)                   # alle kvartaler før år t
  aaret_kv  <- kv %>% filter(aar == t, kvartal == 4)
  
  m_grund <- glm(y ~ x, family = binomial, data = traen_aar)                # grundmodellen
  p_grund <- predict(m_grund, newdata = aaret, type = "response")
  
  m_kv <- glm(y ~ x_niveau, family = binomial, data = traen_kv)             # 1. alle kvartaler
  p_kv <- predict(m_kv, newdata = aaret_kv, type = "response")
  
  m_aend <- glm(y ~ x_aendring, family = binomial, data = traen_aar)        # 2. ændring som X
  p_aend <- predict(m_aend, newdata = aaret, type = "response")
  
  m_kv_aend <- glm(y ~ x_aendring, family = binomial, data = traen_kv)      # 1 + 2 sammen
  p_kv_aend <- predict(m_kv_aend, newdata = aaret_kv, type = "response")
  
  graense <- mean(traen_aar$y)                                               # 3. grænse = andel ja før
  
  m_okt <- glm(y ~ x_okt, family = binomial, data = traen_aar)              # 4. oktober
  p_okt <- predict(m_okt, newdata = aaret, type = "response")
  
  m_lin <- lm(vaekst ~ x, data = traen_aar)                                  # lineær: ja hvis vækst > 0
  lin   <- predict(m_lin, newdata = aaret)
  
  test <- rbind(test, data.frame(aar          = t,
                                 y            = aaret$y,
                                 grund        = ifelse(p_grund >= 0.5, 1, 0),
                                 alle_kv      = ifelse(p_kv >= 0.5, 1, 0),
                                 aendring     = ifelse(p_aend >= 0.5, 1, 0),
                                 alle_kv_aend = ifelse(p_kv_aend >= 0.5, 1, 0),
                                 graense      = ifelse(p_grund >= graense, 1, 0),
                                 oktober      = ifelse(p_okt >= 0.5, 1, 0),
                                 lineaer      = ifelse(lin > 0, 1, 0),
                                 gaet         = ifelse(mean(traen_aar$y) >= 0.5, 1, 0)))
}

test
table(test$y)                               # fordeling af 1 og 0 i testårene
table(faktisk = test$y, forudsagt = test$grund)   # confusion matrix for grundmodellen i testen


# 46. MÅL FOR HVER MODEL I TESTEN

modeller <- c("grund", "alle_kv", "aendring", "alle_kv_aend", "graense", "oktober", "lineaer", "gaet")

maal <- data.frame()

for (m in modeller) {
  pred <- test[[m]]
  tp <- sum(test$y == 1 & pred == 1)
  tn <- sum(test$y == 0 & pred == 0)
  fp <- sum(test$y == 0 & pred == 1)
  fn <- sum(test$y == 1 & pred == 0)
  
  maal <- rbind(maal, data.frame(model       = m,
                                 rigtige     = tp + tn,
                                 accuracy    = (tp + tn) / nrow(test) * 100,
                                 sensitivity = tp / (tp + fn) * 100,
                                 specificity = tn / (tn + fp) * 100))
}

maal %>% arrange(desc(accuracy))
test %>% filter(grund != y) %>% select(aar, y)   

# årene grundmodellen ramte forkert
# >>> SVAR 3.2: testen har 14 ja-år og 2 nej-år (2022, 2023) -> simpelt gæt rammer 14 af 16
# >>> Ændring i tilliden og alle kvartaler + ændring: 15 af 16 (93,8 %) -> eneste der slår gættet
# >>>   fanger alle 14 ja-år, men kalder 2023 forkert ja (specificity 50 %)
# >>> Alle kvartaler: 14 af 16 -> fanger begge nej-år, men kalder 2024 og 2025 forkert nej
# >>> Oktober 13, grundmodel 12, lineær 12, grænse = andel ja 11
# >>> Grundmodellen rammer forkert i 2011, 2020, 2024 og 2025 (siger nej, men julehandlen steg)
# >>> Valg: alle kvartaler + ændring (15 af 16 og signifikant, p = 0,021) -> 82,7 % for 2026 = JA
# >>> OBS: forskellen til gættet er kun 1 år ud af 16, så den er usikker


# 47. FIGUR 8: RIGTIGE ÅR FOR HVER MODEL I TESTEN

figur8_data <- maal %>%
  mutate(navn = ifelse(model == "grund", "Grundmodel (DST i 3. kvartal)",
                       ifelse(model == "alle_kv", "Alle kvartaler",
                              ifelse(model == "aendring", "Ændring i tilliden",
                                     ifelse(model == "alle_kv_aend", "Alle kvartaler + ændring",
                                            ifelse(model == "graense", "Grænse = andel ja",
                                                   ifelse(model == "oktober", "Oktober",
                                                          ifelse(model == "lineaer", "Lineær model", "Simpelt gæt"))))))))

figur8_data$label <- paste0(figur8_data$rigtige, " af ", nrow(test))
figur8_data$farve <- ifelse(figur8_data$model %in% c("gaet", "lineaer"), "grey60",
                            ifelse(figur8_data$model == "grund", "#9ecae1", "#1f9bd1"))

figur8 <- ggplot(figur8_data, aes(x = reorder(navn, accuracy), y = accuracy)) +
  geom_col(fill = figur8_data$farve, width = 0.6) +
  geom_text(aes(label = label), hjust = -0.15, size = 4) +
  coord_flip() +
  scale_y_continuous(limits = c(0, 110), breaks = seq(0, 100, 25)) +
  labs(title = "Modellerne med ændring i tilliden rammer flest år i testen",
       subtitle = "Andel rigtige år, når 4. kvartal i hvert år 2010-2025 forudsiges kun ud fra tiden før",
       x = NULL, y = "Rigtige år (%)",
       caption = "Kilde: Danmarks Statistik (FORV1 og NKN1) og egne beregninger") +
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold", size = 17, margin = margin(b = 10)),
        plot.subtitle = element_text(size = 13, margin = margin(b = 25)),
        plot.caption = element_text(size = 11))

figur8
ggsave("figur8_ola3.png", figur8, width = 12, height = 6, dpi = 200, bg = "white")

