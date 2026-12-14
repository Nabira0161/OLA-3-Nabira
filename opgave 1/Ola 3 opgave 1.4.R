
# OLA3 - OPGAVE 1.4
# Formål: Forudsig den årlige realvækst i forbruget.
# Kør opgave 1.1, 1.2 og 1.3 først.

library(tidyverse)


# 1. BEREGN VORES VALGTE INDIKATOR

# Gennemsnittet af F4, F7, F9, F10 og F12.

reg_data$indikator <- rowMeans(
  reg_data %>% select(all_of(valgt))
)

head(reg_data)


# 2. SIMPEL LINEÆR REGRESSION

model_valgt <- lm(vaekst ~ indikator, data = reg_data)

summary(model_valgt)


# 3. FIND KVARTALER UDEN FORBRUGSTAL

# Kvartaler med forbrugertillid, men uden forbrugstal.

ny <- anti_join(forv1_kvt, reg_data,
                by = c("aar", "kvartal"))

# Beregn indikatoren for det nye kvartal.

ny$indikator <- rowMeans(
  ny %>% select(all_of(valgt))
)

ny %>% select(aar, kvartal, indikator)


# 4. FORUDSIG FORBRUGET I 2026K4

# predict() beregner prognosen og et 95 % prædiktionsinterval.

prognose <- predict(model_valgt,
                    newdata = ny,
                    interval = "prediction")

cbind(ny %>% select(aar, kvartal),
      round(prognose, 2))


# 5. KONTROLLER ANTAL MÅNEDER I 2026K4

# Kvartalet bygger kun på oktober og november.

forv1_lang %>%
  filter(aar == 2026, kvartal == 4) %>%
  select(aar, kvartal, maaneder) %>%
  distinct()


# 6. EVALUER VORES TIDLIGERE PROGNOSE FOR 2026K3

# Prognosen fra vores oprindelige rapport.

tidligere_prognose <- 1.15

# Det faktiske offentliggjorte forbrugstal.

faktisk <- reg_data %>%
  filter(aar == 2026, kvartal == 3) %>%
  pull(vaekst)

tidligere_prognose
faktisk

# Beregn prognosefejlen i procentpoint.

prognosefejl <- faktisk - tidligere_prognose

round(prognosefejl, 2)


# 7. UNDERSØG EN MODEL MED KUN FJERDE KVARTALER

# Behold kun fjerde kvartaler fra de historiske data.

kun_k4 <- reg_data %>%
  filter(kvartal == 4)

nrow(kun_k4)

# Lav regression med kun fjerde kvartaler.

model_k4 <- lm(vaekst ~ indikator, data = kun_k4)

summary(model_k4)$r.squared


# 8. FORUDSIG 2026K4 MED K4-MODELLEN

prognose_k4 <- predict(model_k4,
                       newdata = ny,
                       interval = "prediction")

prognose_k4


# 9. SAMMENLIGN DE TO MODELLER

# Hovedmodellen med alle kvartaler.

prognose

# Modellen med kun fjerde kvartaler.

prognose_k4
