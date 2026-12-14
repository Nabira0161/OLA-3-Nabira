# OLA3 - OPGAVE 2.3: FORUDSIGELSE MED PCA-VÆGTENE
# Kør opgave 1.1 til 2.2 først.

library(tidyverse)

# 1. BEREGN PCA-INDIKATOREN

# Spørgsmålene vægtes med de kvadrerede loadings.

reg_data$pca_ind <- 0

for (s in spm_navne) {
  
  reg_data$pca_ind <- reg_data$pca_ind +
    vaegt[[s]] * reg_data[[s]]
}

reg_data %>%
  select(aar, kvartal, pca_ind, indikator) %>%
  tail(4)


# 2. OPDEL DATA I TRÆNING OG TEST

# Historisk test af 2026K3.

traen <- reg_data %>%
  filter(!(aar == 2026 & kvartal == 3))

test <- reg_data %>%
  filter(aar == 2026 & kvartal == 3)

dim(traen)
dim(test)


# 3. REGRESSION MED PCA-INDIKATOREN

model_pca <- lm(vaekst ~ pca_ind, data = traen)

summary(model_pca)

summary(model_pca)$r.squared * 100


# 4. FORUDSIG 2026K3

pca_prognose <- predict(
  model_pca,
  newdata = test,
  interval = "prediction"
)

pca_prognose


# 5. SAMMENLIGN MED VORES INDIKATOR

model_vores <- lm(vaekst ~ indikator, data = traen)

vores_prognose <- predict(
  model_vores,
  newdata = test,
  interval = "prediction"
)

vores_prognose

# Faktisk forbrugsvækst.

test$vaekst

# Absolutte prognosefejl.

abs(test$vaekst - pca_prognose[1, "fit"])

abs(test$vaekst - vores_prognose[1, "fit"])


# 6. UNDERSØG SPØRGSMÅLENE I 2026K3

forklar <- data.frame(
  spm = spm_navne,
  vaerdi_k3 = 0,
  gennemsnit = 0,
  vaegt = 0
)

for (i in 1:length(spm_navne)) {
  
  spm <- spm_navne[i]
  
  forklar$vaerdi_k3[i] <- test[[spm]]
  
  forklar$gennemsnit[i] <- mean(reg_data[[spm]])
  
  forklar$vaegt[i] <- vaegt[[spm]] * 100
}

forklar <- forklar %>%
  mutate(forskel = vaerdi_k3 - gennemsnit) %>%
  arrange(desc(vaegt))

forklar


# 7. FIND KVARTALER UDEN KENDT FORBRUGSVÆKST

ny_pca <- anti_join(
  forv1_kvt,
  reg_data,
  by = c("aar", "kvartal")
)

ny_pca %>% select(aar, kvartal)


# 8. BEREGN PCA-INDIKATOREN FOR 2026K4

ny_pca$pca_ind <- 0

for (s in spm_navne) {
  
  ny_pca$pca_ind <- ny_pca$pca_ind +
    vaegt[[s]] * ny_pca[[s]]
}

ny_pca %>% select(aar, kvartal, pca_ind)


# 9. LAV EN PROGNOSE FOR 2026K4

# Modellen trænes nu på alle kendte kvartaler.

model_pca_ny <- lm(vaekst ~ pca_ind, data = reg_data)

summary(model_pca_ny)

pca_prognose_k4 <- predict(
  model_pca_ny,
  newdata = ny_pca,
  interval = "prediction"
)

pca_prognose_k4


# 10. SAMMENLIGN PROGNOSERNE FOR 2026K4

# PCA-indikatoren.

pca_prognose_k4

# Vores indikator fra opgave 1.4.

prognose
