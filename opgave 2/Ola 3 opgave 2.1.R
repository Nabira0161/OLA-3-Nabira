# OLA3 - OPGAVE 2.1: PCA-REGRESSION
# Kør opgave 1.1 til 1.5 først.

library(tidyverse)
library(pls)

# 1. KLARGØR DATA

# Y = forbrugsvæksten.
# X = de 11 spørgsmål.

pca_data <- reg_data %>%
  select(vaekst, all_of(spm_navne))

head(pca_data)
dim(pca_data)


# 2. MULTIPEL LINEÆR REGRESSION

# Punktum betyder alle øvrige kolonner.

multi <- lm(vaekst ~ ., data = pca_data)

summary(multi)

summary(multi)$r.squared * 100


# 3. UNDERSØG KOEFFICIENTER OG P-VÆRDIER

koef <- summary(multi)$coefficients

koef_tabel <- data.frame(
  spm = rownames(koef)[-1],
  koefficient = koef[-1, 1],
  p_vaerdi = koef[-1, 4]
)

koef_tabel <- koef_tabel %>%
  mutate(signifikant = p_vaerdi < 0.05)

koef_tabel

sum(koef_tabel$signifikant)


# 4. KORRELATION MED FORBRUGSVÆKSTEN

# Undersøg hvert spørgsmål alene.

koef_tabel$kor_alene <- 0

for (i in 1:nrow(koef_tabel)) {
  
  spm <- koef_tabel$spm[i]
  
  koef_tabel$kor_alene[i] <-
    cor(pca_data[[spm]], pca_data$vaekst)
}

koef_tabel


# 5. UNDERSØG MULTIKOLLINEARITET

# Korrelation mellem de 11 spørgsmål.

kor <- cor(pca_data %>% select(all_of(spm_navne)))

round(kor, 2)

kor["F2", "F3"]

kor["F12", "F13"]

kor["F7", ]


# 6. PCA-REGRESSION

# scale = TRUE standardiserer spørgsmålene.
# validation = "CV" laver krydsvalidering.

set.seed(1)

pcr_fit <- pcr(
  vaekst ~ .,
  data = pca_data,
  scale = TRUE,
  validation = "CV"
)

summary(pcr_fit)

# Forklaret variation i X.

explvar(pcr_fit)

# Modellens forudsigelsesfejl.

RMSEP(pcr_fit)


# 7. HENT KOMPONENTERNE

pc <- scores(pcr_fit)

head(pc)
dim(pc)


# 8. UNDERSØG KOMPONENTERNES FORKLARINGSGRAD

komp <- data.frame(
  komponent = 1:11,
  x_forklaret = explvar(pcr_fit),
  r2_alene = 0,
  r2_samlet = 0
)

for (k in 1:11) {
  
  # Regression med komponent k alene.
  
  model_alene <- lm(pca_data$vaekst ~ pc[, k])
  
  komp$r2_alene[k] <-
    summary(model_alene)$r.squared * 100
  
  # Regression med komponent 1 til k.
  
  model_samlet <- lm(pca_data$vaekst ~ pc[, 1:k])
  
  komp$r2_samlet[k] <-
    summary(model_samlet)$r.squared * 100
}

komp


# 9. KONTROLLER RESULTATET

# PCR med alle 11 komponenter.

komp$r2_samlet[11]

# Multipel regression med alle 11 spørgsmål.

summary(multi)$r.squared * 100
