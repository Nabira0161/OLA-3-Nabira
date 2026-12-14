# OLA3 - OPGAVE 2.2: DE VIGTIGSTE SPØRGSMÅL
# Kør opgave 1.1 til 2.1 først.

library(tidyverse)
library(pls)

# 1. HENT LOADINGS FOR FØRSTE PCA-KOMPONENT

load1 <- loadings(pcr_fit)[, 1]

load1


# 2. BEREGN SPØRGSMÅLENES VÆGTE

# Kvadrerede loadings.

vaegt <- load1^2

sum(vaegt)


# 3. OPRET EN TABEL MED VÆGTENE

vaegt_tabel <- data.frame(
  spm = names(vaegt),
  vaegt = vaegt * 100,
  fortegn = sign(load1)
)

vaegt_tabel <- vaegt_tabel %>%
  mutate(type = ifelse(spm %in% mikro, "Mikro", "Makro")) %>%
  arrange(desc(vaegt))

vaegt_tabel


# 4. FIND DE TRE VIGTIGSTE SPØRGSMÅL

head(vaegt_tabel, 3)


# 5. SAMMENLIGN MIKRO OG MAKRO

vaegt_tabel %>%
  group_by(type) %>%
  summarise(i_alt = sum(vaegt))

# Mikroandelen ved lige vægte.

length(mikro) / length(spm_navne) * 100


# 6. PLS-REGRESSION

# PLS tager også hensyn til Y, når komponenterne dannes.

set.seed(1)

pls_fit <- plsr(
  vaekst ~ .,
  data = pca_data,
  scale = TRUE,
  validation = "CV"
)

summary(pls_fit)

RMSEP(pls_fit)


# 7. UNDERSØG FØRSTE PLS-KOMPONENT

pls1 <- scores(pls_fit)[, 1]

model_pls1 <- lm(pca_data$vaekst ~ pls1)

r2_pls1 <- summary(model_pls1)$r.squared * 100

r2_pls1


# 8. SAMMENLIGN PCA OG PLS

# PCA med én komponent.

komp$r2_alene[1]

# PLS med én komponent.

r2_pls1

# Forskel i procentpoint.

r2_pls1 - komp$r2_alene[1]


# 9. BEREGN PLS-VÆGTENE

vaegt_pls <- pls_fit$loading.weights[, 1]^2

sum(vaegt_pls)

# Tilføj PLS-vægtene til vores eksisterende tabel.

vaegt_tabel$pls <- vaegt_pls[vaegt_tabel$spm] * 100

vaegt_tabel


# 10. FIND DE VIGTIGSTE SPØRGSMÅL I PLS

vaegt_tabel %>%
  arrange(desc(pls)) %>%
  head(3)


# 11. SAMMENLIGN MIKRO OG MAKRO I PCA OG PLS

vaegt_tabel %>%
  group_by(type) %>%
  summarise(
    pca = sum(vaegt),
    pls = sum(pls)
  )