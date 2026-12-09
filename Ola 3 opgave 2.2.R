# OLA3 – Opgave 2.2: De vigtigste spørgsmål
# Kør OLA3_opgave1_1.R til OLA3_opgave2_1.R først, så data og pcr_fit ligger i R

# ===============================================================
# OVERBLIK
#   Trin 28: vægte i 1. komponent (kvadrerede loadings)              -> SVAR 2.2
#   Trin 29: Figur 5
#   Trin 30: ekstra: PLS, hvor forbruget bruges, når vægtene laves
#
# Loading = hvor meget et spørgsmål bidrager til komponenten
# Kvadreret loading = andel af komponenten. De summerer til 1, så de kan læses som %
# ===============================================================

library(dplyr)
library(ggplot2)
library(pls)


# 28. VÆGTE I 1. KOMPONENT

load1 <- loadings(pcr_fit)[, 1]             # loadings for 1. komponent
vaegt <- load1^2                            # kvadreret = vægt
sum(vaegt)                                  # tjek: skal give 1

vaegt_tabel <- data.frame(spm = names(vaegt), vaegt = vaegt * 100, fortegn = sign(load1)) %>%
  mutate(type = ifelse(spm %in% mikro, "Mikro", "Makro")) %>%
  arrange(desc(vaegt))

vaegt_tabel
# fortegn: samme fortegn = trækker samme vej. PCA kan vende hele komponenten, så kun forskelle betyder noget

head(vaegt_tabel, 3)                        # de 3 spørgsmål med højest vægt
vaegt_tabel %>% group_by(type) %>% summarise(i_alt = sum(vaegt))
# lige vægte ville give mikro 6/11 = 54,5 %
# >>> SVAR 2.2: top 3 = F2 (13,9 %), F10 (13,0 %) og F6 (11,9 %). F3 er lige efter (11,8 %)
# >>> Mikro samlet 63,9 % mod 54,5 % ved lige vægte -> mikro vejer mere end deres antal
# >>> F7 vejer kun 0,05 % og har modsat fortegn af de andre. Alle andre ligger mellem 6 og 14 %


# 29. FIGUR 5: VÆGTE I 1. KOMPONENT

top3 <- vaegt_tabel$spm[1:3]

figur5 <- ggplot(vaegt_tabel, aes(x = reorder(spm, -vaegt), y = vaegt, fill = type)) +
  geom_col(width = 0.7) +
  geom_hline(yintercept = 100 / 11, linetype = "dashed", color = "grey30") +    # lige vægt = 9,1 %
  annotate("text", x = 11, y = 100 / 11 + 0.8, label = "Lige vægt 9,1 %", hjust = 1, size = 4) +
  scale_fill_manual(values = c(Mikro = "#1f9bd1", Makro = "grey60")) +
  labs(title = paste0(top3[1], ", ", top3[2], " og ", top3[3], " vejer mest i 1. komponent"),
       subtitle = "Vægt i 1. komponent (kvadrerede loadings, %). Stiplet linje = lige vægt",
       x = "Spørgsmål", y = "Vægt (%)", fill = NULL,
       caption = "Kilde: Danmarks Statistik (FORV1 og NKN1) og egne beregninger") +
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold", size = 17, margin = margin(b = 10)),
        plot.subtitle = element_text(size = 13, margin = margin(b = 25)),
        plot.caption = element_text(size = 11))

figur5
ggsave("figur5_ola3.png", figur5, width = 12, height = 7, dpi = 200, bg = "white")


# 30. EKSTRA: PLS – VÆGTENE LAVES MED FORBRUGET
# PCA ser kun på X. PLS ser også på Y, når komponenten laves

set.seed(1)
pls_fit <- plsr(vaekst ~ ., data = pca_data, scale = TRUE, validation = "CV")
summary(pls_fit)

pls1    <- unclass(scores(pls_fit))[, 1]                      # 1. PLS-komponent
r2_pls1 <- summary(lm(pca_data$vaekst ~ pls1))$r.squared * 100
r2_pls1                                     # R² med 1 PLS-komponent
komp$r2_alene[1]                            # R² med 1 PCA-komponent (fra trin 26)

vaegt_pls <- pls_fit$loading.weights[, 1]^2                   # PLS-vægte (summerer til 1)
vaegt_tabel$pls <- vaegt_pls[vaegt_tabel$spm] * 100

sum(vaegt_pls)                              # tjek: skal give 1 (ellers er det de forkerte tal)

vaegt_tabel                                 # PCA-vægt og PLS-vægt side om side

# Mikro mod makro med begge metoder (hypotese: mikro vejer mest)
vaegt_tabel %>% group_by(type) %>% summarise(pca = sum(vaegt), pls = sum(pls))

# >>> SVAR: PLS giver R² 41,1 % mod PCA 31,2 % med 1 komponent
# >>> PLS: F10 vejer mest (19,4 %), så F4 (14,8 %) og F8 (11,2 %). F7 får 5,3 % (PCA: 0,05 %)
# >>> Mikroandel: PCA 63,92 % og PLS 63,87 % (ikke en fejl, de er bare næsten ens) -> begge peger på mikro