# OLA3 – Opgave 2.1: PCA-regression
# Kør OLA3_opgave1_1.R til OLA3_opgave1_5.R først, så data og resultater ligger i R

# ===============================================================
# OVERBLIK
#   Trin 22: data til opgave 2: Y og alle 11 spørgsmål
#   Trin 23: multipel regression med alle 11 spørgsmål (viser problemet)
#   Trin 24: korrelation mellem spørgsmålene (multikollinearitet)
#   Trin 25: PCA-regression med pcr()                                 -> SVAR 2.1
#   Trin 26: R² for Y med 1 til 11 komponenter
#   Trin 27: Figur 4
#
# PCA vs. PCR (vigtigt til eksamen)
#   PCA = laver komponenter KUN ud fra spørgsmålene (X). Forbruget bruges ikke
#   PCR = bagefter bruger vi komponenten som X til at forklare forbruget (Y)
#   pcr() gør begge dele på samme tid
# ===============================================================

library(dplyr)
library(ggplot2)
library(pls)


# 22. DATA TIL OPGAVE 2: Y OG ALLE 11 SPØRGSMÅL

pca_data <- reg_data[, c("vaekst", spm_navne)]      # F6 og F8 er allerede vendt i trin 9
dim(pca_data)                               # 107 kvartaler og 12 kolonner (Y + 11 spørgsmål)


# 23. MULTIPEL REGRESSION MED ALLE 11 SPØRGSMÅL
# HVORFOR: data vælger selv vægtene. Men spørgsmålene ligner hinanden, så vægtene bliver ustabile

multi <- lm(vaekst ~ ., data = pca_data)    # punktum = alle andre kolonner som X
summary(multi)

koef <- summary(multi)$coefficients
koef_tabel <- data.frame(spm         = rownames(koef)[-1],     # [-1] = uden skæringen
                         koefficient = koef[-1, 1],
                         p_vaerdi    = koef[-1, 4]) %>%
  mutate(signifikant = p_vaerdi < 0.05)

# Korrelation for hvert spørgsmål ALENE med forbruget (efter vending af F6 og F8)
koef_tabel$kor_alene <- 0
for (i in 1:nrow(koef_tabel)) {
  koef_tabel$kor_alene[i] <- cor(pca_data[[koef_tabel$spm[i]]], pca_data$vaekst)
}

koef_tabel                                  # VIS modsigelsen: alene positiv, men i MLR negativ eller insignifikant
sum(koef_tabel$signifikant)                 # hvor mange er signifikante?
# >>> SVAR: R² = 58,6 %, men kun 3 af 11 er signifikante (F9, F10, F12)
# >>> F3, F5, F6 og F13 får negativ koefficient, selvom de ALENE er positive (0,14-0,48)
# >>> Fx F12 +0,23 og F13 -0,32, selvom de har korrelation 0,88 -> tegn på multikollinearitet


# 24. KORRELATION MELLEM SPØRGSMÅLENE
# Multikollinearitet = to spørgsmål bevæger sig sammen og forklarer det samme

kor <- round(cor(pca_data[, spm_navne]), 2)
kor
kor["F2", "F3"]                             # familiens økonomi i dag og om et år
kor["F12", "F13"]                           # spare op og økonomien lige nu
kor["F7", ]                                 # F7 ligner ikke de andre
# >>> SVAR: F2-F3 0,88, F12-F13 0,88, F2-F6 0,85, F4-F8 0,82. F7 mellem -0,37 og 0,28


# 25. PCA-REGRESSION
# scale = TRUE: alle spørgsmål får samme skala (gennemsnit 0, spredning 1)
#   spørgsmålene ligger allerede mellem -100 og 100, men Baum: "skriv det bare"
# validation = "CV": krydsvalidering. Den er tilfældig, derfor set.seed()

set.seed(1)
pcr_fit <- pcr(vaekst ~ ., data = pca_data, scale = TRUE, validation = "CV")
summary(pcr_fit)                            # TRAINING = % forklaret i X og i Y (vaekst)

explvar(pcr_fit)                            # % af spørgsmålenes variation, hver komponent forklarer
RMSEP(pcr_fit)                              # CV = forudsigelsesfejl for 0 til 11 komponenter
validationplot(pcr_fit, val.type = "MSEP")  # fejlen falder mest ved 1 komponent -> vi bruger 1 (som i undervisningen)
# >>> SVAR 2.1: 1. komponent forklarer 56,0 % af spørgsmålene (X) og 31,2 % af forbruget (Y)
# >>> CV-fejl: 2,75 uden komponenter -> 2,32 med 1 komponent = det største fald


# 26. R² FOR Y MED 1 TIL 11 KOMPONENTER
# HVORFOR: 1. komponent forklarer mest af X, men er den også bedst til Y? (feedback)

pc <- unclass(scores(pcr_fit))              # komponenternes værdi i hvert kvartal

komp <- data.frame(komponent = 1:11, x_forklaret = 0, r2_alene = 0, r2_samlet = 0)

for (k in 1:11) {
  komp$x_forklaret[k] <- explvar(pcr_fit)[[k]]                                    # % af X
  
  model_alene <- lm(pca_data$vaekst ~ pc[, k])                 # kun komponent k
  komp$r2_alene[k] <- summary(model_alene)$r.squared * 100
  
  model_samlet <- lm(pca_data$vaekst ~ pc[, 1:k])              # komponent 1 til k
  komp$r2_samlet[k] <- summary(model_samlet)$r.squared * 100
}

komp
# r2_samlet med 11 komponenter = samme R² som den multiple regression i trin 23 (tjek)
summary(multi)$r.squared * 100
# >>> SVAR: 1. komponent er bedst alene til Y (31,2 %), men 2. komponent er næsten lige så god (16,2 %)
# >>>       selvom den kun samler 16,7 % af X. 3. komponent samler 11 % af X, men kun 1,1 % af Y
# >>>       -> det, der varierer mest i spørgsmålene, er ikke det samme som det, der forklarer forbruget


# 27. FIGUR 4: HVAD FORKLARER KOMPONENTERNE AF X OG Y?

figur4_data <- rbind(
  data.frame(komponent = komp$komponent, maal = "Spørgsmålene (X)", pct = komp$x_forklaret),
  data.frame(komponent = komp$komponent, maal = "Forbruget (Y)",    pct = komp$r2_alene)
)

figur4 <- ggplot(figur4_data, aes(x = factor(komponent), y = pct, fill = maal)) +
  geom_col(position = "dodge", width = 0.7) +
  scale_fill_manual(values = c("Spørgsmålene (X)" = "grey60", "Forbruget (Y)" = "#1f9bd1")) +
  labs(title = paste0("1. komponent samler ", round(komp$x_forklaret[1]),
                      " % af spørgsmålene, men forklarer kun ", round(komp$r2_alene[1]), " % af forbruget"),
       subtitle = "Andel af variationen (%), som hver komponent forklarer alene",
       x = "Komponent", y = "Forklaret variation (%)", fill = NULL,
       caption = "Kilde: Danmarks Statistik (FORV1 og NKN1) og egne beregninger") +
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold", size = 17, margin = margin(b = 10)),
        plot.subtitle = element_text(size = 13, margin = margin(b = 25)),
        plot.caption = element_text(size = 11),
        legend.position = "bottom")

figur4
ggsave("figur4_ola3.png", figur4, width = 12, height = 7, dpi = 200, bg = "white")
