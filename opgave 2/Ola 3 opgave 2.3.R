# OLA3 – Opgave 2.3: Forudsig forbruget i 2026K3 med PCA-vægtene
# Kør OLA3_opgave1_1.R til OLA3_opgave2_2.R først, så data og vaegt ligger i R

# ===============================================================
# OVERBLIK
#   Trin 31: PCA-indikator = vægtet sum af spørgsmålene (vægte fra 2.2)
#   Trin 32: forudsig 2026K3, som om vi ikke kendte den                -> SVAR 2.3
#   Trin 33: hvorfor er resultatet underligt? Se spørgsmålene i 2026K3
#   Trin 34: Figur 6
#
# Opgaven blev stillet, før 2026K3 var udgivet. Nu kender vi den faktiske vækst (1,81 %),
# så vi kan se, hvor godt PCA-vægtene rammer
# ===============================================================

library(dplyr)
library(ggplot2)


# 31. PCA-INDIKATOR: VÆGTET SUM AF SPØRGSMÅLENE
# indikator = vægt_F2 * F2 + vægt_F3 * F3 + ... (i opgave 1 havde alle samme vægt)

data$pca_ind     <- 0
reg_data$pca_ind <- 0

for (s in spm_navne) {
  data$pca_ind     <- data$pca_ind     + vaegt[[s]] * data[[s]]
  reg_data$pca_ind <- reg_data$pca_ind + vaegt[[s]] * reg_data[[s]]
}

tail(reg_data %>% select(aar, kvartal, pca_ind, indikator), 4)   # PCA-indikator og vores indikator


# 32. FORUDSIG 2026K3, SOM OM VI IKKE KENDTE DEN (samme metode som trin 18b)

traen <- reg_data %>% filter(!(aar == 2026 & kvartal == 3))   # alle kvartaler undtagen 2026K3
test  <- reg_data %>% filter(aar == 2026 & kvartal == 3)      # kun 2026K3

model_pca <- lm(vaekst ~ pca_ind, data = traen)
summary(model_pca)$r.squared                # R² for PCA-indikatoren

pca_prognose <- predict(model_pca, newdata = test, interval = "prediction")
pca_prognose                                # PCA-indikatorens bud på 2026K3

model_vores    <- lm(vaekst ~ indikator, data = traen)
vores_prognose <- predict(model_vores, newdata = test, interval = "prediction")
vores_prognose                              # vores indikator fra opgave 1 (samme som trin 18b)

test$vaekst                                 # faktisk vækst i 2026K3
# OBS: vægtene er lavet med 2026K3 med i data, så testen er ikke helt ren
# >>> SVAR 2.3: PCA-indikatoren siger -0,44 % (-5,18 til 4,30), vores 1,15 %, faktisk 1,81 %
# >>> PCA rammer den forkerte retning (fald), selvom forbruget voksede. R² for PCA-indikatoren = 27,0 %


# 33. HVORFOR ER RESULTATET UNDERLIGT? SPØRGSMÅLENE I 2026K3
# Sammenlign hvert spørgsmål i 2026K3 med dets gennemsnit og dets PCA-vægt

forklar <- data.frame(spm = spm_navne, vaerdi_k3 = 0, gennemsnit = 0, vaegt = 0)

for (i in 1:length(spm_navne)) {
  forklar$vaerdi_k3[i]  <- test[[spm_navne[i]]]
  forklar$gennemsnit[i] <- mean(reg_data[[spm_navne[i]]])
  forklar$vaegt[i]      <- vaegt[[spm_navne[i]]] * 100
}

forklar <- forklar %>%
  mutate(forskel = vaerdi_k3 - gennemsnit) %>%
  arrange(desc(vaegt))

forklar
# >>> SVAR: F6 (priser i dag, vendt) ligger 28 point under gennemsnittet og vejer 11,9 % -> trækker ned
# >>>       F4, F5, F3 og F2 ligger også klart under gennemsnittet -> trækker ned
# >>>       F7 ligger 18 point OVER gennemsnittet, men vejer kun 0,05 % -> tæller ikke med
# >>>       F10, F12 og F13 (køb og opsparing) ligger tæt på gennemsnittet
# >>> MULIG FORKLARING: når folk forventer højere priser om et år (F7 høj), kan de vælge at købe nu
# >>>       i stedet for at vente. Det kan hjælpe med at forklare, hvorfor forbruget voksede
# >>>       Men: F9 (fordelagtigt at købe nu) ligger UNDER gennemsnittet, så data viser det ikke direkte
# >>>       -> en mulig forklaring, ikke bevist
# Mulige forklaringer til diskussionen:
#   1. PCA-vægtene er lavet UDEN forbruget. De viser, hvad spørgsmålene har til fælles, ikke hvad der forklarer Y
#   2. Et spørgsmål kan ligge højt i 2026K3 (fx F7), men få næsten ingen vægt
#   3. Vægtene er lavet på standardiserede spørgsmål, men ganges på de rå spørgsmål
#   4. Kvadrerede loadings mister fortegnet


# 34. FIGUR 6: PROGNOSER FOR 2026K3 MOD DEN FAKTISKE VÆKST

figur6_data <- data.frame(
  model = c("PCA-indikator", "Vores indikator (opgave 1)"),
  fit   = c(pca_prognose[1, "fit"], vores_prognose[1, "fit"]),
  lwr   = c(pca_prognose[1, "lwr"], vores_prognose[1, "lwr"]),
  upr   = c(pca_prognose[1, "upr"], vores_prognose[1, "upr"])
)

faktisk_tekst <- paste0("Faktisk: ", format(round(test$vaekst, 2), decimal.mark = ","), " %")

figur6 <- ggplot(figur6_data, aes(x = fit, y = model)) +
  geom_vline(xintercept = 0, color = "grey70") +
  geom_vline(xintercept = test$vaekst, linetype = "dashed", color = "grey30") +   # faktisk vækst
  geom_errorbar(aes(xmin = lwr, xmax = upr), width = 0.15, color = "#1f9bd1") +
  geom_point(size = 3, color = "#1f9bd1") +
  annotate("text", x = test$vaekst, y = 2.45, label = faktisk_tekst, hjust = -0.1, size = 4) +   # efter punkterne
  labs(title = "Vores indikator rammer tættere på det faktiske forbrug end PCA-indikatoren",
       subtitle = "Forudsagt årlig realvækst i 2026K3 med 95 %-interval. Stiplet linje = faktisk vækst",
       x = "Årlig realvækst (%)", y = NULL,
       caption = "Kilde: Danmarks Statistik (FORV1 og NKN1) og egne beregninger") +
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold", size = 17, margin = margin(b = 10)),
        plot.subtitle = element_text(size = 13, margin = margin(b = 25)),
        plot.caption = element_text(size = 11))

figur6
ggsave("figur6_ola3.png", figur6, width = 12, height = 5, dpi = 200, bg = "white")
