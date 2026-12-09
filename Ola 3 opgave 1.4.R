# OLA3 – Opgave 1.4: Forudsigelse
# Kør OLA3_opgave1_1.R til OLA3_opgave1_3.R først, så data og resultater ligger i R

# ===============================================================
# OVERBLIK
#   Trin 17: simpel regression med den valgte indikator
#   Trin 18: prognose for 2026K4 (forbruget er ikke udgivet endnu)   -> SVAR 1.4
#   Trin 18b: validering: forudsig 2026K3 og sammenlign med det faktiske tal
#   Trin 18c: kontrol: samme prognose med kun 4. kvartaler
#   Trin 19: Figur 3
# ===============================================================

library(dplyr)
library(ggplot2)

# 17. SIMPEL REGRESSION MED DEN VALGTE INDIKATOR

data$indikator     <- rowMeans(data[, valgt])
reg_data$indikator <- rowMeans(reg_data[, valgt])

model_valgt <- lm(vaekst ~ indikator, data = reg_data)
summary(model_valgt)
# >>> SVAR: vaekst = 0,373 + 0,267 * indikator, R² = 0,501, hældningen signifikant (p < 0,001)
# 1 point højere indikator -> i gennemsnit 0,27 procentpoint højere realvækst


# 18. FORUDSIG KVARTALER UDEN FORBRUG ENDNU

# ny = kvartaler hvor FORV1 findes, men forbruget ikke er udgivet endnu (2026K4)
ny <- data %>% filter(is.na(vaekst))
ny %>% select(aar, kvartal, indikator)

prognose <- predict(model_valgt, newdata = ny, interval = "prediction")
cbind(ny %>% select(aar, kvartal), round(prognose, 2))
# interval = "prediction" -> 95 %-interval for et nyt kvartal (fit = bud, lwr/upr = grænser)
# >>> SVAR 1.4: 2026K4 = 0,79 % (-3,09 til 4,66). Bygger kun på oktober og november


# 18b. VALIDERING: FORUDSIG SIDSTE KENDTE KVARTAL (2026K3), SOM OM VI IKKE KENDTE DET

traen <- reg_data %>% filter(!(aar == 2026 & kvartal == 3))   # alle kvartaler undtagen 2026K3
test  <- reg_data %>% filter(aar == 2026 & kvartal == 3)      # kun 2026K3

model_traen <- lm(vaekst ~ indikator, data = traen)

predict(model_traen, newdata = test, interval = "prediction")  # modellens bud
test$vaekst                                                     # faktisk vækst
# >>> SVAR: modellen siger 1,15 % (-2,74 til 5,04), faktisk 2026K3 = 1,81 % -> inden for intervallet, 0,66 procentpoint for lavt
# OBS: kombinationen er valgt med 2026K3 med, så testen er ikke helt ren


# 18c. KONTROL: MODEL MED KUN 4. KVARTALER
# HVORFOR: giver det et andet bud på K4, hvis modellen kun laves på tidligere 4. kvartaler?
# Y er allerede K4 mod K4 året før og sæsonkorrigeret, så hovedmodellen bruger alle kvartaler

kun_k4 <- reg_data %>% filter(kvartal == 4)
nrow(kun_k4)                                # antal 4. kvartaler (færre data end 107)

model_k4 <- lm(vaekst ~ indikator, data = kun_k4)
summary(model_k4)$r.squared                 # R² kun for K4

predict(model_k4, newdata = ny, interval = "prediction")   # bud på 2026K4 med kun K4-data
# >>> SVAR: 26 kvartaler, R² = 68 %, 2026K4 = 1,04 % (-2,68 til 4,75)
# >>> Tæt på hovedmodellens 0,79 % -> begge siger svag positiv vækst. Hovedmodellen beholdes (107 obs. mod 26)


# 19. FIGUR 3: FAKTISK VÆKST, MODELLEN OG PROGNOSEN

reg_data$model <- fitted(model_valgt)                        # modellens værdier for de kendte kvartaler
reg_data$x     <- reg_data$aar + (reg_data$kvartal - 1) / 4   # kvartal som tal på x-aksen, fx 2026K3 = 2026,5

ny_figur <- cbind(ny %>% select(aar, kvartal), prognose) %>%
  mutate(x = aar + (kvartal - 1) / 4)

figur3 <- ggplot(reg_data, aes(x = x)) +
  geom_hline(yintercept = 0, color = "grey70") +
  geom_line(aes(y = vaekst, color = "Faktisk vækst"), linewidth = 0.6) +
  geom_line(aes(y = model, color = "Modellen"), linewidth = 0.6) +
  geom_errorbar(data = ny_figur, aes(ymin = lwr, ymax = upr), width = 0.3, color = "#1f9bd1") +
  geom_point(data = ny_figur, aes(y = fit), color = "#1f9bd1", size = 2) +
  scale_color_manual(values = c("Faktisk vækst" = "grey40", "Modellen" = "#1f9bd1")) +
  scale_x_continuous(breaks = seq(2000, 2026, 2)) +
  labs(title = "Indikatoren følger forbrugets udsving, men rammer ikke de største chok",
       subtitle = "Årlig realvækst i husholdningernes forbrug og modellens værdier. Punkt = prognose med 95 %-interval",
       x = "Årstal", y = "Årlig realvækst (%)", color = NULL,
       caption = "Kilde: Danmarks Statistik (FORV1 og NKN1) og egne beregninger") +
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold", size = 17, margin = margin(b = 10)),
        plot.subtitle = element_text(size = 13, margin = margin(b = 25)),
        plot.caption = element_text(size = 11),
        legend.position = "bottom")

figur3
ggsave("figur3_ola3.png", figur3, width = 12, height = 7, dpi = 200, bg = "white")
