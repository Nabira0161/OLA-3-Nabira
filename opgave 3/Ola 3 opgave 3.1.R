# OLA3 – Opgave 3.1: Bliver julehandlen større i 2026 end i 2025?
# Kør OLA3_opgave1_1.R til OLA3_opgave1_4.R først, så forv, data, reg_data og indikator ligger i R

# ===============================================================
# OVERBLIK
#   Trin 37: Y og X med et år pr. række (+ ændring i tilliden og oktober)
#   Trin 38: samme data med alle kvartaler
#   Trin 39: fordelingen af 1 og 0 (feedback: start her)
#   Trin 40: grundmodellen: logistisk regression
#   Trin 41: forbedringer af grundmodellen
#   Trin 42: sandsynlighed for større julehandel i 2026 med hver model  -> SVAR 3.1
#   Trin 43: Figur 7
#
# Y = 1, hvis husholdningernes reale forbrug i 4. kvartal er større end i 4. kvartal året før
# X = DST's forbrugertillidsindikator i 3. kvartal samme år (kendt før julehandlen)
# Julehandel = hele forbruget i 4. kvartal (NKN1 har ikke julehandlen for sig)
#
# Grundmodellen og fire forbedringer (alle bruger DST's indikator):
#   1. Alle kvartaler: flere data at lære af (feedback: "valider på alle kvartaler")
#   2. Ændring som X: Y er en ændring fra året før, så X bliver også en ændring
#   3. Grænse = andelen af ja i stedet for 50 % (feedback: andelen er udgangspunktet)
#   4. Oktober: første måned i 4. kvartal, tættere på julehandlen
# ===============================================================

library(dplyr)
library(ggplot2)


# 37. Y OG X: ET ÅR PR. RÆKKE

k4 <- data %>% filter(kvartal == 4) %>% select(aar, vaekst)            # julehandlen: vækst i 4. kvartal
k3 <- data %>% filter(kvartal == 3) %>% select(aar, DST, indikator)    # forbrugertillid i 3. kvartal

okt <- forv %>%
  filter(mdr == 10, spm %in% c("F2", "F3", "F4", "F5", "F9")) %>%     # DST's fem spørgsmål i oktober
  group_by(aar) %>%
  summarise(x_okt = mean(vaerdi))

jul <- k3 %>%
  left_join(k4, by = "aar") %>%
  left_join(okt, by = "aar") %>%
  arrange(aar) %>%
  mutate(y          = ifelse(vaekst > 0, 1, 0),        # grænsen er 0, så den bruger ikke data fra testårene
         x_aendring = DST - lag(DST))                  # 3. kvartal i år minus 3. kvartal sidste år

jul$x <- jul$DST                            # >>> EKSAMEN: skift X her, fx jul$x <- jul$indikator

jul_kendt <- jul %>% filter(!is.na(y))      # årene hvor julehandlen er kendt
jul_2026  <- jul %>% filter(aar == 2026)    # året der skal forudsiges
nrow(jul_kendt)                             # antal år
tail(jul %>% select(aar, DST, x_aendring, x_okt, vaekst, y), 3)   # 2026 har X, men ingen Y endnu


# 38. SAMME DATA MED ALLE KVARTALER
# Tilliden i kvartalet før skal forudsige, om forbruget vokser i forhold til samme kvartal året før

kv_alle <- data %>%
  arrange(aar, kvartal) %>%
  mutate(x_niveau   = lag(DST, 1),                     # tilliden i kvartalet før (for K4 = K3)
         x_aendring = lag(DST, 1) - lag(DST, 5),       # ændring fra samme kvartal året før
         y          = ifelse(vaekst > 0, 1, 0))

kv      <- kv_alle %>% filter(!is.na(y), !is.na(x_niveau))
kv_2026 <- kv_alle %>% filter(aar == 2026, kvartal == 4)
nrow(kv)                                    # antal kvartaler


# 39. FORDELINGEN AF 1 OG 0

table(jul_kendt$y)                          # 4. kvartaler: hvor mange år med 1 og 0?
mean(jul_kendt$y) * 100                     # % af årene med større julehandel
table(kv$y)                                 # alle kvartaler
mean(kv$y) * 100                            # % af alle kvartaler med vækst

jul_kendt %>% filter(y == 0) %>% select(aar, vaekst)  

# årene hvor julehandlen ikke steg
# >>> SVAR: 21 år med 1 og 5 år med 0 (2000, 2008, 2009, 2022, 2023) -> udgangspunktet er 80,8 %
# >>> Alle kvartaler: 82 af 106 med vækst (77,4 %), 24 uden -> næsten samme andel, men 5 gange så mange 0'er


# 40. GRUNDMODELLEN: LOGISTISK REGRESSION
# glm med family = binomial giver en sandsynlighed mellem 0 og 1 i stedet for en vækstrate

model_jul <- glm(y ~ x, family = binomial, data = jul_kendt)
summary(model_jul)
# positiv koefficient = højere forbrugertillid giver større sandsynlighed for større julehandel
# >>> SVAR: koefficient 0,163 (p = 0,030) -> signifikant på 5 %-niveau


# 41. FORBEDRINGER AF GRUNDMODELLEN

m_kv      <- glm(y ~ x_niveau, family = binomial, data = kv)               # 1. alle kvartaler
m_aend    <- glm(y ~ x_aendring, family = binomial, data = jul_kendt)      # 2. ændring som X
m_kv_aend <- glm(y ~ x_aendring, family = binomial, data = kv)             # 1 + 2 sammen
m_okt     <- glm(y ~ x_okt, family = binomial, data = jul_kendt)           # 4. oktober
# 3. (grænse = andel ja) bruger grundmodellen, kun grænsen er anderledes

summary(m_kv)
summary(m_aend)
summary(m_kv_aend)
summary(m_okt)

# >>> SVAR: 1. alle kvartaler:      0,117 (p < 0,001) -> signifikant
# >>>       2. ændring (kun K4):    0,060 (p = 0,24)  -> IKKE signifikant
# >>>       1 + 2 sammen:           0,064 (p = 0,021) -> signifikant
# >>>       4. oktober:             0,127 (p = 0,045) -> signifikant (lige under 5 %)
# >>> Alle har positivt fortegn: højere (eller stigende) tillid -> større sandsynlighed for vækst


# 42. SANDSYNLIGHED FOR STØRRE JULEHANDEL I 2026 MED HVER MODEL

jul_2026$x                                  # DST's forbrugertillid i 2026K3

sandsynlighed <- predict(model_jul, newdata = jul_2026, type = "response")   # grundmodellen

prognose_2026 <- data.frame(
  model   = c("Grundmodel", "Alle kvartaler", "Ændring i tilliden", "Alle kvartaler + ændring",
              "Grænse = andel ja", "Oktober"),
  p       = c(sandsynlighed,
              predict(m_kv,      newdata = kv_2026,  type = "response"),
              predict(m_aend,    newdata = jul_2026, type = "response"),
              predict(m_kv_aend, newdata = kv_2026,  type = "response"),
              sandsynlighed,
              predict(m_okt,     newdata = jul_2026, type = "response")) * 100,
  graense = c(50, 50, 50, 50, mean(jul_kendt$y) * 100, 50)
)

prognose_2026 <- prognose_2026 %>%
  mutate(svar = ifelse(p >= graense, "Ja, større end 2025", "Nej, ikke større end 2025"))

prognose_2026

# >>> SVAR 3.1: grundmodellen: -13,8 i 2026K3 -> 39,2 % -> NEJ
# >>> Alle kvartaler 47,2 % NEJ | Ændring 88,3 % JA | Alle kvartaler + ændring 82,7 % JA
# >>> Grænse = andel ja: 39,2 % < 80,8 % NEJ | Oktober 44,7 % NEJ
# >>> Niveau-modellerne siger nej (tilliden er lav), ændrings-modellerne siger ja (tilliden steg 3,4 point fra 2025)
# >>> Hvilken model man skal stole på, afgør testen i 3.2
# >>> OBS: i 2025 var indikatoren endnu lavere (-17,2), men julehandlen steg alligevel med 2,4 %


# 43. FIGUR 7: GRUNDMODELLENS SANDSYNLIGHEDSKURVE OG 2026

kurve <- data.frame(x = seq(min(jul$x), max(jul$x), length.out = 100))
kurve$p <- predict(model_jul, newdata = kurve, type = "response")

tekst_2026 <- paste0("2026: ", round(sandsynlighed * 100), " %")

figur7 <- ggplot() +
  geom_hline(yintercept = 50, linetype = "dashed", color = "grey30") +             # grænsen på 50 %
  geom_line(data = kurve, aes(x = x, y = p * 100), color = "#1f9bd1", linewidth = 1) +
  geom_point(data = jul_kendt, aes(x = x, y = y * 100), color = "grey40", size = 2) +
  annotate("point", x = jul_2026$x, y = sandsynlighed * 100, color = "#1f9bd1", size = 4) +
  annotate("text", x = jul_2026$x, y = sandsynlighed * 100, label = tekst_2026, vjust = -1.2, size = 4) +
  labs(title = paste0("Grundmodellen giver ", round(sandsynlighed * 100),
                      " % sandsynlighed for større julehandel i 2026"),
       subtitle = "Kurve = modellens sandsynlighed. Grå punkter = faktiske år (100 = større, 0 = ikke større)",
       x = "DST's forbrugertillid i 3. kvartal (nettotal)", y = "Sandsynlighed for større julehandel (%)",
       caption = "Kilde: Danmarks Statistik (FORV1 og NKN1) og egne beregninger") +
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold", size = 17, margin = margin(b = 10)),
        plot.subtitle = element_text(size = 13, margin = margin(b = 25)),
        plot.caption = element_text(size = 11))

figur7
ggsave("figur7_ola3.png", figur7, width = 12, height = 7, dpi = 200, bg = "white")