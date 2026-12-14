# OLA3 - OPGAVE 3.1: JULEHANDEL I 2026
# Kør opgave 1.1 til 1.4 først.

library(tidyverse)


# 1. BEREGN DST'S FORBRUGERTILLIDSINDIKATOR

jul_data <- forv1_kvt %>%
  left_join(forbrug, by = c("aar", "kvartal")) %>%
  mutate(
    DST = (F2 + F3 + F4 + F5 + F9) / 5,
    indikator = (F4 + F7 + F9 + F10 + F12) / 5
  ) %>%
  arrange(aar, kvartal)

head(jul_data)
tail(jul_data)


# 2. FORBRUGSVÆKST I 4. KVARTAL

k4 <- jul_data %>%
  filter(kvartal == 4) %>%
  select(aar, vaekst)

head(k4)


# 3. FORBRUGERTILLID I 3. KVARTAL

k3 <- jul_data %>%
  filter(kvartal == 3) %>%
  select(aar, DST, indikator)

head(k3)


# 4. FORBRUGERTILLID I OKTOBER

okt <- forv1 %>%
  filter(
    mdr == 10,
    substr(INDIKATOR, 1, 3) %in%
      c("F2 ", "F3 ", "F4 ", "F5 ", "F9 ")
  ) %>%
  group_by(aar) %>%
  summarise(x_okt = mean(value), .groups = "drop")

head(okt)


# 5. SAML DATA MED ET ÅR PR. RÆKKE

jul <- k3 %>%
  left_join(k4, by = "aar") %>%
  left_join(okt, by = "aar") %>%
  arrange(aar) %>%
  mutate(
    y = ifelse(vaekst > 0, 1, 0),
    x = DST,
    x_aendring = DST - lag(DST)
  )

head(jul)
tail(jul)


# Opdel i kendte år og året, vi vil forudsige.

jul_kendt <- jul %>%
  filter(!is.na(y))

jul_2026 <- jul %>%
  filter(aar == 2026)

nrow(jul_kendt)
jul_2026


# 6. DATA MED ALLE KVARTALER

kv_alle <- jul_data %>%
  arrange(aar, kvartal) %>%
  mutate(
    x_niveau = lag(DST),
    x_aendring = lag(DST) - lag(DST, 5),
    y = ifelse(vaekst > 0, 1, 0)
  )

kv <- kv_alle %>%
  filter(!is.na(y), !is.na(x_niveau))

kv_2026 <- kv_alle %>%
  filter(aar == 2026, kvartal == 4)

nrow(kv)
kv_2026


# 7. FORDELING AF 1 OG 0

# Kun julehandel (4. kvartal).

table(jul_kendt$y)
mean(jul_kendt$y) * 100

# Alle kvartaler.

table(kv$y)
mean(kv$y) * 100

# År uden vækst i julehandlen.

jul_kendt %>%
  filter(y == 0) %>%
  select(aar, vaekst)


# 8. GRUNDMODEL - LOGISTISK REGRESSION

model_jul <- glm(
  y ~ x,
  data = jul_kendt,
  family = binomial
)

summary(model_jul)

# Odds ratio.

exp(coef(model_jul))


# 9. ALTERNATIVE MODELLER

# Alle kvartaler.

m_kv <- glm(
  y ~ x_niveau,
  data = kv,
  family = binomial
)

# Ændring i forbrugertilliden.

m_aend <- glm(
  y ~ x_aendring,
  data = jul_kendt,
  family = binomial
)

# Alle kvartaler og ændring i tilliden.

m_kv_aend <- glm(
  y ~ x_aendring,
  data = kv,
  family = binomial
)

# Forbrugertilliden i oktober.

m_okt <- glm(
  y ~ x_okt,
  data = jul_kendt,
  family = binomial
)

summary(m_kv)
summary(m_aend)
summary(m_kv_aend)
summary(m_okt)


# 10. SANDSYNLIGHED FOR STØRRE JULEHANDEL I 2026

sandsynlighed <- predict(
  model_jul,
  newdata = jul_2026,
  type = "response"
)

sandsynlighed * 100


# 11. SAMMENLIGN ALLE MODELLER

prognose_2026 <- data.frame(
  model = c(
    "Grundmodel",
    "Alle kvartaler",
    "Ændring i tilliden",
    "Alle kvartaler + ændring",
    "Grænse = andel ja",
    "Oktober"
  ),
  p = c(
    sandsynlighed,
    predict(m_kv, newdata = kv_2026, type = "response"),
    predict(m_aend, newdata = jul_2026, type = "response"),
    predict(m_kv_aend, newdata = kv_2026, type = "response"),
    sandsynlighed,
    predict(m_okt, newdata = jul_2026, type = "response")
  ) * 100,
  graense = c(
    50, 50, 50, 50,
    mean(jul_kendt$y) * 100,
    50
  )
)

prognose_2026 <- prognose_2026 %>%
  mutate(
    svar = ifelse(p >= graense, "Ja", "Nej")
  )

prognose_2026


# 12. SAMMENLIGN 2025 OG 2026

jul %>%
  filter(aar %in% c(2025, 2026)) %>%
  select(aar, DST, x_aendring, x_okt, vaekst, y)