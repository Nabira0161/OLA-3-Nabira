# OLA3 - OPGAVE 3.2: VALIDERING AF MODELLEN
# Kør opgave 3.1 først.

library(tidyverse)


# 1. CONFUSION MATRIX - GRUNDMODELLEN

jul_kendt$p <- fitted(model_jul)

jul_kendt <- jul_kendt %>%
  mutate(pred = ifelse(p >= 0.5, 1, 0))

table(faktisk = jul_kendt$y,
      forudsagt = jul_kendt$pred)


# Beregn de fire typer af forudsigelser.

tp <- sum(jul_kendt$y == 1 & jul_kendt$pred == 1)
tn <- sum(jul_kendt$y == 0 & jul_kendt$pred == 0)
fp <- sum(jul_kendt$y == 0 & jul_kendt$pred == 1)
fn <- sum(jul_kendt$y == 1 & jul_kendt$pred == 0)

tp
tn
fp
fn

# Accuracy, sensitivity og specificity.

(tp + tn) / nrow(jul_kendt) * 100
tp / (tp + fn) * 100
tn / (tn + fp) * 100


# 2. CONFUSION MATRIX - ALLE KVARTALER + ÆNDRING

kv_valgt <- kv %>%
  filter(!is.na(x_aendring))

kv_valgt$p <- predict(
  m_kv_aend,
  newdata = kv_valgt,
  type = "response"
)

kv_valgt <- kv_valgt %>%
  mutate(pred = ifelse(p >= 0.5, 1, 0))

# Alle kvartaler.

table(faktisk = kv_valgt$y,
      forudsagt = kv_valgt$pred)

mean(kv_valgt$y == kv_valgt$pred) * 100

# Kun 4. kvartaler.

k4_valgt <- kv_valgt %>%
  filter(kvartal == 4)

table(faktisk = k4_valgt$y,
      forudsagt = k4_valgt$pred)

mean(k4_valgt$y == k4_valgt$pred) * 100


# 3. TEST MODELLERNE PÅ 2010-2025

test <- data.frame()

for (t in 2010:2025) {
  
  # Træningsdata: kun tidligere år.
  
  traen_aar <- jul_kendt %>%
    filter(aar < t)
  
  traen_kv <- kv %>%
    filter(aar < t)
  
  # Testdata: året vi vil forudsige.
  
  aaret <- jul_kendt %>%
    filter(aar == t)
  
  aaret_kv <- kv %>%
    filter(aar == t, kvartal == 4)
  
  
  # Grundmodel.
  
  test_grund <- glm(y ~ x,
                    data = traen_aar,
                    family = binomial)
  
  p_grund <- predict(test_grund,
                     newdata = aaret,
                     type = "response")
  
  
  # Alle kvartaler.
  
  test_kv <- glm(y ~ x_niveau,
                 data = traen_kv,
                 family = binomial)
  
  p_kv <- predict(test_kv,
                  newdata = aaret_kv,
                  type = "response")
  
  
  # Ændring i tilliden.
  
  test_aend <- glm(y ~ x_aendring,
                   data = traen_aar,
                   family = binomial)
  
  p_aend <- predict(test_aend,
                    newdata = aaret,
                    type = "response")
  
  
  # Alle kvartaler + ændring.
  
  test_kv_aend <- glm(y ~ x_aendring,
                      data = traen_kv,
                      family = binomial)
  
  p_kv_aend <- predict(test_kv_aend,
                       newdata = aaret_kv,
                       type = "response")
  
  
  # Grænse baseret på tidligere ja-år.
  
  graense <- mean(traen_aar$y)
  
  
  # Oktober.
  
  test_okt <- glm(y ~ x_okt,
                  data = traen_aar,
                  family = binomial)
  
  p_okt <- predict(test_okt,
                   newdata = aaret,
                   type = "response")
  
  
  # Lineær regression.
  
  test_lin <- lm(vaekst ~ x, data = traen_aar)
  
  lin <- predict(test_lin, newdata = aaret)
  
  
  # Gem årets forudsigelser.
  
  test <- bind_rows(test, data.frame(
    aar = t,
    y = aaret$y,
    grund = ifelse(p_grund >= 0.5, 1, 0),
    alle_kv = ifelse(p_kv >= 0.5, 1, 0),
    aendring = ifelse(p_aend >= 0.5, 1, 0),
    alle_kv_aend = ifelse(p_kv_aend >= 0.5, 1, 0),
    graense = ifelse(p_grund >= graense, 1, 0),
    oktober = ifelse(p_okt >= 0.5, 1, 0),
    lineaer = ifelse(lin > 0, 1, 0),
    gaet = ifelse(mean(traen_aar$y) >= 0.5, 1, 0)
  ))
}

test
dim(test)

table(test$y)


# 4. CONFUSION MATRIX I TESTPERIODEN

# Grundmodellen.

table(faktisk = test$y,
      forudsagt = test$grund)

# Alle kvartaler + ændring.

table(faktisk = test$y,
      forudsagt = test$alle_kv_aend)


# 5. SAMMENLIGN MODELLERNES RESULTATER

modeller <- c(
  "grund",
  "alle_kv",
  "aendring",
  "alle_kv_aend",
  "graense",
  "oktober",
  "lineaer",
  "gaet"
)

maal <- data.frame()

for (m in modeller) {
  
  pred <- test[[m]]
  
  tp <- sum(test$y == 1 & pred == 1)
  tn <- sum(test$y == 0 & pred == 0)
  fp <- sum(test$y == 0 & pred == 1)
  fn <- sum(test$y == 1 & pred == 0)
  
  maal <- bind_rows(maal, data.frame(
    model = m,
    rigtige = tp + tn,
    accuracy = (tp + tn) / nrow(test) * 100,
    sensitivity = tp / (tp + fn) * 100,
    specificity = tn / (tn + fp) * 100
  ))
}

maal <- maal %>%
  arrange(desc(accuracy))

maal


# 6. HVILKE ÅR RAMMER MODELLERNE FORKERT?

test %>%
  filter(grund != y) %>%
  select(aar, y, grund)

test %>%
  filter(alle_kv_aend != y) %>%
  select(aar, y, alle_kv_aend)


# 7. DEN VALGTE MODELS PROGNOSE FOR 2026

prognose_2026 %>%
  filter(model == "Alle kvartaler + ændring")