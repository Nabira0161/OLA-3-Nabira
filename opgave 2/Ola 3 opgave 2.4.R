
# OLA3 - OPGAVE 2.4: DI'S FORUDSIGELSE FOR 2016
# Kør de tidligere opgaver først.

library(dkstat)
library(tidyverse)


# 1. UNDERSØG METADATA

nkn1_meta <- dst_meta(table = "NKN1", lang = "da")

nkn1_meta$values$TRANSAKT
nkn1_meta$values$PRISENHED
nkn1_meta$values[["SÆSON"]]


# 2. HENT FORBRUGSDATA FOR 2015 OG 2016

nkn1_query <- list(
  TRANSAKT = c(
    "P.31 Husholdningernes forbrugsudgifter",
    "P.31 Privatforbrug"
  ),
  PRISENHED = "2020-priser, kædede værdier, (mia. kr.)",
  `SÆSON` = "Sæsonkorrigeret",
  Tid = c(
    "2015K1", "2015K2", "2015K3", "2015K4",
    "2016K1", "2016K2", "2016K3", "2016K4"
  )
)

nkn1 <- dst_get_data(
  table = "NKN1",
  query = nkn1_query,
  lang = "da",
  parse_dst_tid = FALSE
)

head(nkn1)
dim(nkn1)

sum(is.na(nkn1$value))
sum(duplicated(nkn1))


# 3. OPRET ÅRSTAL

nkn1 <- nkn1 %>%
  mutate(aar = as.numeric(substr(TID, 1, 4)))

head(nkn1)


# 4. BEREGN DET SAMLEDE ÅRLIGE FORBRUG

aarsforbrug <- nkn1 %>%
  group_by(TRANSAKT, aar) %>%
  summarise(
    forbrug = sum(value),
    kvartaler = n(),
    .groups = "drop"
  )

aarsforbrug


# 5. BEREGN REALVÆKSTEN I 2016

vaekst_2016 <- aarsforbrug %>%
  group_by(TRANSAKT) %>%
  arrange(aar) %>%
  mutate(vaekst = (forbrug / lag(forbrug) - 1) * 100) %>%
  filter(aar == 2016) %>%
  ungroup()

vaekst_2016


# 6. SAMMENLIGN MED DI'S FORUDSIGELSE

# DI forventede lidt over 2 %.

vaekst_2016 %>%
  select(TRANSAKT, vaekst)


# 7. KRYDSTJEK MED OPGAVE 1

reg_data %>%
  filter(aar == 2016) %>%
  summarise(gns_vaekst = mean(vaekst))

