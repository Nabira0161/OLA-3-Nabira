# OLA3 – Opgave 2.4: DI's forudsigelse for 2016
# Kør OLA3_opgave1_1.R først (dkstat og dplyr skal være indlæst)

# ===============================================================
# OVERBLIK
#   Trin 35: hent forbruget igen, nu som niveau (mia. kr.) og ikke vækst
#   Trin 36: faktisk realvækst i hele 2016 mod hele 2015                -> SVAR 2.4
#
# DI forventede "lidt over 2 pct." realvækst i privatforbruget i 2016 (Baum 2016, s. 1)
# OBS: DI brugte privatforbruget i 2015-priser. Tallene er revideret siden
# ===============================================================

library(dkstat)
library(dplyr)


# 35. HENT FORBRUGET SOM NIVEAU

nkn1 <- dst_get_data("NKN1", TRANSAKT = "*", PRISENHED = "*", SÆSON = "*", Tid = "*")
names(nkn1) <- c("transakt", "prisenhed", "saeson", "tid", "vaerdi")

nkn1 <- nkn1 %>%
  filter(transakt  %in% c("P31S14D P.31 Husholdningernes forbrugsudgifter",
                          "P31S1MD P.31 Privatforbrug"),               # DI brugte privatforbruget
         prisenhed == "LKV_M 2020-priser, kædede værdier, (mia. kr.)",
         saeson    == "Y Sæsonkorrigeret") %>%
  mutate(aar = as.numeric(substr(tid, 1, 4)))


# 36. FAKTISK REALVÆKST I 2016

aarsforbrug <- nkn1 %>%
  filter(aar %in% c(2015, 2016)) %>%
  group_by(transakt, aar) %>%
  summarise(forbrug = sum(vaerdi), .groups = "drop")     # summen af de 4 kvartaler = hele året

aarsforbrug

vaekst_2016 <- aarsforbrug %>%
  group_by(transakt) %>%
  summarise(vaekst = (forbrug[aar == 2016] / forbrug[aar == 2015] - 1) * 100)

vaekst_2016                                 # realvækst i 2016 for husholdningerne og privatforbruget

# Krydstjek: gennemsnit af de 4 kvartalers årlige vækst i 2016 (fra opgave 1)
reg_data %>% filter(aar == 2016) %>% summarise(gns_vaekst = mean(vaekst))

# >>> SVAR 2.4: DI forventede lidt over 2 %. Faktisk blev det 3,32 % (husholdninger) og 3,28 % (privatforbrug)
# >>> Krydstjek: gennemsnit af kvartalerne = 3,33 %. DI undervurderede væksten med ca. 1,3 procentpoint

