# OLA3 – Opgave 1.1: Data og kombinationsalgoritme
# Data: FORV1 (forbrugerforventninger) og NKN1 (husholdningernes forbrug), nyeste data

# ===============================================================
# OVERBLIK – HVAD SKER DER I DETTE SCRIPT?
#   Trin 1-4:  hent FORV1 og lav kvartalsgennemsnit af hvert spørgsmål  -> X
#   Trin 5-6:  hent NKN1 og beregn årlig realvækst i forbruget          -> Y
#   Trin 7:    sæt X og Y sammen på år og kvartal
#   Trin 8-9:  korrelation og vending af F6 og F8
#   Trin 10:   lav alle 2047 kombinationer af spørgsmålene              -> SVAR 1.1
#
# VIGTIGE OBJEKTER
#   data          = alle kvartaler, også dem uden forbrug endnu (bruges til prognosen)
#   reg_data      = kun kvartaler med kendt forbrug (bruges til regressionerne)
#   kombinationer = liste med alle 2047 kombinationer
# ===============================================================

library(dkstat)
library(dplyr)
library(tidyr)
library(ggplot2)


# ---------------------------------------------------------------
# DATAINDSAMLING OG RENSNING (trin 1-7)
# ---------------------------------------------------------------

# 1. HENT FORBRUGERFORVENTNINGER (FORV1)
# Danmarks Statistiks månedlige spørgeskema. F1 = DST's indikator, F2-F13 = de enkelte spørgsmål

forv <- dst_get_data("FORV1", INDIKATOR = "*", Tid = "*")
names(forv) <- c("indikator", "tid", "vaerdi")

unique(forv$indikator)                     # alle spørgsmål
max(forv$tid)                              # seneste måned


# 2. SPØRGSMÅLETS NUMMER, ÅR OG KVARTAL

forv <- forv %>%
  mutate(
    spm     = sub(" .*", "", indikator),                  # "F2 Familiens ..." -> "F2"
    aar     = as.numeric(substr(tid, 1, 4)),
    mdr     = as.numeric(substr(tid, 6, 7)),
    kvartal = ifelse(mdr <= 3, 1, ifelse(mdr <= 6, 2, ifelse(mdr <= 9, 3, 4)))
  ) %>%
  filter(aar >= 2000)

unique(forv$spm)


# 3. FRA MÅNEDER TIL KVARTALER
# HVORFOR: forbruget findes kun pr. kvartal, så spørgsmålene skal også være pr. kvartal

forv_kv <- forv %>%
  group_by(spm, aar, kvartal) %>%
  summarise(vaerdi = mean(vaerdi), maaneder = n(), .groups = "drop")

forv_kv %>% filter(spm == "F2") %>% tail(3)            # måneder i de sidste kvartaler


# 4. ET SPØRGSMÅL PR. KOLONNE

# F1 er DST's indikator, F11 mangler nyere data, så F11 tages ud
spm_bred <- forv_kv %>%
  filter(spm != "F11") %>%
  select(spm, aar, kvartal, vaerdi) %>%
  pivot_wider(names_from = spm, values_from = vaerdi) %>%
  arrange(aar, kvartal)

spm_navne <- c("F2", "F3", "F4", "F5", "F6", "F7", "F8", "F9", "F10", "F12", "F13")
mikro     <- c("F2", "F3", "F9", "F10", "F12", "F13")           # husholdningens egen økonomi og køb

spm_bred <- spm_bred %>%
  mutate(DST = (F2 + F3 + F4 + F5 + F9) / 5,           # DST's indikator
         DI  = (F2 + F4 + F9 + F10) / 4)               # DI's indikator


# 5. HENT FORBRUGET (NKN1)
# transakt = posten i nationalregnskabet, prisenhed = faste priser, saeson = sæsonkorrigeret

forbrug <- dst_get_data("NKN1", TRANSAKT = "*", PRISENHED = "*", SÆSON = "*", Tid = "*")
names(forbrug) <- c("transakt", "prisenhed", "saeson", "tid", "vaerdi")

unique(forbrug$transakt)                   # find husholdningernes forbrug
unique(forbrug$prisenhed)                  # find kædede værdier
unique(forbrug$saeson)

forbrug <- forbrug %>%
  filter(transakt  == "P31S14D P.31 Husholdningernes forbrugsudgifter",
         prisenhed == "LKV_M 2020-priser, kædede værdier, (mia. kr.)",
         saeson    == "Y Sæsonkorrigeret")

nrow(forbrug)                              # kvartaler fra 1990 og frem


# 6. ÅR, KVARTAL OG ÅRLIG REALVÆKST
# >>> Y = årlig realvækst i %: lag(vaerdi, 4) = samme kvartal året før

forbrug <- forbrug %>%
  mutate(
    aar     = as.numeric(substr(tid, 1, 4)),
    mdr     = as.numeric(substr(tid, 6, 7)),
    kvartal = ifelse(mdr <= 3, 1, ifelse(mdr <= 6, 2, ifelse(mdr <= 9, 3, 4)))
  ) %>%
  arrange(aar, kvartal) %>%
  mutate(vaekst = (vaerdi / lag(vaerdi, 4) - 1) * 100) %>%    # samme kvartal året før
  filter(aar >= 2000) %>%
  select(aar, kvartal, vaekst)

tail(forbrug, 3)                           # seneste kvartaler med forbrug


# 7. SÆT FORBRUG OG SPØRGSMÅL SAMMEN

data <- spm_bred %>%
  left_join(forbrug, by = c("aar", "kvartal"))

reg_data <- data %>% filter(!is.na(vaekst))           # kun kvartaler med kendt forbrug

nrow(reg_data)                             # antal kvartaler
head(reg_data$aar, 1)                      # første år
tail(reg_data %>% select(aar, kvartal), 1) # sidste kvartal
sum(is.na(reg_data))                       # skal være 0
# >>> DATAKONTROL: 107 kvartaler, 2000K1-2026K3, ingen manglende værdier


# ---------------------------------------------------------------
# UNDERSØG DATA (trin 8-9)
# ---------------------------------------------------------------

# 8. KORRELATION MELLEM HVERT SPØRGSMÅL OG FORBRUGET
# HVORFOR: se om et højt tal i spørgsmålet hænger sammen med mere eller mindre forbrug

korrelation <- data.frame(spm = spm_navne, kor = NA)

for (i in 1:length(spm_navne)) {
  korrelation$kor[i] <- cor(reg_data[[spm_navne[i]]], reg_data$vaekst)
}

korrelation %>% arrange(kor)               # F6 og F8 er negative
# >>> SVAR: F10 0,66 (højest), F4 0,58 ... F6 -0,30 og F8 -0,50 (negative)


# 9. VEND F6 OG F8

# F6 (priser i dag) og F8 (arbejdsløshed om et år): et højt tal er dårligt nyt for forbruget
data     <- data     %>% mutate(F6 = -F6, F8 = -F8)
reg_data <- reg_data %>% mutate(F6 = -F6, F8 = -F8)

cor(reg_data$F6, reg_data$vaekst)          # kontrol: nu positiv
cor(reg_data$F8, reg_data$vaekst)          # kontrol: nu positiv
# F7 (priser om et år) er allerede positiv, så den vendes ikke


# ---------------------------------------------------------------
# 1.1 KOMBINATIONSALGORITME
# ---------------------------------------------------------------

# 10. ALLE KOMBINATIONER AF 1 TIL 11 SPØRGSMÅL
# combn(spm_navne, k) = alle måder at vælge k spørgsmål ud af 11. Løkken gør det for k = 1 til 11

kombinationer <- list()

for (k in 1:length(spm_navne)) {
  kombinationer <- c(kombinationer, combn(spm_navne, k, simplify = FALSE))
}

length(kombinationer)                      # skal være 2^11 - 1 = 2047
# >>> SVAR 1.1: 2047 kombinationer (den tomme kombination tæller ikke med)
kombinationer[[12]]                        # eksempel: en kombination af to spørgsmål

