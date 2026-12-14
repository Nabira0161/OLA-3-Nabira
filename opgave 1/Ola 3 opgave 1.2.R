
# OLA3 - OPGAVE 1.2
# Formål: Find kombinationen med den højeste forklaringsgrad.
# Kør opgave 1.1 først.

library(dkstat)
library(tidyverse)


# 1. HENT METADATA

nkn1_meta <- dst_meta(table = "NKN1", lang = "da")

nkn1_meta$variables           # Se tabellens variable
nkn1_meta$values$TRANSAKT     # Se forbrugskategorier
nkn1_meta$values$PRISENHED    # Se prisenheder
nkn1_meta$values[["SÆSON"]]   # Se sæsonkorrigering


# 2. HENT FORBRUGSDATA

# Vælg husholdningernes forbrug.
# Faste priser korrigerer for prisudviklingen.
# Sæsonkorrigering reducerer sæsonudsving.
# "*" betyder alle tilgængelige perioder.

nkn1_query <- list(
  TRANSAKT = "P.31 Husholdningernes forbrugsudgifter",
  PRISENHED = "2020-priser, kædede værdier, (mia. kr.)",
  `SÆSON` = "Sæsonkorrigeret",
  Tid = "*"
)

forbrug <- dst_get_data(
  table = "NKN1",
  query = nkn1_query,
  lang = "da",
  parse_dst_tid = FALSE
)


# 3. UNDERSØG DATA

head(forbrug)              # Første 6 rækker
str(forbrug)               # Struktur og datatyper
dim(forbrug)               # Antal rækker og kolonner

sum(is.na(forbrug$value))  # Antal manglende værdier
sum(duplicated(forbrug))   # Antal dubletter


# 4. KLARGØR FORBRUGSDATA

# Forbrugsdata er allerede kvartalsvise, fx 2000K1.
# substr() udtrækker år og kvartal.
# as.numeric() omdanner tekst til tal.
# arrange() sorterer data kronologisk.

forbrug <- forbrug %>%
  mutate(
    aar = as.numeric(substr(TID, 1, 4)),
    kvartal = as.numeric(substr(TID, 6, 6))
  ) %>%
  arrange(aar, kvartal)

head(forbrug)


# 5. BEREGN DEN ÅRLIGE VÆKST

# lag(value, 4) finder forbruget fire kvartaler tilbage.
# Vi sammenligner med samme kvartal året før.
# Gang med 100 for at få væksten i procent.

forbrug <- forbrug %>%
  mutate(
    vaekst = (value / lag(value, 4) - 1) * 100
  )

head(forbrug)

# De første fire kvartaler får NA,
# da vi ikke har observationer fra året før.


# 6. MERGE FORBRUG OG FORBRUGERTILLID

# Behold kun de kolonner, vi skal bruge.
forbrug <- forbrug %>%
  select(aar, kvartal, vaekst)

# inner_join() beholder kvartaler fra begge datasæt.
# År og kvartal fungerer som vores nøgler.

reg_data <- inner_join(
  forv1_kvt,
  forbrug,
  by = c("aar", "kvartal")
) %>%
  filter(!is.na(vaekst))

# Kontroller det samlede datasæt.
head(reg_data)
dim(reg_data)

sum(is.na(reg_data))
sum(duplicated(reg_data))


# 7. REGRESSION FOR ALLE 2047 KOMBINATIONER

# Opret en tom dataframe til resultaterne.
resultat <- data.frame()

# Loopet gennemgår alle 2047 kombinationer.

for (i in 1:length(kombinationer)) {
  
  # Hent spørgsmålene i den aktuelle kombination.
  spm <- kombinationer[[i]]
  
  # select(all_of(spm)) vælger de relevante spørgsmål.
  # rowMeans() beregner gennemsnittet pr. kvartal.
  indikator <- rowMeans(reg_data %>% select(all_of(spm)))
  
  # Lav en lineær regression.
  # Y = forbrugsvækst, X = indikator.
  model <- lm(reg_data$vaekst ~ indikator)
  
  # Gem kombinationens navn, antal spørgsmål og R².
  # bind_rows() tilføjer resultatet som en ny række.
  
  resultat <- bind_rows(
    resultat,
    data.frame(
      spm = paste(spm, collapse = ", "),
      antal = length(spm),
      r2 = summary(model)$r.squared
    )
  )
  
}


# 8. FIND DE BEDSTE KOMBINATIONER

# desc() sorterer fra højeste til laveste R².
# row_number() giver hver kombination en placering.

resultat <- resultat %>%
  arrange(desc(r2)) %>%
  mutate(placering = row_number())

head(resultat, 10)  # Vis de 10 bedste
dim(resultat)       # Skal indeholde 2047 rækker


# 9. SAMMENLIGN MED DI OG DST

# Definer de indikatorer, vi vil sammenligne.

bedste <- resultat$spm[1]

di <- "F2, F4, F9, F10"

dst <- "F2, F3, F4, F5, F9"

vores <- "F4, F7, F9, F10, F12"

# %in% vælger de ønskede kombinationer.
# Gang R² med 100 for at få procent.
# round() afrunder til én decimal.

sammenlign <- resultat %>%
  filter(spm %in% c(bedste, di, dst, vores, "F10")) %>%
  mutate(r2 = round(r2 * 100, 1))

sammenlign


# 10. UNDERSØG DI'S OPRINDELIGE PERIODE

# DI's artikel anvender perioden 2000K1-2016K2.
# Vi undersøger, hvem der er bedst i samme periode.
# | betyder eller, & betyder og.

p16 <- reg_data %>%
  filter(aar < 2016 | (aar == 2016 & kvartal <= 2))

# Beregn indikatorerne som almindelige gennemsnit.
# Alle spørgsmål vægtes ligeligt.

p16 <- p16 %>%
  mutate(
    DI = (F2 + F4 + F9 + F10) / 4,
    vores = (F4 + F7 + F9 + F10 + F12) / 5
  )

head(p16)


# 11. REGRESSION I DI'S PERIODE

# Lav en regression for hver indikator.

model_di <- lm(vaekst ~ DI, data = p16)

model_vores <- lm(vaekst ~ vores, data = p16)

# Vis forklaringsgraderne i procent.

summary(model_di)$r.squared * 100

summary(model_vores)$r.squared * 100
