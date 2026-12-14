
# OLA3 - OPGAVE 1.3
# Formål: Undersøg hvilke spørgsmål der går igen i top 100.
# Kør opgave 1.1 og 1.2 først.

library(tidyverse)


# 1. VÆLG DE 100 BEDSTE KOMBINATIONER

# Resultat er allerede sorteret efter højeste R².

top100 <- head(resultat, 100)

head(top100)
dim(top100)


# 2. OPDEL SPØRGSMÅLENE I MIKRO OG MAKRO

# Mikro handler om husholdningens egen økonomi.
# Makro handler om samfundsøkonomien.

mikro <- c("F2", "F3", "F9", "F10", "F12", "F13")

makro <- c("F4", "F5", "F6", "F7", "F8")


# 3. OPDEL KOMBINATIONERNE

# separate_rows() giver hvert spørgsmål sin egen række.

top100_lang <- top100 %>%
  separate_rows(spm, sep = ", ")

head(top100_lang)


# 4. TÆL HVOR OFTE HVERT SPØRGSMÅL INDGÅR

# Opret en dataframe med alle 11 spørgsmål.
# Alle spørgsmål starter med antal = 0.

hyppighed <- data.frame(
  spm = spm_navne,
  antal = 0
)

# Loopet gennemgår hvert spørgsmål.
# sum() tæller antallet af forekomster.

for (i in 1:length(spm_navne)) {
  
  hyppighed$antal[i] <- sum(top100_lang$spm == spm_navne[i])
  
}

# Kategoriser spørgsmålene og sorter efter hyppighed.

hyppighed <- hyppighed %>%
  mutate(type = ifelse(spm %in% mikro, "Mikro", "Makro")) %>%
  arrange(desc(antal))

hyppighed


# 5. SAMMENLIGN MIKRO OG MAKRO

# Beregn antal forekomster og procentfordelingen.

fordeling <- hyppighed %>%
  group_by(type) %>%
  summarise(i_alt = sum(antal)) %>%
  mutate(procent = round(i_alt / sum(i_alt) * 100, 1))

fordeling


# 6. FIND DE FEM BEDSTE KOMBINATIONER

top5 <- head(resultat, 5)

top5


# 7. VORES VALGTE INDIKATOR

# Vi vælger fem spørgsmål frem for seks,
# da forskellen i forklaringsgrad er meget lille.

valgt <- c("F4", "F7", "F9", "F10", "F12")

# Saml spørgsmålene til én tekst.

valgt_tekst <- paste(valgt, collapse = ", ")

# Sammenlign den bedste og vores valgte indikator.

resultat %>%
  filter(spm %in% c(bedste, valgt_tekst)) %>%
  mutate(r2 = round(r2 * 100, 1))


# 8. UNDERSØG KORRELATIONEN MELLEM F9 OG F10

# Begge spørgsmål handler om større køb.
# cor() måler den lineære sammenhæng.

cor(reg_data$F9, reg_data$F10)


# 9. KAN F9 UNDVÆRES?

# Sammenlign vores indikator med og uden F9.

uden_F9 <- "F4, F7, F10, F12"

resultat %>%
  filter(spm %in% c(valgt_tekst, uden_F9)) %>%
  mutate(r2 = round(r2 * 100, 1))

