
# ==========================================
# OPGAVE 1.1 - KOMBINATIONSALGORITMEN
# ==========================================

library(dkstat) #hente data fra statistik banken
library(tidyverse) # Databehandling og visualisering


# 1. HENT METADATA

forv1_meta <- dst_meta(table = "FORV1", lang = "da")

forv1_meta$variables

forv1_meta$values$INDIKATOR


# 2. HENT DATA

forv1_query <- list(INDIKATOR = "*", Tid = "*")

forv1 <- dst_get_data(
  table = "FORV1",
  query = forv1_query,
  lang = "da",
  parse_dst_tid = FALSE
)


# 3. UNDERSØG DATA

head(forv1)
str(forv1)
dim(forv1)

unique(forv1$INDIKATOR)


# 4. FILTRER DATA

# Fjern F1 og F11 og behold data fra 2000

forv1 <- forv1 %>%
  filter(
    substr(INDIKATOR, 1, 3) != "F1 ",
    substr(INDIKATOR, 1, 3) != "F11",
    TID >= "2000M01"
  )

# Kontroller data

unique(forv1$INDIKATOR)

sum(is.na(forv1$value))

sum(duplicated(forv1))


# 5. OMDAN MÅNEDER TIL KVARTALER

forv1 <- forv1 %>%
  mutate(
    aar = as.numeric(substr(TID, 1, 4)),
    mdr = as.numeric(substr(TID, 6, 7)),
    kvartal = ceiling(mdr / 3)
  )

head(forv1)


# 6. BEREGN KVARTALSGENNEMSNIT

forv1_lang <- forv1 %>%
  group_by(aar, kvartal, INDIKATOR) %>%
  summarise(
    value = mean(value),
    maaneder = n(),
    .groups = "drop"
  )

head(forv1_lang)

table(forv1_lang$maaneder)


# 7. FRA LANGT TIL BREDT FORMAT

forv1_kvt <- forv1_lang %>%
  select(-maaneder) %>%
  pivot_wider(
    names_from = INDIKATOR,
    values_from = value
  ) %>%
  arrange(aar, kvartal)

head(forv1_kvt)


# 8. OMDØB KOLONNERNE

# Undersøg kolonnernes rækkefølge

names(forv1_kvt)

# Omdøb spørgsmålene

names(forv1_kvt) <- c(
  "aar", "kvartal",
  "F10", "F12", "F13",
  "F2", "F3", "F4", "F5",
  "F6", "F7", "F8", "F9"
)

head(forv1_kvt)

# Gem data med oprindelige fortegn

forv1_org <- forv1_kvt


# 9. VEND FORTEGN PÅ F6 OG F8

forv1_kvt <- forv1_kvt %>%
  mutate(
    F6 = -F6,
    F8 = -F8
  )


# 10. DEFINER SPØRGSMÅLENE

spm_navne <- c(
  "F2", "F3", "F4", "F5", "F6",
  "F7", "F8", "F9", "F10", "F12", "F13"
)

antal_spg <- length(spm_navne)

antal_spg


# 11. LAV ALLE KOMBINATIONER

kombinationer <- list()

for (i in 1:antal_spg) {
  
  kombinationer <- c(
    kombinationer,
    combn(spm_navne, i, simplify = FALSE)
  )
  
}

# Kontroller antal kombinationer

length(kombinationer)

2^antal_spg - 1

head(kombinationer)


# 12. BEREGN ALLE INDIKATORER

# Opret en tom matrix

indikatorer <- matrix(
  NA,
  nrow = nrow(forv1_kvt),
  ncol = length(kombinationer)
)

navne <- c()

# Beregn gennemsnittet for hver kombination

for (i in 1:length(kombinationer)) {
  
  spm <- kombinationer[[i]]
  
  indikatorer[, i] <- rowMeans(
    forv1_kvt[, spm, drop = FALSE]
  )
  
  navne[i] <- paste(spm, collapse = ", ")
  
}


# 13. NAVNGIV MATRIX

colnames(indikatorer) <- navne

rownames(indikatorer) <- paste0(
  forv1_kvt$aar, "K", forv1_kvt$kvartal
)


# 14. KONTROLLER RESULTATET

dim(indikatorer)

sum(is.na(indikatorer))

indikatorer[1:5, 1:5]

# Kontroller en enkelt kombination manuelt

mean(c(forv1_kvt$F2[1],
       forv1_kvt$F3[1]))

indikatorer[1, "F2, F3"]

