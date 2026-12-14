
# OLA3 - OPGAVE 1.5
# Formål: Find den bedste indikator med kun mikrospørgsmål.
# Kør opgave 1.1 til 1.4 først.

library(tidyverse)


# 1. DEFINER MIKROSPØRGSMÅLENE

mikro <- c("F2", "F3", "F9", "F10", "F12", "F13")

length(mikro)


# 2. FIND ALLE RENE MIKROKOMBINATIONER

mikro_kombinationer <- c()

for (i in 1:length(kombinationer)) {
  
  spm <- kombinationer[[i]]
  
  if (all(spm %in% mikro)) {
    
    mikro_kombinationer <- c(
      mikro_kombinationer,
      paste(spm, collapse = ", ")
    )
    
  }
}

# Kontroller antallet af kombinationer.

length(mikro_kombinationer)

2^length(mikro) - 1


# 3. FIND RESULTATERNE FOR MIKROKOMBINATIONERNE

resultat_mikro <- resultat %>%
  filter(spm %in% mikro_kombinationer)

dim(resultat_mikro)

head(resultat_mikro, 5)


# 4. FIND DEN BEDSTE MIKROINDIKATOR

bedste_mikro <- resultat_mikro$spm[1]

bedste_mikro


# 5. SAMMENLIGN DE FEM INDIKATORER

sammenligning2 <- resultat %>%
  filter(spm %in% c(bedste, valgt_tekst,
                    bedste_mikro, di, dst)) %>%
  mutate(r2 = round(r2 * 100, 1))

sammenligning2
