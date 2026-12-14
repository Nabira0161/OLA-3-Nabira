# OLA3 - OPGAVE 4.1: STABILITETSANALYSE
# DEL A - Stabilitet i forskellige perioder
# Kør opgave 1.1 til 1.5 først.

library(tidyverse)

# 1. BEREGN ALLE 2047 INDIKATORER

ind <- matrix(NA, nrow = nrow(reg_data),
              ncol = length(kombinationer))

navne <- c()

for (i in 1:length(kombinationer)) {
  
  spm <- kombinationer[[i]]
  
  ind[, i] <- rowMeans(reg_data %>% select(all_of(spm)))
  
  navne[i] <- paste(spm, collapse = ", ")
}

colnames(ind) <- navne

dim(ind)

n <- nrow(reg_data)

valgt_tekst <- paste(valgt, collapse = ", ")
di_tekst <- "F2, F4, F9, F10"
dst_tekst <- "F2, F3, F4, F5, F9"


# 2. LAV FORSKELLIGE PERIODER

k_fjern <- sum(reg_data$aar >= 2020)

k_fjern

# Fjern kvartaler fra slutningen.

fra_slut <- data.frame(
  metode = "Fra slut",
  start = 1,
  slut = n - 0:k_fjern
)

# Fjern kvartaler fra starten.

fra_start <- data.frame(
  metode = "Fra start",
  start = 1 + 0:k_fjern,
  slut = n
)

# Fjern kvartaler fra begge ender.

begge <- data.frame(
  metode = "Begge ender",
  start = 1 + 0:13,
  slut = n - 0:13
)

# Saml perioderne og fjern dubletter.

perioder <- bind_rows(fra_slut, fra_start, begge)

perioder <- perioder %>%
  distinct(start, slut, .keep_all = TRUE) %>%
  mutate(fjernet = (start - 1) + (n - slut))

perioder
nrow(perioder)
table(perioder$metode)


# 3. BEREGN R2 OG PLACERING I ALLE PERIODER

stabilitet <- data.frame()

for (p in 1:nrow(perioder)) {
  
  # Vælg kvartalerne i perioden.
  
  rk <- perioder$start[p]:perioder$slut[p]
  
  # Beregn R2 for alle indikatorer.
  
  r2 <- cor(ind[rk, ], reg_data$vaekst[rk])^2
  
  resultat_p <- data.frame(
    indikator = navne,
    r2 = as.numeric(r2)
  )
  
  # Sorter efter R2 og giv indikatorerne en placering.
  
  resultat_p <- resultat_p %>%
    arrange(desc(r2)) %>%
    mutate(
      placering = rank(-r2),
      periode = p,
      metode = perioder$metode[p],
      fjernet = perioder$fjernet[p]
    )
  
  # Gem resultaterne.
  
  stabilitet <- bind_rows(stabilitet, resultat_p)
}

head(stabilitet)
dim(stabilitet)


# 4. UNDERSØG VORES INDIKATOR

vores_stabilitet <- stabilitet %>%
  filter(indikator == valgt_tekst)

vores_stabilitet

# Gennemsnitlig R2 i procent.

mean(vores_stabilitet$r2) * 100

# Laveste R2 i procent.

min(vores_stabilitet$r2) * 100

# Standardafvigelse i R2.

sd(vores_stabilitet$r2) * 100

# Gennemsnitlig placering.

mean(vores_stabilitet$placering)

# Værste placering.

max(vores_stabilitet$placering)

# Antal perioder i top 10.

sum(vores_stabilitet$placering <= 10)


# 5. SAMMENLIGN ALLE 2047 INDIKATORER

alle_stabil <- stabilitet %>%
  group_by(indikator) %>%
  summarise(
    gns_r2 = mean(r2) * 100,
    laveste_r2 = min(r2) * 100,
    sd_r2 = sd(r2) * 100,
    gns_plac = mean(placering),
    vaerste_plac = max(placering),
    top10 = sum(placering <= 10)
  )

alle_stabil

# Bedste gennemsnitlige placering.

alle_stabil %>%
  arrange(gns_plac) %>%
  head(10)

# Bedste værste placering.

alle_stabil %>%
  arrange(vaerste_plac) %>%
  head(10)

# Højeste gennemsnitlige R2.

alle_stabil %>%
  arrange(desc(gns_r2)) %>%
  head(10)

# Vores indikators placering efter gennemsnitlig R2.

alle_stabil %>%
  arrange(desc(gns_r2)) %>%
  mutate(placering = row_number()) %>%
  filter(indikator == valgt_tekst)


# 6. SAMMENLIGN VORES INDIKATOR MED ANDRE

stabil <- alle_stabil %>%
  filter(indikator %in% c(
    resultat$spm[1],
    valgt_tekst,
    "F10",
    di_tekst,
    dst_tekst
  ))

stabil

# Hvor mange perioder slår vi DI?

di_stabilitet <- stabilitet %>%
  filter(indikator == di_tekst)

sum(vores_stabilitet$r2 > di_stabilitet$r2)


# 7. SAMMENLIGN DE TRE METODER

pr_metode <- vores_stabilitet %>%
  group_by(metode) %>%
  summarise(
    gns_plac = mean(placering),
    vaerste_plac = max(placering)
  )

pr_metode

# Giv hver metode lige meget vægt.

mean(pr_metode$gns_plac)


# 8. FIND VORES VÆRSTE PERIODE

vores_stabilitet %>%
  arrange(desc(placering)) %>%
  head(1)

vaerst_p <- vores_stabilitet %>%
  arrange(desc(placering)) %>%
  head(1) %>%
  pull(periode)

# Se hvilken periode det er.

perioder[vaerst_p, ]

# Find den bedste indikator i samme periode.

bedste_periode <- stabilitet %>%
  filter(periode == vaerst_p) %>%
  arrange(desc(r2)) %>%
  head(1)

bedste_periode

# Vores R2 i perioden.

vores_periode <- vores_stabilitet %>%
  filter(periode == vaerst_p)

vores_periode

# Forskel i R2 i procentpoint.

(bedste_periode$r2 - vores_periode$r2) * 100


# 9. FIND DE HYPPIGSTE SPØRGSMÅL I TOP 20

top20_alle <- stabilitet %>%
  group_by(periode) %>%
  arrange(desc(r2)) %>%
  slice_head(n = 20) %>%
  ungroup() %>%
  separate_rows(indikator, sep = ", ")

hyppighed4 <- data.frame(
  spm = spm_navne,
  antal = 0
)

for (i in 1:length(spm_navne)) {
  
  hyppighed4$antal[i] <- sum(
    top20_alle$indikator == spm_navne[i]
  )
}

hyppighed4 <- hyppighed4 %>%
  mutate(pct = antal / (nrow(perioder) * 20) * 100) %>%
  arrange(desc(antal))

hyppighed4


# 10. FØLSOMHEDSANALYSE

foelsom <- data.frame()

for (k in c(12, 20, 27)) {
  
  periode_k <- vores_stabilitet %>%
    filter(fjernet <= k)
  
  foelsom <- bind_rows(foelsom, data.frame(
    max_fjernet = k,
    perioder = nrow(periode_k),
    gns_plac = mean(periode_k$placering),
    vaerste_plac = max(periode_k$placering)
  ))
}

foelsom


# =====================================================
# DEL B - STABILITET VED FORUDSIGELSE
# =====================================================


# 11. KLARGØR DATA

test_data <- reg_data %>%
  mutate(
    vores = (F4 + F7 + F9 + F10 + F12) / 5,
    DI = (F2 + F4 + F9 + F10) / 4,
    DST = (F2 + F3 + F4 + F5 + F9) / 5
  )

head(test_data)


# 12. TEST KVARTAL FOR KVARTAL

test4 <- data.frame()

# De første 40 kvartaler bruges til træning.

for (t in 41:nrow(test_data)) {
  
  traen <- test_data[1:(t - 1), ]
  ny <- test_data[t, ]
  
  
  # Vores indikator.
  
  m_vores <- lm(vaekst ~ vores, data = traen)
  p_vores <- predict(m_vores, newdata = ny)
  
  
  # DI.
  
  m_di <- lm(vaekst ~ DI, data = traen)
  p_di <- predict(m_di, newdata = ny)
  
  
  # DST.
  
  m_dst <- lm(vaekst ~ DST, data = traen)
  p_dst <- predict(m_dst, newdata = ny)
  
  
  # Streng test: find den bedste indikator
  # udelukkende ud fra tidligere kvartaler.
  
  r2 <- cor(ind[1:(t - 1), ], traen$vaekst)^2
  
  bedste <- navne[which.max(r2)]
  
  traen_bedste <- data.frame(
    vaekst = traen$vaekst,
    indikator = ind[1:(t - 1), bedste]
  )
  
  ny_bedste <- data.frame(
    indikator = ind[t, bedste]
  )
  
  m_bedste <- lm(vaekst ~ indikator,
                 data = traen_bedste)
  
  p_bedste <- predict(m_bedste,
                      newdata = ny_bedste)
  
  
  # Simpelt gæt: gennemsnit af tidligere vækst.
  
  p_baseline <- mean(traen$vaekst)
  
  
  # Gem resultaterne.
  
  test4 <- bind_rows(test4, data.frame(
    t = t,
    y = ny$vaekst,
    vores = p_vores,
    DI = p_di,
    DST = p_dst,
    streng = p_bedste,
    baseline = p_baseline,
    bedste = bedste
  ))
}

head(test4)
tail(test4)

nrow(test4)


# 13. HVILKE INDIKATORER VÆLGES I DEN STRENGE TEST?

test4 %>%
  group_by(bedste) %>%
  summarise(antal = n()) %>%
  arrange(desc(antal))


# 14. BEREGN RMSE

rmse_vores <- sqrt(mean((test4$y - test4$vores)^2))

rmse_di <- sqrt(mean((test4$y - test4$DI)^2))

rmse_dst <- sqrt(mean((test4$y - test4$DST)^2))

rmse_streng <- sqrt(mean((test4$y - test4$streng)^2))

rmse_baseline <- sqrt(mean((test4$y - test4$baseline)^2))


# 15. SAMMENLIGN RESULTATERNE

rmse4 <- data.frame(
  model = c("vores", "DI", "DST", "streng", "baseline"),
  rmse = c(rmse_vores, rmse_di, rmse_dst,
           rmse_streng, rmse_baseline)
)

rmse4 %>%
  arrange(rmse)

# 16. FORBEDRING I FORHOLD TIL BASELINE

rmse4 %>%
  mutate(forbedring = (1 - rmse / rmse_baseline) * 100) %>%
  arrange(rmse)