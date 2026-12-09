# OLA3 – Opgave 4.1: Stabilitet i min forbrugertillidsindikator
# Kør OLA3_opgave1_1.R til OLA3_opgave1_5.R først, så reg_data, kombinationer, resultat og valgt ligger i R

# ===============================================================
# OVERBLIK
#   DEL A: STABILITET NÅR PERIODEN ÆNDRES
#   Trin 48: alle 2047 indikatorer som kolonner i en matrix
#   Trin 49: perioderne: fjern kvartaler fra slut, start og begge ender
#   Trin 50: R² for alle indikatorer i alle perioder
#   Trin 51: placering i hver periode og opsummering                    -> SVAR
#   Trin 51b: findes der en mere stabil indikator blandt alle 2047?
#   Trin 52: hvilke spørgsmål går igen i top 20 i alle perioder?
#   Trin 53: følsomhed: betyder antallet af fjernede kvartaler noget?
#   Trin 54: Figur 9
#
#   DEL B: STABILITET NÅR MODELLEN SKAL FORUDSIGE
#   Trin 55: test kvartal for kvartal (kun data fra før)
#   Trin 56: streng test: indikatoren vælges på ny hver gang kun ud fra fortiden
#   Trin 57: RMSE for hver model                                        -> SVAR
#   Trin 58: Figur 10
#
# MIN DEFINITION AF STABILITET
#   En stabil indikator ligger i toppen, uanset hvilken periode den beregnes på,
#   og den forudsiger nye kvartaler lige så godt som de kvartaler, den er lavet på.
#   Det handler om stabiliteten i sammenhængen mellem X og Y, ikke om at X svinger lidt
# ===============================================================

library(dplyr)
library(ggplot2)


# ---------------------------------------------------------------
# DEL A: STABILITET NÅR PERIODEN ÆNDRES
# ---------------------------------------------------------------

# 48. ALLE 2047 INDIKATORER SOM KOLONNER I EN MATRIX

ind <- matrix(NA, nrow = nrow(reg_data), ncol = length(kombinationer))
navne <- c()

for (i in 1:length(kombinationer)) {
  ind[, i] <- rowMeans(reg_data[, kombinationer[[i]]])   # gennemsnit = indikator (som i opgave 1)
  navne[i] <- paste(kombinationer[[i]], collapse = ", ")
}

colnames(ind) <- navne
y <- reg_data$vaekst
n <- length(y)                              # 107 kvartaler

valgt_tekst <- paste(valgt, collapse = ", ")   # "F4, F7, F9, F10, F12"
di_tekst    <- "F2, F4, F9, F10"
dst_tekst   <- "F2, F3, F4, F5, F9"


# 49. PERIODERNE
# HVOR MANGE KVARTALER? Jeg fjerner op til 27 kvartaler = alle kvartaler fra 2020K1 (corona og inflation)
#   -> det er de mest urolige år i data, og der er stadig 80 kvartaler (75 %) tilbage
# HVOR FRA?  fra slut:    fjern de nyeste kvartaler et ad gangen (0, 1, ..., 27)
#            fra start:   fjern de ældste kvartaler et ad gangen
#            begge ender: fjern lige mange i hver ende (0, 1, ..., 13 i hver ende = højst 26 i alt)
# Jeg klipper IKKE midten ud, fordi enderne så sættes sammen, selvom der er et hul (feedback)

k_fjern <- sum(reg_data$aar >= 2020)        # >>> EKSAMEN: skift antal her for at teste en anden længde
k_fjern                                     # 27 kvartaler

perioder <- rbind(
  data.frame(metode = "Fra slut",    start = 1,                     slut = n - 0:k_fjern),
  data.frame(metode = "Fra start",   start = 1 + 0:k_fjern,         slut = n),
  data.frame(metode = "Begge ender", start = 1 + 0:(k_fjern %/% 2), slut = n - 0:(k_fjern %/% 2))
)

# Hele perioden (0 fjernet) er med i alle tre metoder. Den skal kun tælle en gang (feedback)
perioder <- perioder[!duplicated(perioder[, c("start", "slut")]), ]
perioder$fjernet <- (perioder$start - 1) + (n - perioder$slut)   # antal fjernede kvartaler i alt

nrow(perioder)                              # antal forskellige perioder
table(perioder$metode)                      # antal perioder pr. metode
min(perioder$slut - perioder$start + 1)     # korteste periode (antal kvartaler)


# 50. R² FOR ALLE 2047 INDIKATORER I ALLE PERIODER
# I simpel regression er R² = korrelationen i anden. Det giver samme tal som lm(), men er meget hurtigere

r2_mat <- matrix(NA, nrow = ncol(ind), ncol = nrow(perioder))
rownames(r2_mat) <- navne

for (p in 1:nrow(perioder)) {
  rk <- perioder$start[p]:perioder$slut[p]                 # kvartalerne i periode p
  r2_mat[, p] <- cor(ind[rk, ], y[rk])^2
}

# Krydstjek: hele perioden giver samme R² som opgave 1
r2_mat[valgt_tekst, 1]
resultat$r2[resultat$spm == valgt_tekst]


# 51. PLACERING I HVER PERIODE OG OPSUMMERING

plac_mat <- matrix(NA, nrow = ncol(ind), ncol = nrow(perioder))
rownames(plac_mat) <- navne

for (p in 1:nrow(perioder)) {
  plac_mat[, p] <- rank(-r2_mat[, p])                      # nr. 1 = højest R² i perioden
}

udvalgte <- c(resultat$spm[1], valgt_tekst, "F10", di_tekst, dst_tekst)

stabil <- data.frame(indikator = udvalgte, gns_r2 = 0, laveste_r2 = 0, sd_r2 = 0,
                     gns_plac = 0, vaerste_plac = 0, top10 = 0)

for (i in 1:length(udvalgte)) {
  r2 <- r2_mat[udvalgte[i], ] * 100
  pl <- plac_mat[udvalgte[i], ]
  stabil$gns_r2[i]       <- mean(r2)                       # høj = god i gennemsnit
  stabil$laveste_r2[i]   <- min(r2)                        # den værste periode
  stabil$sd_r2[i]        <- sd(r2)                         # lav = små udsving
  stabil$gns_plac[i]     <- mean(pl)
  stabil$vaerste_plac[i] <- max(pl)
  stabil$top10[i]        <- sum(pl <= 10)                  # antal perioder i top 10
}

stabil
# OBS: lav spredning er ikke altid godt. En indikator, der er dårlig i alle perioder, har også lav spredning
# >>> SVAR: 68 perioder, den korteste er 80 kvartaler
# >>> Min indikator: gns. placering 19, værste 133, i top 10 i 34 af 68 perioder, laveste R² 39,2 %
# >>> Den bedste fra opgave 1 (med F13): gns. 22, værste 253 -> min indikator er mere stabil
# >>> F10: gns. 225 | DI: gns. 452, værste 788 | DST: gns. 1.335
# >>> Pr. metode: begge ender gns. 9 (værste 15), fra start gns. 7 (værste 34), fra slut gns. 35 (værste 133)
# >>> -> den falder mest, når de NYESTE kvartaler fjernes (2020-2026)
# >>> Nr. 2 ud af 2.047 målt på gennemsnitlig R². Slår DI i 61 af 68 perioder

# Hvordan klarer min indikator sig i hver metode?
pr_metode <- data.frame(metode = perioder$metode, plac = plac_mat[valgt_tekst, ]) %>%
  group_by(metode) %>%
  summarise(gns_plac = mean(plac), vaerste_plac = max(plac))

pr_metode
mean(pr_metode$gns_plac)                    # hver metode vejer lige meget (feedback: 'Fra slut' har flere perioder)

# Hvilke indikatorer har højest R² i gennemsnit over alle perioder?
gns_alle <- sort(rowMeans(r2_mat), decreasing = TRUE)
head(round(gns_alle * 100, 1), 10)                         # top 10
which(names(gns_alle) == valgt_tekst)                      # min indikators placering

# I hvor mange perioder slår min indikator DI?
sum(r2_mat[valgt_tekst, ] > r2_mat[di_tekst, ])


# 51b. FINDES DER EN MERE STABIL INDIKATOR? (Baum: en god indikator ligger højt i ALLE perioder)
# Jeg finder gennemsnitlig og værste placering for alle 2047 indikatorer

alle_stabil <- data.frame(indikator = navne, gns_plac = 0, vaerste_plac = 0, gns_r2 = 0)

for (i in 1:length(navne)) {
  alle_stabil$gns_plac[i]     <- mean(plac_mat[i, ])
  alle_stabil$vaerste_plac[i] <- max(plac_mat[i, ])
  alle_stabil$gns_r2[i]       <- mean(r2_mat[i, ]) * 100
}

alle_stabil %>% arrange(vaerste_plac) %>% head(10)    # de 10 med bedste værste placering
alle_stabil %>% arrange(gns_plac) %>% head(10)        # de 10 med bedste gennemsnitlige placering
alle_stabil %>% filter(indikator == valgt_tekst)      # min indikator til sammenligning

# Hvor stor er forskellen i R² i min indikators værste periode?
vaerst_p <- which.max(plac_mat[valgt_tekst, ])                   # perioden hvor den ligger dårligst
max(r2_mat[, vaerst_p]) * 100                                     # nr. 1 i den periode (R² i %)
r2_mat[valgt_tekst, vaerst_p] * 100                               # min indikator i den periode
# >>> SVAR: ingen anden er tydeligt mere stabil
# >>>   bedste værste placering: F2, F4, F7, F10, F12 (nr. 103), men gns. placering 26 og lavere R² (49,0 %)
# >>>   bedste gns. placering:  F2, F4, F7, F9, F10, F12 (18,6), men værste nr. 130 -> næsten som min (19,1 / 133)
# >>>   min indikator: nr. 2 på gns. placering, nr. 5 på værste placering, højest gns. R² af dem (49,8 %)
# >>> Alle de mest stabile indeholder F4, F7, F10 og F12 -> kernen er den samme
# >>> I min værste periode: nr. 1 har R² 45,1 %, min har 41,5 % (3,6 procentpoint lavere)
# >>> Med lige vægt pr. metode er min gns. placering 17


# 52. HVILKE SPØRGSMÅL GÅR IGEN I TOP 20 I ALLE PERIODER?

hyppighed4 <- data.frame(spm = spm_navne, antal = 0)

for (p in 1:nrow(perioder)) {
  top20 <- names(sort(r2_mat[, p], decreasing = TRUE))[1:20]
  for (j in 1:length(spm_navne)) {
    for (k in 1:20) {
      med <- strsplit(top20[k], ", ")[[1]]
      if (spm_navne[j] %in% med) {
        hyppighed4$antal[j] <- hyppighed4$antal[j] + 1
      }
    }
  }
}

hyppighed4 <- hyppighed4 %>%
  mutate(pct = antal / (nrow(perioder) * 20) * 100) %>%    # andel af alle top 20-pladser
  arrange(desc(antal))

hyppighed4
# >>> SVAR: F7 92 %, F4 89 %, F12 84 %, F10 80 %, F9 67 % af top 20-pladserne -> præcis min indikators fem
# >>> F5 og F6 er næsten aldrig med


# 53. FØLSOMHED: BETYDER ANTALLET AF FJERNEDE KVARTALER NOGET? (feedback: "hvorfor netop 24?")

foelsom <- data.frame()

for (k in c(12, 20, 27)) {
  per_k <- rbind(
    data.frame(start = 1,               slut = n - 0:k),
    data.frame(start = 1 + 0:k,         slut = n),
    data.frame(start = 1 + 0:(k %/% 2), slut = n - 0:(k %/% 2))
  )
  per_k <- per_k[!duplicated(per_k), ]
  
  plac_k <- c()
  for (p in 1:nrow(per_k)) {
    rk <- per_k$start[p]:per_k$slut[p]
    r2_k   <- cor(ind[rk, ], y[rk])^2
    plac_k[p] <- rank(-r2_k)[navne == valgt_tekst]          # min indikators placering i periode p
  }
  
  foelsom <- rbind(foelsom, data.frame(max_fjernet = k, perioder = nrow(per_k),
                                       gns_plac = mean(plac_k), vaerste_plac = max(plac_k)))
}

foelsom
# >>> SVAR: op til 12 fjernet: gns. 5, værste 13 | op til 20: gns. 7, værste 33 | op til 27: gns. 19, værste 133
# >>> -> stabil i toppen, indtil man fjerner næsten alle år efter 2020


# 54. FIGUR 9: MIN INDIKATORS PLACERING I ALLE PERIODER

figur9_data <- data.frame(metode = perioder$metode, fjernet = perioder$fjernet,
                          plac = plac_mat[valgt_tekst, ])

figur9 <- ggplot(figur9_data, aes(x = fjernet, y = plac, color = metode)) +
  geom_line(linewidth = 0.8) +
  geom_point(size = 1.5) +
  scale_y_reverse() +                                      # nr. 1 øverst
  scale_color_manual(values = c("Fra slut" = "#1f9bd1", "Fra start" = "grey40", "Begge ender" = "#9ecae1")) +
  labs(title = "Min indikator holder sig i toppen, men falder, når årene efter 2020 fjernes",
       subtitle = "Placering af F4, F7, F9, F10 og F12, når kvartaler fjernes fra slut, start eller begge ender",
       x = "Antal fjernede kvartaler", y = "Placering (nr. 1 = højest R²)", color = NULL,
       caption = "Kilde: Danmarks Statistik (FORV1 og NKN1) og egne beregninger") +
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold", size = 17, margin = margin(b = 10)),
        plot.subtitle = element_text(size = 13, margin = margin(b = 25)),
        plot.caption = element_text(size = 11),
        legend.position = "bottom")

figur9
ggsave("figur9_ola3.png", figur9, width = 12, height = 7, dpi = 200, bg = "white")


# ---------------------------------------------------------------
# DEL B: STABILITET NÅR MODELLEN SKAL FORUDSIGE
# ---------------------------------------------------------------

# 55. TEST KVARTAL FOR KVARTAL (KUN DATA FRA FØR)
# Modellen laves på kvartalerne før og forudsiger det næste. Så kommer et kvartal mere på, osv.
# Testen starter efter 40 kvartaler (10 år), så modellen har nok at lære af
# OBS: indikatoren og forbruget er fra samme kvartal, så det er et skøn over kvartalet,
#      før forbrugstallet bliver udgivet (et "nowcast")

foerste <- 41
foerste_kvt <- paste0(reg_data$aar[foerste], "K", reg_data$kvartal[foerste])
foerste_kvt                                 # første kvartal, der testes
n - foerste + 1                             # antal testede kvartaler

test4 <- data.frame()

for (t in foerste:n) {
  traen <- 1:(t - 1)                                       # kun kvartalerne før t
  
  pred <- c()
  for (k in c(valgt_tekst, di_tekst, dst_tekst)) {
    m <- lm(y[traen] ~ ind[traen, k])
    pred[k] <- coef(m)[1] + coef(m)[2] * ind[t, k]         # a + b * indikatoren i kvartal t
  }
  
  # 56. STRENG TEST: VÆLG DEN BEDSTE INDIKATOR PÅ NY KUN UD FRA FORTIDEN
  kor_traen <- cor(ind[traen, ], y[traen])[, 1]            # korrelation for alle 2047 kun på fortiden
  r2_traen  <- kor_traen^2
  bedste   <- names(which.max(r2_traen))
  m_b      <- lm(y[traen] ~ ind[traen, bedste])
  pred_b   <- coef(m_b)[1] + coef(m_b)[2] * ind[t, bedste]
  
  test4 <- rbind(test4, data.frame(t        = t,
                                   y        = y[t],
                                   vores    = pred[valgt_tekst],
                                   DI       = pred[di_tekst],
                                   DST      = pred[dst_tekst],
                                   streng   = pred_b,
                                   baseline = mean(y[traen]),   # gæt: gennemsnittet af fortiden
                                   bedste   = bedste))
}

# Hvilke indikatorer blev valgt i den strenge test?
sort(table(test4$bedste), decreasing = TRUE)


# 57. RMSE FOR HVER MODEL
# RMSE = typisk fejl i procentpoint. Lavere = bedre

rmse4 <- data.frame(model = c("vores", "DI", "DST", "streng", "baseline"), rmse = 0)

for (i in 1:nrow(rmse4)) {
  fejl <- test4$y - test4[[rmse4$model[i]]]
  rmse4$rmse[i] <- sqrt(mean(fejl^2))
}

rmse4
# >>> SVAR: min indikator 2,02 | streng test 2,13 | DI 2,35 | DST 2,56 | gennemsnit af fortiden 2,69
# >>> Min indikator har 25 % mindre fejl end gennemsnittet. Den strenge test har 21 % mindre
# >>> EKSAMEN: min indikator er valgt ud fra hele perioden, så 2,02 er lidt for pænt. Den strenge test undgår det
# >>> Den strenge test vælger oftest F2, F3, F4, F7, F9, F10, F12 (45 af 67 gange). F7, F4, F9 og F10 er med næsten hver gang


# 58. FIGUR 10: FEJL I TESTEN

figur10_data <- rmse4 %>%
  mutate(navn = ifelse(model == "vores", "Min indikator (F4, F7, F9, F10, F12)",
                       ifelse(model == "streng", "Streng test (valgt på ny hver gang)",
                              ifelse(model == "DI", "DI's indikator",
                                     ifelse(model == "DST", "DST's indikator", "Gennemsnit af fortiden")))))

figur10_data$label <- format(round(figur10_data$rmse, 2), decimal.mark = ",")
figur10_data$farve <- ifelse(figur10_data$model %in% c("vores", "streng"), "#1f9bd1", "grey60")

bedste_model <- figur10_data$navn[which.min(figur10_data$rmse)]

figur10 <- ggplot(figur10_data, aes(x = reorder(navn, -rmse), y = rmse)) +
  geom_col(fill = figur10_data$farve, width = 0.6) +
  geom_text(aes(label = label), hjust = -0.15, size = 4) +
  coord_flip() +
  scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
  labs(title = paste0(bedste_model, " har den laveste fejl"),
       subtitle = paste0("RMSE (procentpoint), når hvert kvartal fra ", foerste_kvt,
                         " forudsiges kun ud fra kvartalerne før"),
       x = NULL, y = "RMSE (procentpoint)",
       caption = "Kilde: Danmarks Statistik (FORV1 og NKN1) og egne beregninger") +
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold", size = 17, margin = margin(b = 10)),
        plot.subtitle = element_text(size = 13, margin = margin(b = 25)),
        plot.caption = element_text(size = 11))

figur10
ggsave("figur10_ola3.png", figur10, width = 12, height = 6, dpi = 200, bg = "white")