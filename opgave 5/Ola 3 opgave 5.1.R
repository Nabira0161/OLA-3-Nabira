# OLA3 – Opgave 5.1: DMI's API (kør først)

# ===============================================================
# OVERBLIK
#   Trin 1: pakker og base URL
#   Trin 2: funktionen hent_vind
#   Trin 3: stationslisten
#   Trin 4: tjek af stationerne
#
# KODESTRATEGI
#   hent_vind(station, navn, fra, til) henter vindstyrke og retning for en station
#   Bruges 4 gange: 06074 Århus Syd og 06079 Anholt (nov. 2022), 06119 Kegnæs og 06118 Sønderborg (okt. 2023)
#   >>> EKSAMEN: et helt år -> ændr kun fra og til
# ===============================================================


# 1. PAKKER OG BASE URL

library(httr)
library(jsonlite)
library(dplyr)
library(ggplot2)
library(patchwork)

baseurl <- "https://opendataapi.dmi.dk/v2/metObs/collections/"   # fra Swagger


# 2. FUNKTIONEN HENT_VIND
# wind_speed_past1h = middelvind sidste time (m/s)
# wind_dir_past1h   = hvor vinden kommer FRA: 90 = øst, 360 = nord, 0 = vindstille
# >>> EKSAMEN: står i Meteorological Observation Data (Codes)

hent_vind <- function(station, navn, fra, til) {
  
  # a) vindstyrke
  url <- paste0(baseurl, "observation/items?parameterId=wind_speed_past1h",
                "&stationId=", station,
                "&datetime=", fra, "/", til,
                "&limit=10000")
  svar <- GET(url)
  print(status_code(svar))                  # 200 = ok
  tekst <- content(svar, as = "text", encoding = "UTF-8")
  data  <- fromJSON(tekst, flatten = TRUE)
  data  <- data$features
  fart  <- data.frame(tid = data$properties.observed, fart = data$properties.value)
  
  # b) vindretning
  url <- paste0(baseurl, "observation/items?parameterId=wind_dir_past1h",
                "&stationId=", station,
                "&datetime=", fra, "/", til,
                "&limit=10000")
  svar <- GET(url)
  print(status_code(svar))
  tekst <- content(svar, as = "text", encoding = "UTF-8")
  data  <- fromJSON(tekst, flatten = TRUE)
  data  <- data$features
  retn  <- data.frame(tid = data$properties.observed, retning = data$properties.value)
  
  # c) sæt sammen efter tid
  vind <- inner_join(fart, retn, by = "tid")
  vind$tid <- as.POSIXct(vind$tid, format = "%Y-%m-%dT%H:%M:%S", tz = "UTC")
  attr(vind$tid, "tzone") <- "Europe/Copenhagen"   # dansk tid
  vind$station <- navn
  vind <- vind %>% arrange(tid)
  
  # d) kontrol
  print(paste(navn, "- fart:", nrow(fart), "retning:", nrow(retn), "begge:", nrow(vind)))
  
  vind
}


# 3. STATIONSLISTEN

url <- paste0(baseurl, "station/items?limit=10000")
svar <- GET(url)
status_code(svar)
tekst <- content(svar, as = "text", encoding = "UTF-8")
st    <- fromJSON(tekst, flatten = TRUE)
st    <- st$features

stationer <- data.frame(id     = st$properties.stationId,
                        navn   = st$properties.name,
                        type   = st$properties.type,
                        status = st$properties.status)

stationer <- stationer[!duplicated(stationer$id, fromLast = TRUE), ]   # nyeste række pr. id
nrow(stationer)


# 4. TJEK AF STATIONERNE

mine <- c("06074", "06079", "06119", "06118")
stationer[stationer$id %in% mine, ]
# >>> SVAR: alle fire er synop. Århus Syd er "Inactive", fordi den flyttes (okt. 2025)

aarhus_hist <- st[st$properties.stationId == "06074", ]
aarhus_hist[, c("properties.name", "properties.validFrom", "properties.validTo")]
# >>> SVAR: Kirstinesminde Flyveplads 1976–2001, Århus Syd fra 2001
# >>> EKSAMEN: navnet skifter, id'et gør ikke -> søg på id

