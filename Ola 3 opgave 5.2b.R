# OLA3 – Opgave 5.2b: Stormen i oktober 2023 ved Kegnæs og Sønderborg
# Kør OLA3_opgave5_1.R først

# ===============================================================
# OVERBLIK
#   Trin 12: hent data
#   Trin 13: kontrol af data
#   Trin 14: grader -> kompasretning
#   Trin 15: maksimum og timer pr. retning   -> SVAR
#   Trin 16: retning, når vinden var kraftigst -> SVAR
#   Trin 17: Figur 13 (vindstyrke og pile)
#   Trin 18: Figur 14 (vindrose)
#
# DMI: kuling fra 13,9 m/s, storm fra 24,5 m/s. Mine tal er timemiddel
# ===============================================================


# 12. HENT DATA
# Kegnæs (kyst) og Sønderborg (længere inde), hvor stormen ramte

fra <- "2023-10-17T00:00:00Z"
til <- "2023-10-24T00:00:00Z"

kegnaes     <- hent_vind("06119", "Kegnæs", fra, til)
soenderborg <- hent_vind("06118", "Sønderborg", fra, til)

okt23 <- rbind(kegnaes, soenderborg)


# 13. KONTROL AF DATA

table(okt23$station)                            # 169 timer pr. station
sum(duplicated(okt23[, c("tid", "station")]))   # skal være 0
sum(is.na(okt23$fart))                          # skal være 0
sum(is.na(okt23$retning))                       # skal være 0
okt23[okt23$retning == 0, ]                     # vindstille


# 14. GRADER -> KOMPASRETNING
# Hver retning dækker 45 grader

sektorer <- c("N", "NØ", "Ø", "SØ", "S", "SV", "V", "NV")

nr <- round(okt23$retning / 45)                 # 90 -> 2, 360 -> 8
nr <- nr %% 8 + 1                               # 8 -> nord igen
okt23$sektor <- sektorer[nr]
okt23$sektor <- factor(okt23$sektor, levels = sektorer)
okt23$sektor[okt23$retning == 0] <- NA          # vindstille har ingen retning


# 15. MAKSIMUM OG TIMER PR. RETNING

op_okt <- okt23 %>%
  group_by(station) %>%
  summarise(max_fart     = max(fart),
            tid_max      = tid[which.max(fart)],
            timer        = n(),
            timer_8      = sum(fart > 8),
            timer_kuling = sum(fart >= 13.9))

op_okt

table(okt23$station, okt23$sektor)                                     # alle timer
table(okt23$station[okt23$fart > 8], okt23$sektor[okt23$fart > 8])     # over 8 m/s
# >>> SVAR: Kegnæs max 26,8 m/s (storm), 54 timer kuling | Sønderborg max 18,0 m/s, 27 timer kuling
# >>> Over 8 m/s fra øst: Kegnæs 54 af 97, Sønderborg 52 af 56
# >>> 5 timer vindstille i Sønderborg, ikke under stormen


# 16. RETNING, NÅR VINDEN VAR KRAFTIGST
# Gennemsnit på cirklen: 350 og 10 grader giver 0 (nord), ikke 180

for (s in unique(okt23$station)) {
  st_data <- okt23 %>% filter(station == s) %>% arrange(desc(fart))
  top12   <- st_data$retning[1:12] * pi / 180   # de 12 timer med mest vind
  x       <- mean(cos(top12))
  y       <- mean(sin(top12))
  gns     <- atan2(y, x)
  gns     <- (gns * 180 / pi) %% 360
  print(paste(s, "-", round(gns), "grader"))
}
# >>> SVAR: Kegnæs 81 grader, Sønderborg 78 grader -> øst


# 17. FIGUR 13: VINDSTYRKE OG PILE
# Pilene peger, hvor vinden blæser HEN

farver <- c("Sønderborg" = "#2C6FAC", "Kegnæs" = "#B22222")

x_akse <- scale_x_datetime(date_breaks = "1 day", date_labels = "%d. %b",
                           expand = expansion(mult = 0.01))

top <- okt23 %>%
  group_by(station) %>%
  slice_max(fart, n = 1, with_ties = FALSE) %>%
  ungroup()
top$tekst <- paste0(format(top$fart, decimal.mark = ","), " m/s")

p_fart <- ggplot(okt23, aes(x = tid, y = fart, color = station)) +
  geom_hline(yintercept = 13.9, linetype = "dashed", color = "grey60") +
  annotate("text", x = min(okt23$tid), y = 13.9, label = "Kuling (13,9 m/s)",
           hjust = 0, vjust = -0.5, size = 3.2, color = "grey45") +
  geom_hline(yintercept = 24.5, linetype = "dashed", color = "grey40") +
  annotate("text", x = min(okt23$tid), y = 24.5, label = "Storm (24,5 m/s)",
           hjust = 0, vjust = -0.5, size = 3.2, color = "grey30") +
  geom_line(linewidth = 1) +
  geom_point(data = top, size = 3, shape = 21, fill = "white", stroke = 1.4) +
  geom_text(data = top, aes(label = tekst), vjust = -1, size = 3.6,
            fontface = "bold", show.legend = FALSE) +
  scale_color_manual(values = farver) +
  x_akse +
  scale_y_continuous(limits = c(0, 30), breaks = seq(0, 30, 5)) +
  labs(x = NULL, y = "Vindstyrke (m/s, timemiddel)", color = NULL) +
  theme_minimal(base_size = 11) +
  theme(legend.position = "top",
        legend.justification = "left",
        axis.text.x = element_blank(),
        panel.grid.minor = element_blank())

pile <- okt23 %>% filter(as.numeric(format(tid, "%H")) %% 4 == 0)   # en pil hver 4. time
pile <- pile %>% filter(!is.na(sektor))                             # ingen pil ved vindstille

p_pil <- ggplot(pile, aes(x = tid, y = station, color = station)) +
  geom_text(aes(label = "↑", angle = -(retning + 180)), size = 5.5, fontface = "bold") +
  scale_color_manual(values = farver, guide = "none") +
  x_akse +
  labs(x = NULL, y = NULL,
       subtitle = "Vindretning: pilene peger, hvor vinden blæser hen (en pil hver 4. time)") +
  theme_minimal(base_size = 11) +
  theme(panel.grid = element_blank(),
        panel.background = element_rect(fill = "grey96", color = NA),
        axis.text.y = element_text(face = "bold", size = 11),
        plot.subtitle = element_text(size = 10, color = "grey35"))

figur13 <- (p_fart / p_pil) +
  plot_layout(heights = c(3.6, 1)) +
  plot_annotation(
    title    = "Østenvinden nåede stormstyrke ved Kegnæs og kuling i Sønderborg",
    subtitle = "Vindstyrke og vindretning, Kegnæs og Sønderborg, 17.–24. oktober 2023 (dansk tid)",
    caption  = "Kilde: DMI (metObs, wind_speed_past1h og wind_dir_past1h) og egne beregninger",
    theme    = theme(plot.title = element_text(face = "bold", size = 15),
                     plot.subtitle = element_text(size = 11, color = "grey40"),
                     plot.caption = element_text(size = 9, color = "grey50")))

figur13
ggsave("figur13_ola3.png", figur13, width = 11, height = 7, dpi = 200, bg = "white")


# 18. FIGUR 14: VINDROSE

okt23$styrke <- cut(okt23$fart, breaks = c(0, 5, 10, 15, Inf),
                    labels = c("0–5", "5–10", "10–15", "over 15"), right = FALSE)

rose_data <- okt23 %>% filter(!is.na(sektor))   # uden vindstille

figur14 <- ggplot(rose_data, aes(x = sektor, fill = styrke)) +
  geom_bar(width = 1, color = "white", show.legend = TRUE) +
  coord_polar(start = -pi / 8) +                # N øverst
  facet_wrap(~station) +
  scale_x_discrete(drop = FALSE) +
  scale_fill_manual(values = c("0–5" = "#C6DBEF", "5–10" = "#6BAED6",
                               "10–15" = "#2171B5", "over 15" = "#08306B"),
                    drop = FALSE) +
  labs(title = "Den kraftige vind kom fra øst ved begge stationer",
       subtitle = "Antal timer fra hver retning, 17.–24. oktober 2023 (timer med vindstille er ikke med)",
       x = NULL, y = "Antal timer", fill = "Vind (m/s)",
       caption = "Kilde: DMI (metObs) og egne beregninger") +
  theme_minimal(base_size = 11) +
  theme(plot.title = element_text(face = "bold", size = 15),
        plot.subtitle = element_text(size = 11, color = "grey40"),
        plot.caption = element_text(size = 9, color = "grey50"),
        strip.text = element_text(face = "bold", size = 12),
        axis.text.x = element_text(face = "bold", size = 11))

figur14
ggsave("figur14_ola3.png", figur14, width = 9, height = 5, dpi = 200, bg = "white")

