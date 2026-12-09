# OLA3 – Opgave 5.2a: Stormen i november 2022 ved Århus Syd og Anholt
# Kør OLA3_opgave5_1.R først

# ===============================================================
# OVERBLIK
#   Trin 5: hent data
#   Trin 6: kontrol af data
#   Trin 7: grader -> kompasretning
#   Trin 8: maksimum og timer pr. retning   -> SVAR
#   Trin 9: retning, når vinden var kraftigst -> SVAR
#   Trin 10: Figur 11 (vindstyrke og pile)
#   Trin 11: Figur 12 (vindrose)
#
# DMI: kuling fra 13,9 m/s, storm fra 24,5 m/s. Mine tal er timemiddel
# ===============================================================


# 5. HENT DATA
# Stationerne er givet i opgaven
# >>> EKSAMEN: et helt år for Århus: fra <- "2023-01-01T00:00:00Z", til <- "2023-12-31T23:00:00Z"

fra <- "2022-11-14T00:00:00Z"
til <- "2022-11-21T00:00:00Z"

aarhus <- hent_vind("06074", "Århus Syd", fra, til)
anholt <- hent_vind("06079", "Anholt", fra, til)

nov22 <- rbind(aarhus, anholt)


# 6. KONTROL AF DATA

table(nov22$station)                            # 169 timer pr. station
sum(duplicated(nov22[, c("tid", "station")]))   # skal være 0
sum(is.na(nov22$fart))                          # skal være 0
sum(is.na(nov22$retning))                       # skal være 0
nov22[nov22$retning == 0, ]                     # vindstille


# 7. GRADER -> KOMPASRETNING
# Hver retning dækker 45 grader

sektorer <- c("N", "NØ", "Ø", "SØ", "S", "SV", "V", "NV")

nr <- round(nov22$retning / 45)                 # 90 -> 2, 360 -> 8
nr <- nr %% 8 + 1                               # 8 -> nord igen
nov22$sektor <- sektorer[nr]
nov22$sektor <- factor(nov22$sektor, levels = sektorer)
nov22$sektor[nov22$retning == 0] <- NA          # vindstille har ingen retning


# 8. MAKSIMUM OG TIMER PR. RETNING

op_nov <- nov22 %>%
  group_by(station) %>%
  summarise(max_fart     = max(fart),
            tid_max      = tid[which.max(fart)],
            timer        = n(),
            timer_8      = sum(fart > 8),
            timer_kuling = sum(fart >= 13.9))

op_nov

table(nov22$station, nov22$sektor)                                     # alle timer
table(nov22$station[nov22$fart > 8], nov22$sektor[nov22$fart > 8])     # over 8 m/s
# >>> SVAR: Anholt max 12,6 m/s, 34 timer over 8 | Århus Syd max 8,2 m/s, 3 timer over 8 | ingen kuling
# >>> Alle timer: mest Ø og SØ. Over 8 m/s på Anholt: 23 af 34 fra NØ


# 9. RETNING, NÅR VINDEN VAR KRAFTIGST
# Gennemsnit på cirklen: 350 og 10 grader giver 0 (nord), ikke 180

for (s in unique(nov22$station)) {
  st_data <- nov22 %>% filter(station == s) %>% arrange(desc(fart))
  top12   <- st_data$retning[1:12] * pi / 180   # de 12 timer med mest vind
  x       <- mean(cos(top12))
  y       <- mean(sin(top12))
  gns     <- atan2(y, x)
  gns     <- (gns * 180 / pi) %% 360
  print(paste(s, "-", round(gns), "grader"))
}
# >>> SVAR: Anholt 48 grader (NØ), Århus Syd 104 grader (Ø)


# 10. FIGUR 11: VINDSTYRKE OG PILE
# Pilene peger, hvor vinden blæser HEN

farver <- c("Århus Syd" = "#2C6FAC", "Anholt" = "#B22222")

x_akse <- scale_x_datetime(date_breaks = "1 day", date_labels = "%d. %b",
                           expand = expansion(mult = 0.01))

top <- nov22 %>%
  group_by(station) %>%
  slice_max(fart, n = 1, with_ties = FALSE) %>%
  ungroup()
top$tekst <- paste0(format(top$fart, decimal.mark = ","), " m/s")

p_fart <- ggplot(nov22, aes(x = tid, y = fart, color = station)) +
  geom_hline(yintercept = 13.9, linetype = "dashed", color = "grey60") +
  annotate("text", x = min(nov22$tid), y = 13.9, label = "Kuling (13,9 m/s)",
           hjust = 0, vjust = -0.5, size = 3.2, color = "grey45") +
  geom_line(linewidth = 1) +
  geom_point(data = top, size = 3, shape = 21, fill = "white", stroke = 1.4) +
  geom_text(data = top, aes(label = tekst), vjust = -1, size = 3.6,
            fontface = "bold", show.legend = FALSE) +
  scale_color_manual(values = farver) +
  x_akse +
  scale_y_continuous(limits = c(0, 16), breaks = seq(0, 15, 5)) +
  labs(x = NULL, y = "Vindstyrke (m/s, timemiddel)", color = NULL) +
  theme_minimal(base_size = 11) +
  theme(legend.position = "top",
        legend.justification = "left",
        axis.text.x = element_blank(),
        panel.grid.minor = element_blank())

pile <- nov22 %>% filter(as.numeric(format(tid, "%H")) %% 4 == 0)   # en pil hver 4. time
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

figur11 <- (p_fart / p_pil) +
  plot_layout(heights = c(3.6, 1)) +
  plot_annotation(
    title    = "Østenvinden ramte Anholt hårdere end Århus Syd, men ingen af dem nåede kuling",
    subtitle = "Vindstyrke og vindretning, Århus Syd og Anholt, 14.–21. november 2022 (dansk tid)",
    caption  = "Kilde: DMI (metObs, wind_speed_past1h og wind_dir_past1h) og egne beregninger",
    theme    = theme(plot.title = element_text(face = "bold", size = 15),
                     plot.subtitle = element_text(size = 11, color = "grey40"),
                     plot.caption = element_text(size = 9, color = "grey50")))

figur11
ggsave("figur11_ola3.png", figur11, width = 11, height = 7, dpi = 200, bg = "white")


# 11. FIGUR 12: VINDROSE

nov22$styrke <- cut(nov22$fart, breaks = c(0, 5, 10, 15, Inf),
                    labels = c("0–5", "5–10", "10–15", "over 15"), right = FALSE)

rose_data <- nov22 %>% filter(!is.na(sektor))   # uden vindstille

figur12 <- ggplot(rose_data, aes(x = sektor, fill = styrke)) +
  geom_bar(width = 1, color = "white", show.legend = TRUE) +
  coord_polar(start = -pi / 8) +                # N øverst
  facet_wrap(~station) +
  scale_x_discrete(drop = FALSE) +
  scale_fill_manual(values = c("0–5" = "#C6DBEF", "5–10" = "#6BAED6",
                               "10–15" = "#2171B5", "over 15" = "#08306B"),
                    drop = FALSE) +
  labs(title = "Vinden kom fra øst og sydøst ved begge stationer",
       subtitle = "Antal timer fra hver retning, 14.–21. november 2022 (169 timer pr. station)",
       x = NULL, y = "Antal timer", fill = "Vind (m/s)",
       caption = "Kilde: DMI (metObs) og egne beregninger") +
  theme_minimal(base_size = 11) +
  theme(plot.title = element_text(face = "bold", size = 15),
        plot.subtitle = element_text(size = 11, color = "grey40"),
        plot.caption = element_text(size = 9, color = "grey50"),
        strip.text = element_text(face = "bold", size = 12),
        axis.text.x = element_text(face = "bold", size = 11))

figur12
ggsave("figur12_ola3.png", figur12, width = 9, height = 5, dpi = 200, bg = "white")
