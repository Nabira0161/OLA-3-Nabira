# OLA3 – Opgave 5.2c: Sammenligning af de to storme
# Kør 5_1, 5_2a og 5_2b først

# ===============================================================
# OVERBLIK
#   Trin 19: tabel med alle fire stationer -> SVAR
#   Trin 20: Figur 15 (andel timer med kuling)
#
# Feedback: en pointe pr. figur og procent i stedet for antal
# ===============================================================


# 19. TABEL MED ALLE FIRE STATIONER

op_nov$storm <- "November 2022"
op_okt$storm <- "Oktober 2023"

samlet <- rbind(op_nov, op_okt)
samlet$pct_8      <- samlet$timer_8 / samlet$timer * 100
samlet$pct_kuling <- samlet$timer_kuling / samlet$timer * 100

samlet
# >>> SVAR: kuling i Kegnæs 32 %, Sønderborg 16 %, Anholt og Århus Syd 0 %
# >>> Over 8 m/s: Kegnæs 57 %, Sønderborg 33 %, Anholt 20 %, Århus Syd 2 %


# 20. FIGUR 15: ANDEL TIMER MED KULING

samlet$navn  <- paste0(samlet$station, "\n", samlet$storm)
samlet$label <- paste0(format(round(samlet$pct_kuling, 1), decimal.mark = ","), " %")
samlet$farve <- ifelse(samlet$storm == "Oktober 2023", "#B22222", "grey60")

figur15 <- ggplot(samlet, aes(x = reorder(navn, -pct_kuling), y = pct_kuling)) +
  geom_col(fill = samlet$farve, width = 0.6) +
  geom_text(aes(label = label), vjust = -0.5, size = 4) +
  scale_y_continuous(limits = c(0, max(samlet$pct_kuling) * 1.15 + 1)) +
  labs(title = "Kun stormen i 2023 gav kuling, og mest ved kysten på Kegnæs",
       subtitle = "Andel af timerne med middelvind på mindst 13,9 m/s (kuling), 169 timer pr. station",
       x = NULL, y = "Procent af timerne",
       caption = "Kilde: DMI (metObs, timemiddel) og egne beregninger") +
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold", size = 15),
        plot.subtitle = element_text(size = 11, color = "grey40"),
        plot.caption = element_text(size = 9, color = "grey50"),
        panel.grid.major.x = element_blank(),
        panel.grid.minor = element_blank())

figur15
ggsave("figur15_ola3.png", figur15, width = 9, height = 5, dpi = 200, bg = "white")

