library(geodata)
library(sf)
library(terra)
library(ggplot2)


vorschlag.theme <- theme_bw(base_size = 12) +
  theme(
    plot.title = element_text(
      size = 25,
      face = "bold",
      color = "black",
      margin = margin(b = 5, t = 15, l = 15),
      family = "Z003"
    ),
    plot.subtitle = element_text(
      size = 18,
      color = "#444444",
      margin = margin(b = 10, l = 15)
    ),
    plot.caption = element_text(
      size = 10,
      color = "black",
      margin = margin(t = 5),
      hjust = 1
    ),
    axis.text = element_text(
      size = 9,
      color = "black"
    ),
    plot.title.position = "plot",
    panel.grid.minor = element_blank(),
    panel.grid.major = element_line(
      linetype = "dotted",
      linewidth = .3,
      color = "#C0C0C0"
    ),
    panel.grid.major.x = element_blank(),
    panel.background = element_blank(),
    plot.background = element_rect(
      fill = NA,
      linewidth = 3
    ),
    legend.position = "top",
    legend.justification = "right",
    legend.key.width = grid::unit(15, "pt")
  )

#Extremtage pro Jahr, deutscher Durchschnitt
#xtrm.p.yr <- day.max.analysis |> 
#  filter(Ort.ID == 9999, year(Datum) != 2026) |>
#  group_by('Jahr' = year(Datum)) |> 
#  summarise('Extremtage' = sum(Extrem)) |>
#  ggplot(aes(Jahr, Extremtage)) +
#  geom_line() + #geom_smooth?
#  labs(
#    title = element_blank(),
#    caption = "Schnitt aus 16 deutschen Standorten"
# )

#Extremtage pro Jahr Balken, deutscher Durchschnitt
#day.max.analysis |>
#  filter(Ort.ID == 9999, year(Datum) != 2026) |>
#  group_by('Jahr' = year(Datum)) |>
#  summarise('Extremtage' = sum(Extrem, na.rm = TRUE)) |>
#  ggplot(aes(Jahr, Extremtage)) + geom_col()

#Extremtage pro Jahrzehnt, deutscher Durchschnitt
#day.max.analysis |>
#  filter(Ort.ID == 9999, year(Datum) != 2026) |>
#  group_by('Jahr' = year(Datum)) |>
#  summarise('Extremtage' = sum(Extrem, na.rm = TRUE)) |>
#  ggplot(aes(as.factor((Jahr %/% 10) * 10), Extremtage)) + labs(x = "Jahrzehnt") +
#  geom_boxplot()

#Hitzewellen pro Jahr, deutscher Durchschnitt
#heatwavesyearly <- heat.waves |>
#  filter(Ort.ID == 9999, year(Beginn) != 2026) |>
#  group_by('Jahr' = year(Beginn)) |>
#  summarise('Hitzewellen' = n()) |>
#  ggplot(aes(Jahr, Hitzewellen)) + geom_line()

#Hitzewellen pro Jahr Balken, deutscher Durchschnitt
#heat.waves |>
#  filter(Ort.ID == 9999, year(Beginn) != 2026) |>
#  group_by('Jahr' = year(Beginn)) |>
#  summarise('Hitzewellen' = n()) |>
#  ggplot(aes(Jahr, Hitzewellen)) + geom_col()


#Hitzewellen pro Jahrzehnt Boxplot, deutscher Durchschnitt
#day.max.analysis |>
#  filter(Ort.ID == 9999, year(Datum) != 2026) |>
#  group_by('Jahr' = year(Datum)) |>
#  summarise('Hitzewellen' = sum(Beginn.Hw, na.rm = TRUE)) |>
#  ggplot(aes(as.factor((Jahr %/% 10) * 10), Hitzewellen)) + labs(x = "Jahrzehnt") +
#  geom_boxplot()

#Dauer vs. Intensität von Hitzewellen, deutscher Mittelwert
#heat.waves |>
#  filter(Ort.ID == 9999) |>
#  ggplot(aes(Dauer, Intensität.m)) + 
#  geom_bin_2d(binwidth = c(1, 1/3)) +
#  scale_fill_gradient(low = "#9999BB", high = "#111166") +
#  geom_smooth(method = "loess", #ich messe dieser Linie wenig Aussagekraft bei
#              se = FALSE, 
#              color = "red")

#mittlere Intensität von Hitzewellen pro Jahr, deutscher Durchschnitt
#heat.waves |>
#  filter(Ort.ID == 9999, year(Beginn) != 2026) |>
#  group_by('Jahr' = year(Beginn)) |>
#  summarise('m.Intensität' = sum(Intensität.m)) |>
#  ggplot(aes(Jahr, m.Intensität)) + geom_line()

#kumulierte Intensität von Hitzewellen pro Jahr, deutscher Durchschnitt
#intensity.c |>
#  filter(Ort.ID == 9999) |>
#  ggplot(aes(Jahr, Intensität.k)) + geom_line()

#Dauer vs. Intensität von Hitzewellen, nur die stationen
temp.df <- heat.waves |>
  filter(Ort.ID != 9999)

correlationf4 <- ggplot(temp.df, aes(Dauer, Intensität.m)) + 
  geom_bin_2d(binwidth = c(1, 1/3)) +
  scale_fill_gradient(low = "#E0E1FF", high = "#111166") +
  geom_smooth(method = "lm", 
              se = FALSE, 
              color = "red") +
  labs(title = "Assoziation Hitzewellen",
       subtitle = "Dauer und mittlere Intensität",
       fill = "Anzahl",
       caption = paste0("Pearson: ", round(cor(temp.df$Dauer, temp.df$Intensität.m), 4),
                        "\nGoodman Kruskal Gamma: ", round(GKGamma(temp.df$Dauer, temp.df$Intensität.m), 4),
                        "\nSpearman: ", round(cor(temp.df$Dauer, temp.df$Intensität.m, method = "spearman"), 4))) +
  vorschlag.theme

rm(temp.df)

#f2 dauer
f2duration <- heat.waves |>
  filter(year(Beginn) != 2026, Ort.ID != 9999) |>
  group_by('Jahr' = year(Beginn)) |>
  summarise('Dauer.m' = mean(Dauer)) |>
  ungroup() |>
  ggplot(aes(Jahr, Dauer.m)) +
  geom_line() +
  geom_smooth(
    method = "lm",
    se = FALSE,
    color = "red"
  )

#f2 mittlere Intensität
f2mi <- heat.waves |>
  filter(year(Beginn) != 2026, Ort.ID != 9999) |>
  group_by('Jahr' = year(Beginn)) |>
  summarise('Intensität.m' = mean(Intensität.m)) |>
  ungroup() |>
  ggplot(aes(Jahr, Intensität.m)) +
  geom_line() +
  geom_smooth(
    method = "lm",
    se = FALSE,
    color = "red"
  )

#f2 kumulierte Intensität
f2ci <- intensity.c |>
  filter(Jahr != 2026, Ort.ID != 9999) |>
  group_by(Jahr) |>
  summarise('Intensität.k' = mean(Intensität.k)) |>
  ungroup() |>
  ggplot(aes(Jahr, Intensität.k)) +
  geom_line() +
  geom_smooth(method = "lm",
              se = FALSE,
              color = "red")

#f3 
heat.waves |>
  filter(Ort.ID != 9999, year(Beginn) != 2026) |>
  group_by(Ort.ID, 'Jahr' = year(Beginn)) |>
  summarise('Hitzewellen' = n()) |>
  ungroup() |>
  ggplot(aes(Jahr, Hitzewellen)) +
  geom_line() +
  geom_smooth(method = "lm",
              se = FALSE,
              color = "red") +
  facet_wrap(~ Ort.ID, ncol = 4)

dates <- ymd(c(
  "2026-01-15",
  "2026-05-04",
  "2026-07-15",
  "2026-09-23",
  "2026-12-31"))

quarter(dates, fiscal_start = 12)
quarter(dates, type = "year.quarter", fiscal_start = 12)

heat.waves <- heat.waves |>
  mutate(Saison = factor(quarter(Beginn, fiscal_start = 12),
                         levels = 1:4,
                         labels = c("Winter", "Frühling", "Sommer", "Herbst")),
         Saison.Jahr = year(Beginn) + (month(Beginn) == 12))

heat.waves |>
  filter(Ort.ID != 9999,
         Saison.Jahr >= 1982,
         Saison.Jahr <= 2025) |>
  count(Saison.Jahr, Saison, name = "Anzahl") |>
  ggplot(aes(x = Saison.Jahr, y = Anzahl)) +
  geom_line() +
  geom_smooth(method = "lm", se = FALSE, color = "red") +
  facet_wrap(~ Saison, ncol = 2) 

#lädt borders von Deutschland aus dem geodata-package
germany <- gadm(country = "Germany", level = 1, path = ".")
#ändert Obiges ins sf-format
germany <- sf::st_as_sf(germany)
#GPS-Daten aus https://www.dwd.de/DE/leistungen/klimadatendeutschland/statliste/statlex_html.html?view=nasPublication
wetterstationen.gps <- data.frame("Ort.ID" = SDO_IDs[-17], "Lat" = c(52.4676, 51.7234, 53.0451, 51.4041, 48.0232, 48.4538, 52.5129, 47.483, 51.3151, 52.209, 55.011,
                                                          49.0425, 54.1803, 49.7479, 49.7704, 49.5063),
                                  "Long" = c(13.402, 10.6021, 8.7981, 6.9677, 7.8343, 8.409, 11.3942, 11.0621, 12.4462,
                                             14.118, 8.4125, 12.1019, 12.0808, 6.6583, 9.9576, 8.5584))



intensity.c.gesamt$Ort.ID <- as.numeric(
  as.character(intensity.c.gesamt$Ort.ID)
) 


wetterstationen.gps <- left_join(wetterstationen.gps, intensity.c.gesamt, by = join_by(Ort.ID))


wetterstationen.gps <- sf::st_as_sf(wetterstationen.gps, coords=c('Long', 'Lat'), crs = crs(germany))
#plottet Deutschlandkarte mit state boundaries und den Wetterstationen mit Achsenbeschriftungen Long und lat
ggplot() + 
  geom_sf(data = germany, 
          colour = "grey10",
          fill = "#fff7bc") + 
  geom_sf(data = wetterstationen.gps,
          aes(col = Intensität.k.gesamt),
          size = 4.0) + 
  coord_sf() +
  theme_bw() +
  labs(color = "kumulative Intensität",
       title = "DWD Weather Stations",
       x = "Longitude",
       y = "Latitude")

#Extremtage pro Jahr
temp.df <- day.max.analysis |>
  filter(year(Datum) != 2026) |>
  group_by('Jahr' = year(Datum), Ort.ID) |>
  summarise('Extrem.yr' = sum(Extrem, na.rm = TRUE)) |>
  ungroup() |>
  group_by(Ort.ID) |>
  mutate('Lauf.extrem.yr' = LaufendesMittel(Extrem.yr, 5),
         Extrem.yr = ifelse(Extrem.yr == 0, NA, Extrem.yr))

xtrm.p.yr <- ggplot(temp.df ,aes(Jahr)) +
  geom_line(data = filter(temp.df, Ort.ID != 9999),
            mapping = aes(y = Extrem.yr, group = Ort.ID, colour = "einzelne Orte")) + 
  geom_line(data = filter(temp.df, Ort.ID == 9999),
            mapping = aes(y = Extrem.yr, colour = "dt. Mittel"),
            linewidth = 1.5) +
  geom_line(data = filter(temp.df, Ort.ID == 9999),
            mapping = aes(y = Lauf.extrem.yr, colour = "dt. gleitendes Mittel\n(5 Jahre, rückwärts)"),
            linewidth = 1.5,
            alpha = 2 / 3) + 
  labs(title = "Extremtage pro Jahr",
       subtitle = "deutscher Mittelwert",
       caption = "Mittelwert aus THW von 16 Standorten",
       y = "Extremtage pro Jahr",
       x = "Jahr",
       colour = "") +
  scale_colour_manual(values = c(
    "einzelne Orte" = "#BBBBBB",
    "dt. Mittel" = "black",
    "dt. gleitendes Mittel\n(5 Jahre, rückwärts)" = "red"
  )) +
  vorschlag.theme

rm(temp.df)

temp.df <- heat.waves |>
  filter(year(Beginn) != 2026) |>
  count(Ort.ID, 'Jahr' = year(Beginn))

#Hitzewellen pro Jahr
hw.p.yr <- ggplot(temp.df, aes(Jahr)) +
  geom_line(data = filter(temp.df, Ort.ID != 9999),
            mapping = aes(y = n, group = Ort.ID, colour = "einzelne Orte")) + 
  geom_line(data = filter(temp.df, Ort.ID == 9999),
            mapping = aes(y = n, colour = "dt. Mittel"),
            linewidth = 1.5) +
  geom_line(data = filter(temp.df, Ort.ID == 9999),
            mapping = aes(y = LaufendesMittel(n, 5), colour = "dt. gleitendes Mittel\n(5 Jahre, rückwärts)"),
            linewidth = 1.5,
            alpha = 2 / 3) + 
  labs(title = "Hitzewellen pro Jahr",
       subtitle = "deutscher Mittelwert",
       caption = "Mittelwert aus THW von 16 Standorten",
       y = "Hitzewellen pro Jahr",
       x = "Jahr",
       colour = "") +
  scale_colour_manual(values = c(
    "einzelne Orte" = "#BBBBBB",
    "dt. Mittel" = "black",
    "dt. gleitendes Mittel\n(5 Jahre, rückwärts)" = "red"
  )) +
  vorschlag.theme

rm(temp.df)

#Dauer der Hitzewellen
dur.hw.rel <- heat.waves |>
  filter(year(Beginn) != 2026, Ort.ID != 9999) |>
  mutate('Jahr' = year(Beginn),
         Dauer = factor(case_when(
           Dauer < 5 ~ "kurz (3-4 Tage)",
           Dauer < 8 ~ "mittel (5-7 Tage)",
           .default = "lang (>7 Tage)"
         ),
         levels = c("kurz (3-4 Tage)", "mittel (5-7 Tage)", "lang (>7 Tage)"),
         ordered = TRUE)) |>
  count(Jahr, Dauer) |>
  ggplot(aes(Jahr, n, fill = Dauer)) +
  geom_col(position = position_fill(reverse = TRUE)) +
  scale_fill_manual(values = c("#FFBF00", "#FF8800", "#FF0000")) + 
  labs(title = "Dauer der Hitzewellen",
       subtitle = "Anteile",
       y = "Anteil",
       x = "Jahr") +
  vorschlag.theme


#f2 dauer
f2.dura <- heat.waves |>
  filter(year(Beginn) != 2026, Ort.ID != 9999) |>
  mutate(Jahr = year(Beginn)) |>
  group_by(Jahr) |>
  mutate(Dauer.m = mean(Dauer)) |>
  ungroup() |>
  mutate(Dauer = factor(case_when(
    Dauer == 3 ~ "3 Tage",
    Dauer == 4 ~ "4 Tage",
    Dauer == 5 ~ "5 Tage",
    Dauer == 6 ~ "6 Tage",
    Dauer >= 7 ~ "7+ Tage"
  ),
  levels = c("3 Tage", "4 Tage", "5 Tage",
             "6 Tage", "7+ Tage"),
  ordered = TRUE)) |>
  count(Jahr, Dauer, Dauer.m) |>
  group_by(Jahr) |>
  mutate(Anteil = n / sum(n),
         Hoehe = Anteil * Dauer.m) |>
  ungroup() |>
  ggplot(aes(Jahr, Hoehe, fill = Dauer)) +
  geom_col(position = position_stack(reverse = TRUE)) +
  scale_fill_manual(values = c("#FFDF00", "#FFBF00",
                               "#FF8800", "#FF4400",
                               "#FF0000")) +
  labs(title = "Dauer der Hitzewellen",
       y = "Durchschnittliche Dauer",
       x = "Jahr") +
  vorschlag.theme



#f3 saisonal
anz.hw.jahreszeit <- heat.waves |>
  filter(year(Beginn) >= 1980,
         year(Beginn) <= 2025,
         Ort.ID != 9999) |>
  mutate(Jahr = year(Beginn),
         Tag = format(Beginn, "%m-%d"),
         Jahreszeit = factor(case_when(
           Tag < format(dates[2], "%m-%d") ~ "Winter",
           Tag < format(dates[3], "%m-%d") ~ "Frühling",
           Tag < format(dates[4], "%m-%d") ~ "Sommer",
           .default = "Herbst"
         ),
         levels = c("Winter", "Frühling", "Sommer", "Herbst"))) |>
  count(Jahr, Jahreszeit) |>
  mutate(n = n / 16) |> #vielleicht statt 16 
  ggplot(aes(Jahr, n, fill = Jahreszeit)) +
  geom_col(position = position_stack(reverse = TRUE)) +
  scale_fill_manual(values = c("blue", "green", "red", "yellow")) + # farben müssen noch ausgewählt werden
  labs(title = "Anzahl der Hitzewellen",
       y = "Anzahl der Hitzewellen",
       x = "Jahr") +
  vorschlag.theme
  
  
  
  
  
  
  
  #Dauer vs. Intensität von Hitzewellen, deutscher Mittelwert
  f4correlation <- heat.waves |>
    filter(Ort.ID != 9999) |>
    ggplot(aes(Dauer, Intensität.m)) +
    geom_bin_2d(binwidth = c(1, 1/2)) +
    scale_fill_gradient(
      low = "#FFF0B3",
      high = "#990000",
      trans = "sqrt"
    ) +
    labs(title = "Dauer und Intensität von Hitzewellen",
         x = "Dauer",
         y = "Mittlere Intensität") +
    vorschlag.theme
  
  
  
  
  wetterstationen.gps$Name <- c(
    "Berlin",
    "Braunlage",
    "Bremen",
    "Essen",
    "Freiburg",
    "Freudenstadt",
    "Gardelegen",
    "Garmisch-Partenkirchen",
    "Leipzig",
    "Lindenberg",
    "List auf Sylt",
    "Regensburg",
    "Rostock",
    "Trier",
    "Würzburg",
    "Mannheim"
  )
  
  
  #Karte der evaluierten DWD-Stationen
  map.stations <- ggplot() + 
    geom_sf(data = germany, 
            colour = "#777777",
            fill = "#fff7bc") + 
    geom_sf(data = wetterstationen.gps,
            colour = "grey10",
            size = 3.0) + 
    geom_sf_text(data = wetterstationen.gps,
                 aes(label = Name),
                 size = 3,
                 nudge_y = -0.2,
                 colour = "black") +
    coord_sf() +
    theme_bw() +
    labs(title = "Ausgewertete DWD-Stationen",
         x = "Longitude",
         y = "Latitude") 
  
  #Zeitreihe der fehlenden Tage je Ort
  missing.days.df <- day.max |>
    filter(is.na(Celsius.max)) |> 
    count(Ort.ID, Jahr = year(Datum)) 
    
  temp.SDO_IDs <- data.frame(
    Ort.Name = names(SDO_IDs), Ort.ID = factor(SDO_IDs))
  
  missing.days.plot <- missing.days.df |>
    left_join(temp.SDO_IDs) |>
    ggplot(aes(Jahr, Ort.Name, fill = n)) + 
    geom_tile() +
    scale_fill_gradient2(
      low = "white", mid = "#BBBBBB", high = "#b2182b", 
      midpoint = 15, na.value = "black", name = "Fehlende Tage pro Jahr") +
    labs(title = element_blank(), x = "Jahr", y = element_blank()) +
    vorschlag.theme
  
  rm(temp.SDO_IDs)
  
  
 #f3 regio unterschiede 
  intensity.vergleich <- intensity.c |>
    ungroup() |>
    filter(Ort.ID != 9999) |>
    group_by(Ort.ID) |>
    summarise(
     `1981-1985` = sum(Intensität.k[Jahr %in% 1981:1985]),
     `2021-2025` = sum(Intensität.k[Jahr %in% 2021:2025]),
     .groups = "drop"
    ) |>
    mutate(
    #`1981-1985` = if_else(
    #Ort.ID == 2928,
    #mean(`1981-1985`[Ort.ID != 2928], na.rm = TRUE),
    #`1981-1985`
    #),
    Prozentänderung = (`2021-2025` / `1981-1985`) * 100
    )
  
  wetterstationen.vergleich <- wetterstationen.gps |>
    mutate(Ort.ID = as.character(Ort.ID)) |>
    left_join(
      intensity.vergleich |>
        mutate(Ort.ID = as.character(Ort.ID)) |>
        select(Ort.ID, Prozentänderung),
      by = "Ort.ID"
    )


  
  map.increase <- ggplot() + 
    geom_sf(data = germany, 
            colour = "#777777",
            fill = "#fff7bc") + 
    geom_sf(data = wetterstationen.vergleich,
            aes(colour = Prozentänderung),
            size = 5.0) +
    scale_colour_gradient(low = "#7777FF", high = "#990000",
      name = "Änderung (%)"
    ) +
    coord_sf() +
    labs(
      title = "zeitliche Änderung der kumulierten Intensität regional",
      subtitle = "Änderung 2021–2025 ggü. 1981–1985",
      caption = "Leipzig-Holzhausen hat im ersten Intervall keine Daten",
      x = "Longitude",
      y = "Latitude"
    ) +
    vorschlag.theme +
    theme(legend.position = "right")
  
  c.int.p.loc <- \() {
    temp.df <- heat.waves |>
      filter(DateCentered(Beginn, Ende) != 2026) |>
      group_by(Ort.ID) |>
      summarise('m.Intensität' = mean(Intensität.m),
                'Anzahl' = n(),
                'Dauer' = mean(Dauer)) |>
      inner_join(data.frame('Ort.ID' = factor(SDO_IDs), 
                            'Ortsname' = names(SDO_IDs)))
    ggplot(temp.df, aes(Dauer, m.Intensität, size = Anzahl)) +
      geom_point(aes(alpha = 2 / 3)) +
      scale_size_area(max_size = 10) + 
      coord_cartesian(xlim = c(4.25, 6)) +
      geom_text(data = subset(temp.df, m.Intensität < 8 | m.Intensität > 9.1),
                mapping = aes(label = Ortsname),
                size = 4,
                nudge_y = -1 / 3) +
      labs(title = "kumulierte Intensität aufgespaltet",
           subtitle = "nach Wetterstation",
           caption = "Leipzig-Holzhausen fehlen Jahre",
           y = "mittl. Intensität [°C]",
           x = "Dauer [Tage]",
           size = "Hitzewellen") +
      guides(alpha = "none") +
      vorschlag.theme
  }
