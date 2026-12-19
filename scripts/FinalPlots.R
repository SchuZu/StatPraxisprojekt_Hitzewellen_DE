# Plots/Tabellen nach Reihenfolge in der Präsentation sortiert (nicht nach Fragen)
library(geodata)
library(sf)
library(terra)
library(ggplot2)
library(gt)
library(patchwork)


vorschlag.theme <- theme_bw(base_size = 12) +
  theme(
    plot.title = element_text(
      size = 25,
      face = "bold",
      color = "black",
      margin = margin(b = 5, t = 15, l = 15),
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
    plot.margin = margin(t = 15, r = 15, b = 15, l = 15, unit = "pt"),
    legend.position = "top",
    legend.justification = "right",
    legend.key.width = grid::unit(15, "pt"),
    geom.col = element_geom(fill = "steelblue"),
    geom.point = element_geom(colour = "steelblue"))

live.theme <- list( 
  theme(
    plot.title = element_blank(),
    plot.subtitle = element_blank(),
    panel.grid.major = element_line(
      linetype = "dotted",
      linewidth = .3,
      color = "#333333"
    )
  )
)

# Einführung
# Karte der evaluierten DWD-Stationen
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

# Datenqualität
# df mit allen Stationen und Orten, wie viele Tage fehlend pro Jahr
missing.days.df <- day.max |>
  count(Ort.ID, Jahr = year(Datum), "fehlend" = is.na(Celsius.max))

# Ort.ID und Name für spätere Zuordnung
temp.SDO_IDs <- data.frame(
  Ort.ID = factor(SDO_IDs), 
  Ort.Name = names(SDO_IDs))

# TODO
# Da Ort.ID in missing.days.df ein factor ist, 
# muss er das für den späteren ljoin hier auch sein
# für Ordnung nach Breitengrad wetterstationen.gps
# df nachträglich als factor auch kompliziert oder ich zu müde :p
# temp.SDO_IDs <- data.frame(
#   Ort.ID = as.numeric(SDO_IDs[-17]), 
#   Ort.Name = as.character(names(SDO_IDs[-17]))) |>
#   left_join(wetterstationen.gps, join_by(Ort.ID == Ort.ID))
  

# Zeitreihe der fehlenden Tage je Ort
missing.days.plot <- missing.days.df |>
  left_join(temp.SDO_IDs) |>
  mutate(fill_n = if_else(fehlend, n, NA_real_)) |>
  ggplot(aes(Jahr, Ort.Name, fill = fill_n)) + 
  geom_tile() +
  scale_fill_gradient2(
    low = "white", mid = "#BBBBBB", high = "purple", 
    midpoint = 15, na.value = "transparent", name = "Fehlende Tage pro Jahr") +
  labs(title = element_blank(), x = "Jahr", y = element_blank()) +
  # Trennlinie Referenzzeitraum - Auswertungszeitraum
  geom_vline(xintercept = 1981, linetype = "dotted", linewidth = 0.75) +
  vorschlag.theme

stations.missing <- map.stations + missing.days.plot + plot_layout(widths = c(1, 1))


# Frage 1 - Extremtage:
xtrm.p.yr <- day.max.analysis |> 
  filter(year(Datum) != 2026) |>
  group_by('Jahr' = year(Datum), Ort.ID) |> 
  summarise('Extremtage' = sum(Extrem, na.rm = TRUE)) |> 
  ungroup(Ort.ID) |>
  summarise(Extremtage = mean(Extremtage)) |>
  ggplot(aes(Jahr, Extremtage)) +
  geom_col() +
  labs(
    title = "Extremtage pro Jahr",
    subtitle = "deutscher Durchschnitt",
    caption = "Schnitt aus 16 deutschen Standorten",
    colour = ""
  ) +
  geom_line(data = data.frame(Extremtage = rep(36, times = 47),
                              Jahr = 1980:2026), 
            mapping = aes(Jahr, Extremtage, colour = "Referenzzeitraum"), 
            linewidth = 1.5) +
  scale_color_manual(values = c("Referenzzeitraum" = "red")) +
  vorschlag.theme

# Frage 2
# Beispieltabelle mittl. Int.
m.int.table <- tibble(
  day.max.analysis |> 
    filter(Ort.ID == 5705, Datum %in% c("1986-06-14", "1986-06-15", "1986-06-16", "1986-06-17", "1986-06-18")) |> 
    select(Datum, Celsius.max, Quantil),
  ref.mean |>
    filter(Ort.ID == 5705, Datum %in% c("1972-06-14", "1972-06-15", "1972-06-16", "1972-06-17", "1972-06-18")) |>
    select(Durchschnitt) |>
    mutate(Durchschnitt = round(Durchschnitt, 1))
) |>
  select(-Ort.ID)

# Dauer Hitzewellen absolut
hw.p.yr.abs <- heat.waves |>
  filter(DateCentered(Beginn, Ende) != 2026) |>
  mutate(Dauer = factor(case_when(
             Dauer == 3 ~ "3 Tage",
             Dauer == 4 ~ "4 Tage",
             Dauer == 5 ~ "5 Tage",
             Dauer == 6 ~ "6 Tage",
            .default = "7+ Tage"),
          ordered = TRUE),
         'Jahr' = DateCentered(Beginn, Ende)) |>
  group_by(Jahr) |>
  mutate(Stationen = n_distinct(Ort.ID)) |>
  count(Jahr, Dauer, Stationen) |>
  mutate('Hitzewellen' = n / Stationen) |>
  ggplot(aes(Jahr, Hitzewellen, fill = Dauer)) + 
  geom_col(position = position_stack(reverse = TRUE)) +
  labs(
    title = "Hitzewellen pro Jahr",
    subtitle = "deutscher Durchschnitt"
  ) +
  vorschlag.theme +
  scale_fill_manual(values = c("#BDD7E7", "#6BAED6","#807DBA", "#6A51A3","#3F007D"))

#durchschnittliche Dauer Hitzewellen
dur.hw.avg <- \() {
  temp.df <- heat.waves |>
    filter(DateCentered(Beginn, Ende) != 2026) |>
    group_by(Jahr = DateCentered(Beginn, Ende), Ort.ID) |>
    summarise('Dauer.m' = mean(Dauer)) |>
    ungroup()
  
  mean.df <- temp.df |>
    summarise(Dauer.m = mean(Dauer.m), .by = Jahr) |>
    ungroup() |>
    mutate(l.Durchschnitt = LaufendesMittel(Dauer.m, 5))
  
  ggplot(temp.df, aes(Jahr)) +
    geom_line(data = temp.df,
              aes(y = Dauer.m, group = Ort.ID, colour = "einzelne Orte")) +
    geom_line(data = mean.df,
              aes(y = Dauer.m, colour = "dt. Mittel"),
              linewidth = 1.5) +
    geom_line(data = mean.df,
              aes(y = l.Durchschnitt,
                  colour = "dt. gleitendes Mittel\n(5 Jahre, zentriert)"),
              linewidth = 1.5,
              alpha = 2 / 3) +
    labs(
      title = "Mittlere Dauer der Hitzewellen",
      y = "mittl. Dauer [Tage]",
      x = "Jahr",
      colour = ""
    ) +
    scale_colour_manual(values = c(
      "einzelne Orte" = "#BBBBBB",
      "dt. Mittel" = "black",
      "dt. gleitendes Mittel\n(5 Jahre, zentriert)" = "red"
    )) +
    vorschlag.theme
}

# mittl. Int.
m.int.avg <- \() {
  temp.df <- heat.waves |>
    filter(DateCentered(Beginn, Ende) != 2026) |>
    group_by('Jahr' = DateCentered(Beginn, Ende), Ort.ID) |>
    summarise('Int.m' = mean(Intensität.m, na.rm = TRUE), .groups = "drop") |>
    mutate(Int.m = ifelse(Int.m == 0, NA, Int.m))
  
  mean.df <- temp.df |>
    summarise(Int.m = mean(Int.m), .by = Jahr) |>
    ungroup() |>
    mutate(l.Durchschnitt = LaufendesMittel(Int.m, 5))
  
  ggplot(temp.df, aes(Jahr)) +
    geom_line(data = temp.df,
              mapping = aes(y = Int.m, group = Ort.ID, colour = "einzelne Orte")) + 
    geom_line(data = mean.df,
              mapping = aes(y = Int.m, colour = "dt. Mittel"),
              linewidth = 1.5) +
    geom_line(data = mean.df,
              mapping = aes(y = l.Durchschnitt, colour = "dt. gleitendes Mittel\n(5 Jahre, zentriert)"),
              linewidth = 1.5,
              alpha = 2 / 3) + 
    labs(title = "mittlere Intensität pro Jahr",
         subtitle = "deutscher Mittelwert",
         y = "mittl. Intensität [°C]",
         x = "Jahr",
         colour = "") +
    scale_colour_manual(values = c(
      "einzelne Orte" = "#BBBBBB",
      "dt. Mittel" = "black",
      "dt. gleitendes Mittel\n(5 Jahre, zentriert)" = "red")) +
    vorschlag.theme
}

# Frage 3
# mittl. Int. regional
cor.mI.loc <- \(live = FALSE) {
  temp.df <- heat.waves |>
    filter(DateCentered(Beginn, Ende) != 2026) |>
    group_by(Ort.ID) |>
    summarise('m.Intensität' = mean(Intensität.m),
              'Anzahl' = n(),
              'Dauer' = mean(Dauer)) |>
    inner_join(station.gps) |>
    st_as_sf(coords = c('Long', 'Lat'), crs = crs(germany), remove = FALSE)
  
  plot <- ggplot() + 
    geom_sf(data = germany, 
            colour = "#777777",
            fill = "#fff7bc") + 
    geom_sf(data = temp.df,
            aes(col = m.Intensität),
            size = 4.0) + 
    coord_sf() +
    labs(color = "m. Intensität [°C]",
         title = "mittlere Intensität regional",
         subtitle = "nach Wetterstationen",
         x = "Longitude",
         y = "Latitude") +
    scale_color_gradient(low = "#102A44", high = "#55B0F6") +
    vorschlag.theme +
    theme(legend.position = "right")
  
  if (live) {
    plot <- plot + live.theme
  }
  
  measure <- tibble('Methode' = c("Spearman", "Spearman", "Pearson", "Pearson"),
                    'Zusammenhang' = c("Lat - m. Int", "Long - m. Int", "Lat - m. Int", "Long - m. Int"),
                    'Wert' = c(round(cor(temp.df$Lat, temp.df$m.Intensität, method = "spearman"), 3),
                               round(cor(temp.df$Long, temp.df$m.Intensität, method = "spearman"), 3),
                               round(cor(temp.df$Lat, temp.df$m.Intensität), 3),
                               round(cor(temp.df$Long, temp.df$m.Intensität), 3)))
  
  measure.table <- wrap_table(measure |>
                                filter(Methode == "Spearman") |>
                                select(-Methode) |>
                                gt() |>
                                tab_header(title = "Spearman") |>
                                tab_options(heading.padding = px(10))) /
                   wrap_table(measure |>
                                filter(Methode == "Pearson") |>
                                select(-Methode) |>
                                gt() |>
                                tab_header(title = "Pearson") |>
                                tab_options(heading.padding = px(10)))
                              
  plot | measure.table
}


# Frage 4
#Korrelation Dauer mittl. Int.
cor.mI.dur <- \(live = FALSE) {
  n <- nrow(heat.waves)
  
  plot <- ggplot(heat.waves, aes(Dauer, Intensität.m)) + 
    geom_bin_2d(binwidth = c(1, 1/3)) +
    scale_fill_gradient(low = "#FFF0B0", high = "#990000") +
    labs(title = "Assoziation Hitzewellen",
         subtitle = "Dauer und mittlere Intensität",
         fill = paste0("Anzahl (gesamt: ", n, ")"),
         x = "Dauer [Tage]",
         y = "mittle. Intensität [°C]") +
    vorschlag.theme +
    theme(legend.position = "right")
  
  if(live) {
    plot <- plot + live.theme
  }
  
  measure <- tibble('Maß' = c("Pearson", "Spearman", "Goodman-Kruskal-Gamma"),
                    'Wert' = c(round(cor(heat.waves$Dauer, heat.waves$Intensität.m), 3),
                               round(cor(heat.waves$Dauer, heat.waves$Intensität.m, method = "spearman"), 3),
                               round(GKGamma(heat.waves$Dauer, heat.waves$Intensität.m), 3))) |>
    gt() |>
    wrap_table()
  
  plot | measure
}

# Frage 3
# Beispieltabelle kum. Int.
k.int.table <- heat.waves |> 
  filter(Ort.ID == 5705, year(Beginn) == 1986) |> 
  select(Beginn, Ende, Dauer, Intensität.m) |>
  mutate('mittl. Intensität' = round(Intensität.m, 1),
         Intensität.m = NULL)

#Änderung kum. Int. regional

change.c.int <- \() {
  intensity.vergleich <- intensity.c |>
  group_by(Ort.ID) |>
  summarise(
    `1981-1985` = sum(Intensität.k[Jahr %in% 1981:1985]),
    `2021-2025` = sum(Intensität.k[Jahr %in% 2021:2025]),
    .groups = "drop"
  ) |>
  mutate(Prozentänderung = (`2021-2025` / `1981-1985`) * 100 - 100)

wetterstationen.vergleich <- wetterstationen.gps |>
  mutate(Ort.ID = as.character(Ort.ID)) |>
  left_join(
    intensity.vergleich |>
      mutate(Ort.ID = as.character(Ort.ID)) |>
      select(Ort.ID, Prozentänderung),
    by = "Ort.ID"
  )

ggplot() + 
  geom_sf(data = germany, 
          colour = "#777777",
          fill = "#fff7bc") + 
  geom_sf(data = wetterstationen.vergleich,
          aes(colour = Prozentänderung),
          size = 5.0) +
  scale_colour_gradient(low = "#FF991C", high = "#990000",
                        name = "Zunahme (%)"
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
}

# kum. Int.
c.int.avg <- \() {
  mean.df <- intensity.c |>
    filter(Jahr != 2026) |>
    group_by(Jahr) |>
    summarise('Durchschnitt' = mean(Intensität.k)) |>
    mutate('l.Durchschnitt' = LaufendesMittel(Durchschnitt, 5))
  
  intensity.c |>
  ggplot(aes(Jahr)) +
    geom_line(mapping = aes(y = Intensität.k, group = Ort.ID, colour = "einzelne Orte")) + 
    geom_line(data = mean.df,
              mapping = aes(y = Durchschnitt, colour = "dt. Mittel"),
              linewidth = 1.5) +
    geom_line(data = mean.df,
              mapping = aes(y = l.Durchschnitt, colour = "dt. gleitendes Mittel\n(5 Jahre, zentriert)"),
              linewidth = 1.5,
              alpha = 2 / 3) + 
    labs(title = "kumulierte Intensität pro Jahr",
         subtitle = "deutscher Mittelwert",
         y = "kum. Intensität [°C * Tage]",
         x = "Jahr",
         colour = "") +
    scale_colour_manual(values = c(
      "einzelne Orte" = "#BBBBBB",
      "dt. Mittel" = "black",
      "dt. gleitendes Mittel\n(5 Jahre, zentriert)" = "red")) +
    vorschlag.theme
}

# kum. Int. je Jahreszeit
k.Int.p.season <- \() {
  temp.df <- heat.waves |>
    mutate('Saison' = factor(quarter(Beginn, fiscal_start = 12),
                             levels = 1:4,
                             labels = c("Winter", "Frühling", "Sommer", "Herbst")),
           'Saison.Jahr' = DateCentered(Beginn, Ende) + (month(Beginn) == 12)) |>
    filter(Ort.ID != 9999, Saison.Jahr != 2026) |>
    summarise('k.Int' = sum(Dauer * Intensität.m) / 16,
              .by = c(Saison, Saison.Jahr)) |>
    group_by(Saison) |>
    arrange(Saison.Jahr) |>
    mutate('k.Int.Mittel' = LaufendesMittel(k.Int, 5)) |>
    filter(!is.na(k.Int.Mittel))
  temp.df.avg <- temp.df |>
    group_by(Saison.Jahr) |>
    summarise('k.Int' = mean(k.Int),
              'k.Int.Mittel' = mean(k.Int.Mittel)) |>
    mutate('Saison' = as.factor("Mittelwert"))
  temp.df.fin <- rbind(temp.df, temp.df.avg) |>
    arrange(Saison.Jahr) |>
    group_by(Saison) |>
    mutate('k.Int.rel' = k.Int / first(k.Int),
           'k.Int.Mittel.rel' = k.Int.Mittel / first(k.Int.Mittel))
  
  ggplot(temp.df.fin, aes(Saison.Jahr, k.Int.Mittel.rel, colour = Saison)) +
    geom_line(linewidth = 1.5) +
    scale_colour_manual(values = c("#0077B0", "#50D050", "#FFB300", "#A02A30", "black")) +
    labs(title = "kumulierte Intensität pro Jahreszeit",
         subtitle = "dt. gleitendes Mittel (5 Jahre, zentriert)",
         caption = "Mittelwert von 16 Standorten",
         y = "kum. Intensität rel. zu 1983",
         x = "Jahr",
         colour = "Jahreszeit") +
    vorschlag.theme
}
  

# Anhang
#Dauer Hitzewellen anteilig
dur.hw.rel <- heat.waves |>
  filter(DateCentered(Beginn, Ende) != 2026, Ort.ID != 9999) |>
  mutate('Jahr' = DateCentered(Beginn, Ende),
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

#Kor. Dauer m. Int. je Ort
cor.mI.dur.loc <- \() {
  ggplot(heat.waves, aes(Dauer, Intensität.m)) + 
    geom_bin_2d(binwidth = c(1, 1/3)) +
    scale_fill_gradient(low = "#FFF0B0", high = "#990000") +
    labs(title = "Assoziation Hitzewellen",
         subtitle = "Dauer und mittlere Intensität",
         x = "Dauer [Tage]",
         y = "mittle. Intensität [°C]",
         fill = "Anzahl") +
    vorschlag.theme +
    theme(legend.position = "right") +
    facet_wrap(~ Ort.ID)
}
