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
      color = "#70A9C5",
      fill = NA,
      linewidth = 3
    ),
    legend.position = "top",
    legend.justification = "right",
    legend.key.width = grid::unit(15, "pt"),
    geom.col = element_geom(fill = "steelblue")
  )

#Einführung




#Frage 1:
xtrm.p.yr <- day.max.analysis |> 
  filter(Ort.ID != 9999, year(Datum) != 2026) |>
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
            mapping = aes(Jahr, Extremtage, colour = "RZR"), 
            linewidth = 1.5) +
  scale_color_manual(values = c("RZR" = "red")) +
  vorschlag.theme

hw.p.yr <- heat.waves |>
  filter(Ort.ID != 9999, year(Beginn) != 2026) |>
  group_by('Jahr' = year(Beginn), Ort.ID) |>
  summarise('Hitzewellen' = n()) |>
  ungroup(Ort.ID) |>
  summarise(Hitzewellen = mean(Hitzewellen)) |>
  ggplot(aes(Jahr, Hitzewellen)) + 
  geom_col() +
  labs(
    title = "Hitzewellen pro Jahr",
    subtitle = "deutscher Durchschnitt",
    caption = "Schnitt aus 16 deutschen Standorten"
  ) +
  vorschlag.theme




#Frage 2
dur.hw.abs <- heat.waves |>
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

dur.hw.avg <- \() {
  
}

m.int <- \() {
  temp.df <- heat.waves |>
    filter(year(Beginn) != 2026, Ort.ID != 9999) |>
    group_by('Jahr' = year(Beginn), Ort.ID) |>
    summarise('int.avg' = mean(Intensität.m, na.rm = TRUE)) |>
    ungroup() |>
    mutate(int.avg = ifelse(int.avg == 0, NA, int.avg))
  mean.df <- temp.df |>
    group_by(Jahr) |>
    summarise('Durchschnitt' = mean(int.avg)) |>
    mutate('l.Durchschnitt' = LaufendesMittel(Durchschnitt, 5))
  
  ggplot(temp.df, aes(Jahr)) +
    geom_line(data = temp.df,
              mapping = aes(y = int.avg, group = Ort.ID, colour = "einzelne Orte")) + 
    geom_line(data = mean.df,
              mapping = aes(y = Durchschnitt, colour = "dt. Mittel"),
              linewidth = 1.5) +
    geom_line(data = mean.df,
              mapping = aes(y = l.Durchschnitt, colour = "dt. gleitendes Mittel\n(5 Jahre, rückwärts)"),
              linewidth = 1.5,
              alpha = 2 / 3) + 
    labs(title = "mittlere Intensität pro Jahr",
         subtitle = "deutscher Mittelwert",
         caption = "Mittelwert aus THW von 16 Standorten",
         y = "mittl. Intensität [°C]",
         x = "Jahr",
         colour = "") +
    scale_colour_manual(values = c(
      "einzelne Orte" = "#BBBBBB",
      "dt. Mittel" = "black",
      "dt. gleitendes Mittel\n(5 Jahre, rückwärts)" = "red")) +
    vorschlag.theme
}

k.int <- \() {
  mean.df <- intensity.c |>
    filter(Ort.ID != 9999, Jahr != 2026) |>
    group_by(Jahr) |>
    summarise('Durchschnitt' = mean(Intensität.k)) |>
    mutate('l.Durchschnitt' = LaufendesMittel(Durchschnitt, 5))
  
  intensity.c |>
    filter(Ort.ID != 9999) |>
  ggplot(aes(Jahr)) +
    geom_line(mapping = aes(y = Intensität.k, group = Ort.ID, colour = "einzelne Orte")) + 
    geom_line(data = mean.df,
              mapping = aes(y = Durchschnitt, colour = "dt. Mittel"),
              linewidth = 1.5) +
    geom_line(data = mean.df,
              mapping = aes(y = l.Durchschnitt, colour = "dt. gleitendes Mittel\n(5 Jahre, rückwärts)"),
              linewidth = 1.5,
              alpha = 2 / 3) + 
    labs(title = "kumulierte Intensität pro Jahr",
         subtitle = "deutscher Mittelwert",
         caption = "Mittelwert von 16 Standorten",
         y = "kum. Intensität [°C * Tage]",
         x = "Jahr",
         colour = "") +
    scale_colour_manual(values = c(
      "einzelne Orte" = "#BBBBBB",
      "dt. Mittel" = "black",
      "dt. gleitendes Mittel\n(5 Jahre, rückwärts)" = "red")) +
    vorschlag.theme
}

#Frage 3



#Frage 4
cor.mI.dur <- \() {
  temp.df <- heat.waves |>
    filter(Ort.ID != 9999)
  n <- nrow(temp.df)
  
  ggplot(temp.df, aes(Dauer, Intensität.m)) + 
    geom_bin_2d(binwidth = c(1, 1/3)) +
    scale_fill_gradient(low = "#E0E1FF", high = "#111166") +
    geom_smooth(method = "lm", 
                se = FALSE, 
                color = "red") +
    labs(title = "Assoziation Hitzewellen",
         subtitle = "Dauer und mittlere Intensität",
         fill = paste0("Anzahl (gesamt: ", n, ")"),
         caption = paste0("Pearson: ", round(cor(temp.df$Dauer, temp.df$Intensität.m), 4),
                          "\nGoodman Kruskal Gamma: ", round(GKGamma(temp.df$Dauer, temp.df$Intensität.m), 4),
                          "\nSpearman: ", round(cor(temp.df$Dauer, temp.df$Intensität.m, method = "spearman"), 4)),
         x = "Dauer [Tage]",
         y = "mittle. Intensität [°C]") +
    vorschlag.theme
}
