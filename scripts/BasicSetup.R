library(readr)
library(dplyr)
library(lubridate)
library(geodata)
library(sf)
library(terra)

#Funktion für laufendes Mittel
#gemittelte Spalte: l.m.col; Anzahl gemittelter Zeilen: anzahl (standard: 4)
#je größer 'anzahl', desto glatter die Kurve
#Output: Vektor mit gleicher Länge wie Input
LaufendesMittel <- \(l.m.col, anzahl = 4) {
  l <- length(l.m.col)
  if(anzahl < 1 || as.integer(anzahl) != anzahl) {
    stop(paste("'anzahl'", "muss natürliche Zahl sein"))
  }
  if(anzahl > l) {
    stop(paste0("nicht genug Daten: 'anzahl' = ", anzahl, " > ", l, " = Länge Inputvektor"))
  }
  vec <- rep(NA, times = l)
  if (anzahl %% 2 == 1) {
    for (i in ((anzahl + 1) / 2):(l - (anzahl - 1) / 2)) {
      vec[[i]] <- mean(l.m.col[i+(-(anzahl - 1) / 2):((anzahl - 1) / 2)])
    } 
  } else {
    for (i in (anzahl / 2):(l - anzahl / 2)) {
      vec[[i]] <- mean(l.m.col[i+(-(anzahl - 2) / 2):(anzahl / 2)])
    } 
  }
  vec
}

#Goodman-Kruskal-Gamma Koeffizient
GKGamma <- \(v1, v2) {
  n <- length(v2)
  stopifnot(length(v1) == n)
  res <- c(0, 0)
  for (i in seq_len(length(v1) - 1)) {
    #kon- und diskordante Paare finden
    kd <- ifelse(v1[[i]] < v1[(i + 1):n] & v2[[i]] < v2[(i + 1):n] | v1[[i]] > v1[(i + 1):n] & v2[[i]] > v2[(i + 1):n], 1, 
             ifelse(v1[[i]] > v1[(i + 1):n] & v2[[i]] < v2[(i + 1):n] | v1[[i]] < v1[(i + 1):n] & v2[[i]] > v2[(i + 1):n], -1, 0))
    res <- res + c(sum(kd[kd > 0]), sum(kd[kd < 0]))
  }
  return((res[[1]] + res[[2]]) / sum(abs(res)))
}

DateCentered <- \(Beginn, Ende) {
  year(Beginn + floor(as.integer(days(Ende-Beginn))/172800))
}

#import data
raw.data <- read_csv("data/raw/data_OBS_DEU_PT1H_T2M.csv")

SDO_IDs <- raw.data$SDO_ID |> unique() |> sort()
#bundesdeutsches Mittel
SDO_IDs <- c(SDO_IDs, 9999)

#Namen den SDO_IDs zuordnen (sonst unbenutzt, aber für später erledigt)
names(SDO_IDs) <- c("Berlin-\nTempelhof", "Braunlage", "Bremen", "Essen-Bredeney", 
                    "Freiburg", "Freudenstadt", "Gardelegen",
                    "Garmisch-\nPartenkirchen", "Leipzig Holzhausen", "Lindenberg",
                    "List auf Sylt", "Regensburg", "Rostock-\nWarnemünde", 
                    "Trier-Petisberg", "Würzburg", "Mannheim", "Deutschland-Avg")

#alle Zeitpunkte, für die Daten erhoben werden sollen
times.all <- seq(ymd_hms("1951-01-01 00:00:00"), ymd_hms("2026-01-01 23:00:00"),
                 by = dhours(1))

#Ort als Faktor, NA für fehlende Daten, 'Celsius' statt 'Wert'
improved.data <- left_join(data.frame('Ort.ID' = rep(SDO_IDs, each = length(times.all)),
                                      'Zeit' = rep(times.all, times = length(SDO_IDs))),
                           raw.data |> select(SDO_ID, Zeitstempel, Wert), 
                           by = join_by(Ort.ID == SDO_ID, Zeit == Zeitstempel)) |>
  mutate(Ort.ID = as.factor(Ort.ID)) |>
  rename('Celsius' = Wert) |>
  filter(Ort.ID != 9999)

#Tageshöchstwerte(THW)
missing.max <- 24
day.max <- improved.data |> 
  group_by(Ort.ID, 'Datum' = date(Zeit)) |> 
  summarise('n.fehlend' = sum(is.na(Celsius)),
            'Celsius.max' = ifelse(sum(is.na(Celsius)) >= missing.max, NA, max(Celsius, na.rm = TRUE))) |>
  ungroup()

#Deutsche Mittelwerte
ger.mean <- day.max |>
  group_by(Datum) |>
  summarise('Ort.ID' = as.factor(9999),
            'Celsius.max' = round(mean(Celsius.max, na.rm = TRUE), 1), #Mittelwerte der THW
            'n.fehlend' = sum(is.na(Celsius.max))) #|> #hier Anzahl der fehlenden Stationen
  #select(c("Ort.ID", "Datum", "n.fehlend", "Celsius.max"))
day.max <- bind_rows(day.max, ger.mean)

#Möglichkeit, Schaltjahre zu verbannen
leap.year <- TRUE
if (leap.year) {
  year.length <- 366
  year <- 1972 #(fast) arbiträres Schaltjahr
} else {
  year.length <- 365
  year <- 1973
  day.max <- day.max |> 
    filter(!(day(Datum) == 29 & month(Datum) == 2))
}

#nützlich für genauere Analyse der Stundendaten
joined <- right_join(day.max,
                     improved.data |> mutate('Tag' = date(Zeit)),
                     by = join_by(Ort.ID, Datum == Tag)) |>
  mutate(Tag = NULL)

#Arbeitsspeicher entlasten
rm(raw.data)
rm(improved.data)

#Schwelle aus Referenzzeitraum (RZR) bestimmen (1951-1980)
q <- 0.9 #Quantil

#für RZR Data.Frame erstellen; eine Zeile enthät für Ort und Datum alle 
#Temperaturen der drei Wochen, die für die Quantilberechnung nötig sind
ref.table <- day.max |>
  filter(Datum < ymd("1981-01-01")) |>
  group_by(Ort.ID) |>
  mutate('Ref-10' = lag(Celsius.max, 10),
         'Ref-9' = lag(Celsius.max, 9),
         'Ref-8' = lag(Celsius.max, 8),
         'Ref-7' = lag(Celsius.max, 7),
         'Ref-6' = lag(Celsius.max, 6),
         'Ref-5' = lag(Celsius.max, 5),
         'Ref-4' = lag(Celsius.max, 4),
         'Ref-3' = lag(Celsius.max, 3),
         'Ref-2' = lag(Celsius.max, 2),
         'Ref-1' = lag(Celsius.max, 1),
         'Ref0' = Celsius.max,
         'Ref+1' = lead(Celsius.max, 1),
         'Ref+2' = lead(Celsius.max, 2),
         'Ref+3' = lead(Celsius.max, 3),
         'Ref+4' = lead(Celsius.max, 4),
         'Ref+5' = lead(Celsius.max, 5),
         'Ref+6' = lead(Celsius.max, 6),
         'Ref+7' = lead(Celsius.max, 7),
         'Ref+8' = lead(Celsius.max, 8),
         'Ref+9' = lead(Celsius.max, 9),
         'Ref+10' = lead(Celsius.max, 10),
         Celsius.max = NULL,
         n.fehlend = NULL) |>
  ungroup()

q <- 0.9 #Quantil

#Kalendertage für Schwellen für jeden Ort
threshold <- tibble('Ort.ID' = as.factor(rep(SDO_IDs, each = year.length)), 
                    'Datum' = rep(seq(from = ymd(paste0(year, "-01-01")), 
                                       to = ymd(paste0(year, "-12-31")),
                                       by = 1),
                                  times = length(SDO_IDs)),
                    'Quantil' = NA,
                    'n.fehlend' = NA) |>
  mutate('Monat' = month(Datum),
         'Tag' = day(Datum))

#Mittelwerte der Höchsttemp. im RZR (Fenster von 3 Tagen)
ref.mean <- tibble('Ort.ID' = as.factor(rep(SDO_IDs, each = year.length)), 
                   'Datum' = rep(seq(from = ymd(paste0(year, "-01-01")), 
                                     to = ymd(paste0(year, "-12-31")),
                                     by = 1),
                                 times = length(SDO_IDs)),
                   'Durchschnitt' = NA) |>
  mutate('Monat' = month(Datum),
         'Tag' = day(Datum))


for (j in seq_along(SDO_IDs)) { #pro Ort
  temp.df <- ref.table |>
    filter(Ort.ID == SDO_IDs[[j]]) #Einteilen in kleinere Data.Frames (spart Zeit)
  for (i in seq_len(year.length)) { #pro Tag
    temp.vec <- temp.df |>
      filter(day(Datum) == day(threshold$Datum[[i]]),
             month(Datum) == month(threshold$Datum[[i]])) |> #suche Tag i
      select(-c(Ort.ID, Datum)) |> #nur Temperaturen übrig
      unlist() #als Vektor statt Data.Frame
    threshold$Quantil[[i + year.length * (j - 1)]] <- quantile(temp.vec, 
                                                       probs = q, 
                                                       na.rm = TRUE) #Quantil berechnen
    threshold$n.fehlend[[i + year.length * (j - 1)]] <- sum(is.na(temp.vec)) #Anzahl fehlend von 630 (168 im Schaltjahr)
    
    temp.vec <- temp.df |>
      filter(day(Datum) == day(threshold$Datum[[i]]),
             month(Datum) == month(threshold$Datum[[i]])) |> #suche Tag i
      select(c(`Ref-1`, Ref0, `Ref+1`)) |> #Fenster für stabileren Mittelwert
      unlist() #als Vektor statt Data.Frame
    ref.mean$Durchschnitt[[i + year.length * (j - 1)]] <- mean(temp.vec,
                                                               na.rm = TRUE) #Mittelwert berechnen
  }
  rm(temp.vec, temp.df) #Hilfsobjekte löschen
  print(names(SDO_IDs)[[j]]) #Rechenzeit abschätzen
}
rm(ref.table)
#umständlich aber kürzere Rechenzeit

#Ist THW > q-Quantil
day.max.final <- left_join(day.max |> 
                       mutate('Monat' = month(Datum),
                              'Tag' = day(Datum)),
                     threshold |> 
                       select(-c(n.fehlend, Datum)),
                     by = join_by(Ort.ID, Tag, Monat),
                     keep = FALSE) |> #join day.max und threshold,
  select(-c(Tag, Monat)) |>
  mutate('Extrem' = Celsius.max > Quantil) |> #um das zu testen
  ungroup()

#Hitzewellen
day.max.analysis <- day.max.final |>
  filter(Datum >= ymd("1981-01-01")) |> #im Analysezeitraum
  group_by(Ort.ID) |> 
  mutate('Ext-2' = lag(Extrem, 2),
         'Ext-1' = lag(Extrem, 1),
         'Ext+1' = lead(Extrem, 1),
         'Ext+2' = lead(Extrem, 2)) |> 
  mutate('Hitzewelle' = Extrem & ( #damit Hitzewelle, muss an diesem Tag Extremtag sein und
                        (`Ext-2` & `Ext-1`) | #(entweder an den zwei vorherigen
                        (`Ext-1` & `Ext+1`) | #oder am Tag davor und danach
                        (`Ext+1` & `Ext+2`))) |> #oder an den zwei nachfolgenden) 
  mutate('Beginn.Hw' = Hitzewelle & (!`Ext-1` | is.na(`Ext-1`)), #an diesem Tag Hitzewelle, am vorherigen nicht
         'Ext-2' = NULL,
         'Ext-1' = NULL,
         'Ext+1' = NULL,
         'Ext+2' = NULL) #aufräumen

#Hitzewllen, mittl. Intensität (siehe Projektbeschr.) in °C
heat.waves <- day.max.analysis |> 
  filter(Hitzewelle) |> #Tage innerhalb Hitzewelle
  mutate('hw_id' = cumsum(Beginn.Hw),
         'Monat' = month(Datum),
         'Tag' = day(Datum)) |>
  left_join(ref.mean |> 
              select(Ort.ID, Monat, Tag, Durchschnitt),
            by = join_by(Ort.ID, Monat, Tag)) |> #Mittelwerte von RZR zuordnen
  group_by(Ort.ID, hw_id) |> #für jede Hitzewelle
  summarise('Beginn' = min(Datum),
            'Ende' = max(Datum),
            'Dauer' = n(),
            'Intensität.m' = mean(Celsius.max - Durchschnitt, na.rm = TRUE)) |> 
  ungroup() #Gruppierung aufheben

#kum. Intensität in °C*Tage
intensity.c <- heat.waves |>
  #Mitte der Hitzewelle für Jahreszuordnung
  group_by(Ort.ID, 'Jahr' = DateCentered(Beginn, Ende)) |> 
  summarise('Intensität.k' = sum(Dauer * Intensität.m))

#kum. Intensität über den gesamten Auswertungszeitraum 
intensity.c.gesamt <- heat.waves |>
  group_by(Ort.ID) |>
  summarise('Intensität.k.gesamt' = sum(Dauer*Intensität.m))

#lädt borders von Deutschland aus dem geodata-package
germany <- gadm(country = "Germany", level = 1, path = ".")
#ändert Obiges ins sf-format
germany <- st_as_sf(germany)
#GPS-Daten aus https://www.dwd.de/DE/leistungen/klimadatendeutschland/statliste/statlex_html.html?view=nasPublication
station.gps <- data.frame("Ort.ID" = factor(SDO_IDs[-17]), "Lat" = c(52.4676, 51.7234, 53.0451, 51.4041, 48.0232, 48.4538, 52.5129, 47.483, 51.3151, 52.209, 55.011,
                                                                     49.0425, 54.1803, 49.7479, 49.7704, 49.5063),
                                  "Long" = c(13.402, 10.6021, 8.7981, 6.9677, 7.8343, 8.409, 11.3942, 11.0621, 12.4462,
                                             14.118, 8.4125, 12.1019, 12.0808, 6.6583, 9.9576, 8.5584))

wetterstationen.gps <- left_join(station.gps, intensity.c.gesamt, by = join_by(Ort.ID))


wetterstationen.gps <- st_as_sf(wetterstationen.gps, coords=c('Long', 'Lat'), crs = crs(germany))
