#
# Opgave 5.4 – En graf med mangler
#
# Her er en graf over vindobservationer fra to stationer - Århus og Anholt - fra stormen i november ´22.
# Hvilken retning kom vinden fra? Hvordan ville I illustrere retningen på grafen?

# === Lav først samme dataframe som underviser, der viser vindhastighed over tid i nov. 2022, for hhv. Århus og Anholt ===

# Trin 0 - Pakker og opsætning.
# Trin 0.1 - Pakker:
library(httr)
library(jsonlite)
library(dplyr)
library(tidyr)
library(lubridate)
library(ggplot2)

# Trin 0.2 - Indsæt API-nøgle:
API_KEY <- "3f017527-0e43-4807-b01c-793a2f95705d"

# Trin 0.3 - metObs observation-endpoint:
OBS_URL <- "https://dmigw.govcloud.dk/v2/metObs/collections/observation/items"

# Trin 0.4 - Find og indsæt stationsid for Århus og Anholt i hver sit objekt:
st_aarhus <- "06070"
st_anholt <- "06079"

# === Hent vindhastighed for Aarhus (nov. 2022) ===

# Trin 1 - Lav en liste med de parametre vi vil bruge til at arbejde med:
param_aarhus <- list(
  parameterId = "wind_speed",                                 
  stationId   = st_aarhus,
  datetime    = "2022-11-14T00:00:00Z/2022-11-21T23:59:59Z",
  limit       = 10000)

# parameterId vælger variabler.
# stationId vælger stedet.
# datetime begrænser perioden.
# limit hæver standardgrænsen (ellers får vi kun ~10 rækker).

# Trin 2 - Hent data fra API'et:
data_aarhus <- GET(
  url   = OBS_URL,
  query = param_aarhus,
  add_headers(`X-Gravitee-Api-Key` = API_KEY))

# Trin 3 - Tag svaret fra API’et, og udtræk indholdet som tekst og gem det i et objekt:
txt_aarhus <- content(data_aarhus, as = "text")

# Trin 4 - Oversæt dataen til normal tekst og indsæt i et datafram:
aarhus_df <- fromJSON(txt_aarhus, flatten = TRUE)$features %>%
    transmute(
    tid        = ymd_hms(sub("Z$", "", properties.observed), tz = "UTC"),
    wind_speed = as.numeric(properties.value),
    station    = "Aarhus")

# === Hent vindhastighed for Anholt (nov. 2022) ===
# Trin 5 - Lav en liste med de parametre vi vil bruge til at arbejde med:
param_anholt <- list(
  parameterId = "wind_speed",                                 
  stationId   = st_anholt,
  datetime    = "2022-11-14T00:00:00Z/2022-11-21T23:59:59Z",
  limit       = 10000)

# Trin 6 - Hent data fra API'et:
data_anholt <- GET(
  url   = OBS_URL,
  query = param_anholt,
  add_headers(`X-Gravitee-Api-Key` = API_KEY))

# Trin 7 - Tag svaret fra API’et, og udtræk indholdet som tekst og gem det i et objekt”
txt_anholt <- content(data_anholt, as = "text")

# Trin 8 - Oversæt dataen til normal tekst og indsæt i et datafram:
anholt_df <- fromJSON(txt_anholt, flatten = TRUE)$features %>%
    transmute(
    tid        = ymd_hms(sub("Z$", "", properties.observed), tz = "UTC"),
    wind_speed = as.numeric(properties.value),
    station    = "Anholt")

# === Slå de to datasæt sammen ===

# Trin 9 - Slå de to dataframes sammen og lav gennemsnit pr. time.
# Trin 9.1 - Slå de to datasæt sammen
vind_data <- bind_rows(aarhus_df, anholt_df)

# Trin 9.2 - I ovenstående datasæt, afrund nedaf til nærmeste hele time og beregn gennemsnittet af vindhastigheden pr. time for hver station:
vind_data <-  vind_data %>%
  mutate(tid = floor_date(tid, "hour")) %>%
  group_by(station, tid) %>%
  summarise(mean_speed = mean(wind_speed), .groups = "drop") %>%
  mutate(mean_speed = round(mean_speed, 2)) 

# Trin 10 - Lav en graf over den gennemsnitlige vindhastighed over tid:
ggplot(vind_data, aes(x = tid, y = mean_speed, color = station)) +
  geom_line() +
  scale_color_manual(values = c("Aarhus" = "red", "Anholt" = "blue")) +
  labs(
    title = "Vindhastighed under stormen i november 2022",
    x = "Tid",
    y = "Gns. vindhastighed",
    color = "station",
    caption = "Kilde: DMI metObsAPI") +
  theme(
    legend.position = "right",
    plot.caption = element_text(hjust = 0))

# === Illustrér vindretningen i eksisterende graf ===

# Trin 11 - Hent vindretningen fra DMI (samme metode som før) for begge byer:
# - Århus -
# Parameterlist:
param_dir_aarhus <- list(
  parameterId = "wind_dir",
  stationId   = st_aarhus,
  datetime    = "2022-11-14T00:00:00Z/2022-11-21T23:59:59Z",
  limit       = 10000)

# Hent data fra API'et:
data_dir_aarhus <- GET(OBS_URL, query = param_dir_aarhus,
                      add_headers(`X-Gravitee-Api-Key` = API_KEY))

# Udtræk indholdet som tekst i et objekt:
txt_dir_aarhus <- content(data_dir_aarhus, as = "text")

# Oversæt til normal tekst og indsæt i et dataframe:
aarhus_dir_df <- fromJSON(txt_dir_aarhus, flatten = TRUE)$features %>%
  transmute(
    tid        = ymd_hms(sub("Z$", "", properties.observed), tz = "UTC"),
    wind_dir = as.numeric(properties.value),
    station    = "Aarhus")

# - Anholt -
# Parameterlist:
param_dir_anholt <- list(
  parameterId = "wind_dir",
  stationId   = st_anholt,
  datetime    = "2022-11-14T00:00:00Z/2022-11-21T23:59:59Z",
  limit       = 10000)

# Hent data fra API'et:
data_dir_anholt <- GET(OBS_URL, query = param_dir_anholt,
                       add_headers(`X-Gravitee-Api-Key` = API_KEY))

# Udtræk indholdet som tekst i et objekt:
txt_dir_anholt <- content(data_dir_anholt, as = "text")

# Oversæt til normal tekst og indsæt i et dataframe:
anholt_dir_df <- fromJSON(txt_dir_anholt, flatten = TRUE)$features %>%
  transmute(
    tid        = ymd_hms(sub("Z$", "", properties.observed), tz = "UTC"),
    wind_dir = as.numeric(properties.value),
    station    = "Anholt")

# Trin 12 - Slå de to dataframes sammen
vind_dir_data <- bind_rows(aarhus_dir_df, anholt_dir_df)

# Trin 13 - Beregn først en samlet cirkulært gennemsnit for hele perioden for hver station, så vi ved hvor vinden i gns kom fra:
vind_dir_total <- vind_dir_data %>%
  group_by(station) %>%
  summarise(
    mean_dir_total = as.numeric(mean.circular(circular(wind_dir, units = "degrees"))),
    .groups = "drop") %>%
  mutate(mean_dir_total = (mean_dir_total + 360) %% 360) %>%
  mutate(mean_dir_total = round(mean_dir_total, 0))  

# RESULTAT AF RETNINGEN AF VINDEN:
# Århus =  81 grader (lidt nord for øst)
# Anholt = 96 grader (lidt syd for øst)

# Trin 14 - Afrund nedaf til nærmeste hele time og lav et cirkulært gennemsnit af vindretningen:

# Det skal være cirkulært, da man ikke bare kan regne gns af en retning der måles i grader.
# Den skifter nemlig fra 360 til 0 grader, og disse to grader er i virkeligheden lig ved siden af hinanden,
# så hvis man prøver at beregne gns på grader der ligger lige på grænsen og rykker sig frem og tilbage på begge
# sider af 0 grader, så får man et helt forkert gns, som derved giver en forkert grad/retning.

# Først hentes pakken "circular", som indeholder en funktion der kan omregne graderne til et cirkulært gns:
library(circular)
# Så laves datasættet med den timevise gns. cirkulære vindretning for hver by:
vind_dir_data <- vind_dir_data %>%
  mutate(tid = floor_date(tid, "hour")) %>%
  group_by(station, tid) %>%
  summarise(
    mean_dir = as.numeric(mean.circular(circular(wind_dir, units = "degrees"))),
    .groups = "drop") %>%                         # Skal være numerisk for at lave graf, ellers laver funktionen det til cirkulært tal.
  mutate(mean_dir = (mean_dir + 360) %% 360) %>%  # Sørg for 0–360° i stedet for evt. negative værdier
  mutate(mean_dir = round(mean_dir, 0))           # runder til hele grader

# Trin 15 - Indsæt vindretningen i den eksisterende graf.
# Trin 15.1 - Læg mean_dir ind i det timevise gennemsnit af hastigheden:
vind_plot <- vind_data %>%
  left_join(vind_dir_data, by = c("station", "tid"))

# Trin 15.2 - Plot vindretning og vindhastighed i en graf, hvor hver by har hver deres graf:
ggplot(vind_plot, aes(x = tid, y = mean_speed, colour = mean_dir)) +
  geom_line(linewidth = 0.8) +
  scale_colour_gradientn(
    colours = c("blue", "green", "orange", "red"),
    limits = c(0, 360),
    breaks = c(0, 90, 180, 270),
    labels = c("Nord", "Øst", "Syd", "Vest"),
    name = "Vindretning") +
  labs(
    title = "Udviklingen i vindhastighed og vindretning under stormen i november 2022",
    x = "Tid",
    y = "Vindhastighed (m/s)",
    caption = "Kilde: DMI metObsAPI") +
  theme_gray(base_size = 11) +
  facet_wrap(~station, ncol = 1) +
  theme(
    legend.position = "right",
    plot.caption = element_text(hjust = 0))

#
#
#
# Lav samme graf (gerne meget bedre) for stormen, der i oktober 2023 hærgede Danmark.
#
#
#
# Her gør vi præcis det samme som før, vi ændrer bare tiden til at være fra 16. oktober 2023-22. oktober 2023.

# Trin 0.1 - Indsæt API-nøgle:
API_KEY <- "3f017527-0e43-4807-b01c-793a2f95705d"

# Trin 0.2 - metObs observation-endpoint:
OBS_URL <- "https://dmigw.govcloud.dk/v2/metObs/collections/observation/items"

# Trin 0.3 - Find og indsæt stationsid for Århus og Anholt i hver sit objekt:
st_aarhus <- "06070"
st_anholt <- "06079"

# === Hent vindhastighed for Aarhus (okt. 2023) ===

# Trin 1 - Lav en liste med de parametre vi vil bruge til at arbejde med:
param_aarhus <- list(
  parameterId = "wind_speed",                                 
  stationId   = st_aarhus,
  datetime    = "2023-10-16T00:00:00Z/2023-10-22T23:59:59Z",
  limit       = 10000)

# Trin 2 - Hent data fra API'et:
data_aarhus <- GET(
  url   = OBS_URL,
  query = param_aarhus,
  add_headers(`X-Gravitee-Api-Key` = API_KEY))

# Trin 3 - Tag svaret fra API’et, og udtræk indholdet som tekst og gem det i et objekt:
txt_aarhus <- content(data_aarhus, as = "text")

# Trin 4 - Oversæt dataen til normal tekst og indsæt i et datafram:
aarhus_df <- fromJSON(txt_aarhus, flatten = TRUE)$features %>%
  transmute(
    tid        = ymd_hms(sub("Z$", "", properties.observed), tz = "UTC"),
    wind_speed = as.numeric(properties.value),
    station    = "Aarhus")

# === Hent vindhastighed for Anholt (okt. 2023) ===
# Trin 5 - Lav en liste med de parametre vi vil bruge til at arbejde med:
param_anholt <- list(
  parameterId = "wind_speed",                                 
  stationId   = st_anholt,
  datetime    = "2023-10-16T00:00:00Z/2023-10-22T23:59:59Z",
  limit       = 10000)

# Trin 6 - Hent data fra API'et:
data_anholt <- GET(
  url   = OBS_URL,
  query = param_anholt,
  add_headers(`X-Gravitee-Api-Key` = API_KEY))

# Trin 7 - Tag svaret fra API’et, og udtræk indholdet som tekst og gem det i et objekt”
txt_anholt <- content(data_anholt, as = "text")

# Trin 8 - Oversæt dataen til normal tekst og indsæt i et datafram:
anholt_df <- fromJSON(txt_anholt, flatten = TRUE)$features %>%
  transmute(
    tid        = ymd_hms(sub("Z$", "", properties.observed), tz = "UTC"),
    wind_speed = as.numeric(properties.value),
    station    = "Anholt")

# === Slå de to datasæt sammen ===

# Trin 9 - Slå de to dataframes sammen og lav gennemsnit pr. time.
# Trin 9.1 - Slå de to datasæt sammen
vind_data <- bind_rows(aarhus_df, anholt_df)

# Trin 9.2 - I ovenstående datasæt, afrund nedaf til nærmeste hele time og beregn gennemsnittet af vindhastigheden pr. time for hver station:
vind_data <-  vind_data %>%
  mutate(tid = floor_date(tid, "hour")) %>%
  group_by(station, tid) %>%
  summarise(mean_speed = mean(wind_speed), .groups = "drop") %>%
  mutate(mean_speed = round(mean_speed, 2))

# === Hent vindretningen ned for begge byer ===

# Trin 11 - Hent vindretningen fra DMI (samme metode som før) for begge byer:
# - Århus -
# Parameterlist:
param_dir_aarhus <- list(
  parameterId = "wind_dir",
  stationId   = st_aarhus,
  datetime    = "2023-10-16T00:00:00Z/2023-10-22T23:59:59Z",
  limit       = 10000)

# Hent data fra API'et:
data_dir_aarhus <- GET(OBS_URL, query = param_dir_aarhus,
                       add_headers(`X-Gravitee-Api-Key` = API_KEY))

# Udtræk indholdet som tekst i et objekt:
txt_dir_aarhus <- content(data_dir_aarhus, as = "text")

# Oversæt til normal tekst og indsæt i et dataframe:
aarhus_dir_df <- fromJSON(txt_dir_aarhus, flatten = TRUE)$features %>%
  transmute(
    tid        = ymd_hms(sub("Z$", "", properties.observed), tz = "UTC"),
    wind_dir = as.numeric(properties.value),
    station    = "Aarhus")

# - Anholt -
# Parameterlist:
param_dir_anholt <- list(
  parameterId = "wind_dir",
  stationId   = st_anholt,
  datetime    = "2023-10-16T00:00:00Z/2023-10-22T23:59:59Z",
  limit       = 10000)

# Hent data fra API'et:
data_dir_anholt <- GET(OBS_URL, query = param_dir_anholt,
                       add_headers(`X-Gravitee-Api-Key` = API_KEY))

# Udtræk indholdet som tekst i et objekt:
txt_dir_anholt <- content(data_dir_anholt, as = "text")

# Oversæt til normal tekst og indsæt i et dataframe:
anholt_dir_df <- fromJSON(txt_dir_anholt, flatten = TRUE)$features %>%
  transmute(
    tid        = ymd_hms(sub("Z$", "", properties.observed), tz = "UTC"),
    wind_dir = as.numeric(properties.value),
    station    = "Anholt")

# Trin 12 - Slå de to dataframes sammen
vind_dir_data <- bind_rows(aarhus_dir_df, anholt_dir_df)

# Trin 13 - Beregn først en samlet cirkulært gennemsnit for hele perioden for hver station, så vi ved hvor vinden i gns kom fra:
vind_dir_total <- vind_dir_data %>%
  group_by(station) %>%
  summarise(
    mean_dir_total = as.numeric(mean.circular(circular(wind_dir, units = "degrees"))),
    .groups = "drop") %>%
  mutate(mean_dir_total = (mean_dir_total + 360) %% 360) %>%
  mutate(mean_dir_total = round(mean_dir_total, 0))  

# RESULTAT AF RETNINGEN AF VINDEN:
# Århus =  99 grader (lidt syd for øst)
# Anholt = 80 grader (lidt nord for øst)

# Trin 14 - Afrund nedaf til nærmeste hele time og lav et cirkulært gennemsnit af vindretningen:
library(circular)

vind_dir_data <- vind_dir_data %>%
  mutate(tid = floor_date(tid, "hour")) %>%
  group_by(station, tid) %>%
  summarise(
    mean_dir = as.numeric(mean.circular(circular(wind_dir, units = "degrees"))),
    .groups = "drop") %>%                         # Skal være numerisk for at lave graf, ellers laver funktionen det til cirkulært tal.
  mutate(mean_dir = (mean_dir + 360) %% 360) %>%  # Sørg for 0–360° i stedet for evt. negative værdier
  mutate(mean_dir = round(mean_dir, 0))           # runder til hele grader

# Trin 15 - Indsæt vindretningen i den eksisterende graf.
# Trin 15.1 - Læg mean_dir ind i det timevise gennemsnit af hastigheden:
vind_plot <- vind_data %>%
  left_join(vind_dir_data, by = c("station", "tid"))

# Trin 15.2 - Plot vindretning og vindhastighed i en graf, hvor hver by har hver deres graf:
ggplot(vind_plot, aes(x = tid, y = mean_speed, colour = mean_dir)) +
  geom_line(linewidth = 0.8) +
  scale_colour_gradientn(
    colours = c("blue", "green", "orange", "red"),
    limits = c(0, 360),
    breaks = c(0, 90, 180, 270),
    labels = c("Nord", "Øst", "Syd", "Vest"),
    name = "Vindretning") +
  labs(
    title = "Udviklingen i vindhastighed og vindretning under stormen i oktober 2023",
    x = "Tid",
    y = "Vindhastighed (m/s)",
    caption = "Kilde: DMI metObsAPI") +
  facet_wrap(~station, ncol = 1) +
  theme(
    legend.position = "right",
    plot.caption = element_text(hjust = 0))


