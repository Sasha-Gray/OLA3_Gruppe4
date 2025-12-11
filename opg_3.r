#
# Opgave 3 – Julehandel i 2025
#
#
# Opgave 3.1 – Forudsigelse
#
# Lav en Machine Learning model, der med afsæt i DST’s forbrugertillidsindikator,
# kan forudsige om julehandlen i 2025 er større end i 2024.

library(tidyverse)
library(ggplot2)

#
# Trin 1 - Hent filerne
#
# Trin 1.1 - Hent filen om forbrugerforventninger (1998 - 2025) og navngiv kolonner noget andet.
forvent <- read.csv2("forventninger1998_2025.csv")

colnames(forvent) <- c("Måned", "Forbrugertillidsindikator",
                       "Fam_oekonomi_ift_1aar_siden",
                       "Fam_oekonomi_om_1aar_ift_nu",
                       "DK_oekonomi_ift_1aar_siden",
                       "DK_oekonomi_om_1aar_ift_nu",
                       "Ansk_stoerre_forbrugsgoder_nu",
                       "Priser_idag_ift_1aar_siden",
                       "Priser_om_1aar_ift_nu",
                       "Arbejsloeshed_om_1aar_ift_nu",
                       "Ansk_stoerre_forbrugsgoder_inden_for_12maaneder",
                       "Opsparingsbehov_nuvaerende_oeko",
                       "Mulighed_for_opsparing_kommende_12maaneder",
                       "Fam_opsparing_koeber_mere_end_tjener")

# Trin 1.2 - Hent filen om privatforbrug (ikke sæsonkorrigeret) og navngiv kolonnerne:
pforbrug <- read.csv2("privatforbrug1997_2025.csv")

colnames(pforbrug) <- c("Kvartal", "Husholdningernes_forbrugsudgifter")

# Trin 1.3 - Laver en vektor med navnene på kvartalerne fra privat forbrug, så de lettere kan bruges senere:
kvartal_navne <- pforbrug$Kvartal[-c(1:12)]

# Trin 2 - Lav privatforbrug om til årlig procent vækst og indsæt i en ny kolonne i eksisterende datasæt:
pforbrug$aarlig_pct_vækst <- c(rep(NA, 4),
                               (exp(diff(log(as.numeric(pforbrug$Husholdningernes_forbrugsudgifter)),
                                         lag = 4)) - 1) * 100)

# Trin 3 - Lav et nyt dataframe, der kun indeholder K1 2000-K2 2025i pforbrug:
pforbrug <- data.frame(pforbrug[13:114, c(1, 3)])

# Trin 4 - Lav en dataframe der kun indeholder DST's forbrugertillidsindikator:
dst_fti <- forvent[25:333, 2, drop = FALSE]

# Trin 4.1 -Lav månederne om til kvartaler med kvartal-funktionen vi lavede i opgave 1.1:
til_kvartaler <- function(x) {
  ts_m <- ts(as.numeric(x), start = c(2000, 1), frequency = 12)
  ts_k <- aggregate(ts_m, nfrequency = 4, FUN = mean)}

dst_fti <- as.data.frame(lapply(dst_fti, til_kvartaler))

# Trin 4.2 - Lav det til kun 2 decimaler
dst_fti <- round(dst_fti, 2)

# Trin 4.3 - Indsæt kvartalnavne.
# Fordi at objektet med kvartalnavne kun går til 2025 K2 og vi skal bruge til K3
# så laver vi et nyt objekt med kvartalnavne, hvor der er tilføjet det sidste kvartalnavn:
kvartaler_udvidet <- c(kvartal_navne, "2025K3")

dst_fti <- cbind(Kvartal = kvartaler_udvidet, dst_fti)

# Trin 5 - Merge de to datasæt, pforbrug og dst_fti:
fti_forbrug <- full_join(dst_fti, pforbrug, by = "Kvartal")

# Trin 6 - Lav en dummy variabel der fortæller om den årlige udvikling er steget eller faldet hvert år:
fti_forbrug$dummy <- ifelse(fti_forbrug$aarlig_pct_vækst > 0, 1, 0)

# Trin 7 - Opsæt og estimer en logistisk regression, hvor dummyvariablen forklares af DST’s forbrugertillid
log_DST <- glm(dummy ~ Forbrugertillidsindikator,
               data = fti_forbrug,
               family = binomial,
               na.action = na.exclude)    # Fjerne alle NA'er fra beregningen

# Trin 8 -  Estimer K4 2025 ud fra historisk mønster (okt–nov–dec)
# Trin 8.1 - Lav et dataframe der kun indeholder månederne og DST forbrugertillid:
fti_m <- data.frame(
  Måned = forvent$Måned[25:324],
  FTI   = forvent$Forbrugertillidsindikator[25:324])

# Trin 8.2 - Indsæt kolonne med månederne alene:
fti_m$Måned_nr <- as.numeric(substr(fti_m$Måned, 6, 7))

# Trin 8.3 - Beregn gennemsnit for okt, nov, dec (kun t.o.m. 2024):
okt_gns <- mean(fti_m$FTI[fti_m$Måned_nr == 10], na.rm = TRUE)
nov_gns <- mean(fti_m$FTI[fti_m$Måned_nr == 11], na.rm = TRUE)
dec_gns <- mean(fti_m$FTI[fti_m$Måned_nr == 12], na.rm = TRUE)

# Trin 8.4 - Beregn hvordan november og december historisk pleher at ligge i forhold til oktober:
nov_fors <- nov_gns / okt_gns
dec_fors <- dec_gns / okt_gns

# Trin 8.5 - Udtræk oktober fra 2025:
fti_okt25 <- tail(forvent$Forbrugertillidsindikator, 1)

# Trin 8.6 - Estimer november og december 2025 ud fra oktober 2025 i forbrugertillid (se på hvor meget de to måneder normalt er over eller under oktober måned)
fti_nov25_est <- fti_okt25 * nov_fors
fti_dec25_est <- fti_okt25 * dec_fors

# Trin 8.7 - Estimeret gennemsnit af forbrugertilliden for K4 2025
fti_K4 <- mean(c(fti_okt25, fti_nov25_est, fti_dec25_est), na.rm = TRUE)

# Trin 9 - Forudsig 4. kvartal 2025 (julehandlen)'s privarforbrug.
pred_K4_2025 <- predict(log_DST,
                        newdata = data.frame(
                          Forbrugertillidsindikator = fti_K4),
                        type = "response")

# RESULTAT af om modellen forudsiger vækst eller fald i 4. kvartal 2025 = 0.1407195
# - Der er altså kun ca. 14% chance for, at julehandlen bliver større end i 2024.
# Dvs. modllen forudsiger at der er 86% sandynlighed for at julehandlen bliver mindre end i 2024.

# Trin 9 - Brug 'ifelse' til at give et klart svar på om julehandlen bliver større eller mindre end i 2024:
stig_fald <- ifelse(pred_K4_2025 > 0.5,
       "Højere",
       "Lavere")

stig_fald

# RESULTATET er at julehandlen i 2025 vil være mindre end 2024.

# Trin 10 - Visualiser sandsynligheden med et pirchart:
pie(c(pred_K4_2025, 1 - pred_K4_2025),
    labels = c("Større julehandel (14%)", "Lavere julehandel (86%)"),
    col = c("orange", "steelblue"),
    main = "Der er størst sandsynlighed for at julehandlen i 2025 bliver mindre end i 2024")
# Tilføjer kilde/tekst til den graf der er aktiv:
mtext("Kilde: Danmarks Statistik og egne beregninger",
      side = 1, adj = 0, cex = 0.8)


#
# Opgave 3.2 – Validering af model
#
# Lav en vurdering af validiteten af jeres model fra opgave 3.1.

# Trin 1 - Forudsig værdier i dit eksisterende datasæt (hvor stor er sandsynligeheden for at forbruget stiger):
fti_forbrug$pred_prob <- predict(log_DST, type = "response")

# Trin 2 - Oversæt ovenstående til 0/1 forudsigelser. Hvis den er over 50% så er det 1:
fti_forbrug$pred <- ifelse(fti_forbrug$pred_prob > 0.5, 1, 0)

# Trin 3 - Lav en konfusionsmatrix der viser hvor ofte modellen forudsiger at privatforbruget stiger, og hvor ofte det reelt stiger:
conf <- table(Faktisk = fti_forbrug$dummy, Forudsagt = fti_forbrug$pred)
conf

# Trin 4 - Hvor god er modellen til at forudsige om forbruget falder eller stiger:
# Beregn samlet nøjagtighed
pred_korrekt <- sum(diag(conf)) / sum(conf)
pred_korrekt

# diag(conf) = tager de rigtige værdier på diagonalen (her: 9 og 73)
# sum(diag(conf)) = lægger dem sammen → samlet antal korrekte forudsigelser
# sum(conf) = det totale antal observationer
# Man dividerer de to → får andel rigtige forudsigelser, altså modellens samlede nøjagtighed.

# Beregn præcision for stigning (1) (hvor mange af de stigninger modellen siger der er, er reelle stigninger)
precision_stigning <- conf["1","1"] / sum(conf[,"1"])
precision_stigning

# conf["1","1"] = hvor mange gange modellen forudsagde stigning, og det faktisk var en stigning (korrekte positive).
# sum(conf[,"1"]) = alle gange modellen forudsagde stigning — både rigtige og forkerte.
# Du dividerer → får andelen af forudsagte stigninger, der faktisk var stigninger.

# Beregn recall (hvor mange af de reelle stigninger fanger modellen)
recall_stigning <- conf["1","1"] / sum(conf["1",])
recall_stigning

# conf["1","1"] = de korrekte stigninger (modellen sagde stigning, og det var en stigning).
# sum(conf["1",]) = alle reelle stigninger i data — uanset om modellen fangede dem eller ej.
# Du dividerer → får andelen af reelle stigninger, som modellen fangede.

# Trin 5 - Lav et søjlediagram der viser hvor ofte modellen har ret i at forbruget stiger:
  
# Trin 5.1 - Beregn antal korrekte for hver kategori:
korrekte_stigninger <- conf["1","1"]
korrekte_fald <- conf["0","0"]

# Trin 5.2 -  Beregn antal samlede fald og stigninger for hver kategori:
antal_stigninger <- sum(conf[ , "1"])
antal_fald <- sum(conf[ , "0"])

# Trin 5.3 - Lav dataframe med antal korrekte og i alt:
df_korrekt <- data.frame(
  Kategori = c("Stigning", "Fald"),
  Korrekte = c(korrekte_stigninger, korrekte_fald),
  Total = c(antal_stigninger, antal_fald))

# Trin 5.4 - Beregn procentandelen for korrekte pr. kategori:
df_korrekt$Procent <- round(df_korrekt$Korrekte / df_korrekt$Total * 100, 1)

# Trin 5.5 - Lav søjlediagram der viser antal korrekte og procentandelen der er korrekte:
ggplot(df_korrekt, aes(x = Kategori, y = Procent, fill = Kategori)) +
  geom_col() +
  geom_text(aes(label = paste0(Korrekte, "/", Total, " (", Procent, "%)")),
            nudge_y = 3, size = 4) +
  labs(
    title = "Modellen har høj samlet nøjagtighed, men lavere præcision ved fald",
    subtitle = "Andel korrekte forudsigelser af stigning og fald",
    x = NULL, y = "Korrekt forudsagte i %",
    caption = "Kilde: Danmarks Statistik og egne beregninger"
  ) +
  theme_minimal() +
  theme(legend.position = "none",
        plot.caption = element_text(hjust = 0))
