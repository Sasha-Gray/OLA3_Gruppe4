  #
  # Opgave 2 – Principal Component Analysis
  #
  #
  # Opgave 2.1 – PCA regression
  #
  # Lav en PCA regression på jeres data fra opgave 1, hvor Y er jeres årlige realvækst i
  # husholdningernes forbrugsudgift og X er alle de 12 spørgsmål fra DST’s forbrugerforventningsundersøgelsen.
  
  # Trin 1 - Hent data ned som numerisk:
  forvent <- read.csv2("forventninger1998_2025.csv")
  
  colnames(forvent) <- c("Måned", "Forbrugertillidsindikator",
                         "Fam_oekonomi_ift_1aar_siden",
                         "Fam_oekonomi_om_1aar_ift_nu",
                         "DK_oekonomi_ift_1aar_siden",
                         "DK_oekonomi_om_1aar_ift_nu",
                         "Ansk_stoerre_forbrugsgoder_nu",
                         "Priser_idag_ift_1aar_siden",
                         "Priser_om_1aar_ift_nu",
                         "Arbejdsloeshed_om_1aar_ift_nu",
                         "Ansk_stoerre_forbrugsgoder_inden_for_12maaneder",
                         "Opsparingsbehov_nuvaerende_oeko",
                         "Mulighed_for_opsparing_kommende_12maaneder",
                         "Fam_opsparing_koeber_mere_end_tjener")
  
  # Gør den ene kolonne der er forkert, til numerisk og med punktum i stedet for komma, så vi kan regne med den:
  forvent$Opsparingsbehov_nuvaerende_oeko <- as.numeric(
    gsub(",", ".", forvent$Opsparingsbehov_nuvaerende_oeko))
  
  # Trin 1.1 - Hent filen om privatforbrug og navngiver kolonnerne:
  pforbrug <- read.csv2("privatforbrug1997_2025.csv")
  
  colnames(pforbrug) <- c("Kvartal", "Husholdningernes_forbrugsudgifter")
  
  # Trine 1.2 - Laver en vektor med navnene på kvartalerne fra privat forbrug, så de lettere kan bruges senere:
  kvartal_navne <- pforbrug$Kvartal[-c(1:4)]
  
  # Fordi at objektet med kvartalnavne kun går til 2025 K2 og vi skal bruge til K3 så laver vi et nyt objekt med kvartalnavne, hvor der er tilføjet det sidste kvartalnavn:
  kvartal_navne<- c(kvartal_navne, "2025K3")
  
  #
  # Trin 2 - Lav månederne om til kvartaler i forventningerDI, hvor det er gennemsnittet af de 3 måneder i hvert kvartal.
  #
  # Trine 2.1 - Først laves der en funktion der laver det til kvartaler:
  til_kvartaler <- function(x) {
    ts_m <- ts(as.numeric(x), start = c(1998, 1), frequency = 12)
    aggregate(ts_m, nfrequency = 4, FUN = mean)}
  
  # Trin 2.2 - Så bruges funktionen på alle spørgsmålene:
  forvent <- as.data.frame(lapply(forvent[ , -1], til_kvartaler))
  
  # Trin 2.3 - Tilføj nu kolonnenavne til kvartalerne:
  forvent <- cbind(kvartal = kvartal_navne, forvent)
  
  #
  # Trin 3 - Lav privatforbrugs-datasættet om til årlig procentvækst og indsæt i en ny kolonne i eksisterende datasæt:
  #
  pforbrug$aarlig_pct_vækst <- c(rep(NA, 4), (exp(diff(log(as.numeric(pforbrug$Husholdningernes_forbrugsudgifter)), lag = 4)) - 1) * 100)
  
  # Fjern rækker i begge datasæt så det starter fra år 2000:
  forvent <- forvent[-c(1:8), ]
  pforbrug <- pforbrug[-c(1:12), ]
  
  # Trin 4 - Kombiner de to dataframes:
  forvent_forbrug <- merge(
    forvent[ , c(1, 3:14)],
    pforbrug[ , c(1, 3)],
    by.x = 1, by.y = 1,)
  
  # Trin 5 - Lav en PCA regression til beregning af vægtning af spørgsmålene i forbrugertilliden.
  library(pls)
  
  # Trin 5.1 - Lav en PCA regression på de 12 spørgsmål:
  pcr.fit <- pcr(aarlig_pct_vækst ~ 
                   Fam_oekonomi_ift_1aar_siden +
                   Fam_oekonomi_om_1aar_ift_nu +
                   DK_oekonomi_ift_1aar_siden +
                   DK_oekonomi_om_1aar_ift_nu +
                   Ansk_stoerre_forbrugsgoder_nu +
                   Priser_idag_ift_1aar_siden +
                   Priser_om_1aar_ift_nu +
                   Arbejdsloeshed_om_1aar_ift_nu +
                   Ansk_stoerre_forbrugsgoder_inden_for_12maaneder +
                   Opsparingsbehov_nuvaerende_oeko +
                   Mulighed_for_opsparing_kommende_12maaneder +
                   Fam_opsparing_koeber_mere_end_tjener,
                 data = forvent_forbrug , scale = TRUE ,
                 validation = "CV")
  
  # Trin 5.2 - Hent loading-matricen (vægtninger)
  # Indeholder, for hvert spørgsmål (rækker), hvor meget det bidrager til hver PCA-komponent (kolonner).
  # Bruges til at se hvilke spørgsmål, der driver PC1 osv. i forbrugertilliden (X).
  loadings.pcr.fit <- pcr.fit$loadings
  
  # Trin 5.3 - Beregn vægtningen i PC1
  # Kvadrerer loadings for den første komponent (PC1) for at få hvert spørgsmåls relative bidrag
  # til den fælles forbrugertillids-dimension. Summen ~ 1 og kan omregnes til procent.
  load_pcr<- loadings.pcr.fit[, 1]^2
  
  # Trin 5.4 - Omregn vægtene til procent-andel:
  andel_PC1 <- 100 * load_pcr / sum(load_pcr)
  
  # Trin 5.5 - Lav en data frame:
  df_PC1 <- data.frame(
    Spørgsmål = names(load_pcr),
    Vægtning_PC1 = round(load_pcr, 4),
    Andel_i_PC1 = round(andel_PC1, 1))
  
  # Viser om alle spørgsmålenes vægte går op i 1:
  sum(load_pcr)
  
  # Trin 6 - Lav en PLS (Partial Least Squares) analyse for at finde vægtningen af spørgsmålene i forbrugertilliden
  # (på samme måde som PCA, men med PLS-metoden):
  pls.fit <- plsr(aarlig_pct_vækst ~ 
                   Fam_oekonomi_ift_1aar_siden +
                   Fam_oekonomi_om_1aar_ift_nu +
                   DK_oekonomi_ift_1aar_siden +
                   DK_oekonomi_om_1aar_ift_nu +
                   Ansk_stoerre_forbrugsgoder_nu +
                   Priser_idag_ift_1aar_siden +
                   Priser_om_1aar_ift_nu +
                   Arbejdsloeshed_om_1aar_ift_nu +
                   Ansk_stoerre_forbrugsgoder_inden_for_12maaneder +
                   Opsparingsbehov_nuvaerende_oeko +
                   Mulighed_for_opsparing_kommende_12maaneder +
                   Fam_opsparing_koeber_mere_end_tjener,
                 data = forvent_forbrug , scale = TRUE ,
                 validation = "CV")
  
  # Trin 6.1 - Hent vægte for hvert spørgsmål i den første PLS-faktor:
  loadings.pls.fit <- pls.fit$loadings
  
  # Trin 6.2 - Beregn vægte i første PLS-faktor (den vigtigste dimension)
  load_pls <- loadings.pls.fit[,1]^2
  
  # Trin 6.3 - Fordi at summen på load_pls bliver mere end 1, så skal vi normalisere vægtene så de summerer til 1 (gør dem sammenlignelige)
  load_pls <- load_pls / sum(load_pls)
  
  sum(load_pls)
    
  # Trin 6.4 - Beregn hver vægts procentandel af den samlede variation:
  andel_pls <- 100 * load_pls / sum(load_pls)
  
  # Trin 6.5 - Lav en tabel med spørgsmål og deres vægtning i den første faktor:
  df_pls <- data.frame(
    Spørgsmål = names(load_pls),
    Vægtning_Komponent1 = round(load_pls, 4),
    Andel_i_Komponent1 = round(andel_pls, 1))
  

#
# Opgave 2.3 – Forudsig forbruget
# Med afsæt i jeres vægte fra opgave 2.1 skal I beregne den årlige realvækst i husholdningernes forbrugsudgift for 3. kvartal 2025.
#
  
# Her bruger vi det tidligere datasæt vi lavede "forvent_forbrug" og tager udgangspunkt i.
# Og vi bruger de vektorer vi har med alle vægtene som hedder "load_pcr" og "load_pls".
  
  
# Trin 1- Lav to datasæt med hver af de to forbrugertillidsindikatorer der går til 3. kvartal 2025:
forvent_udvidet <- forvent[, c(1,3:14)]

# Trin 2 - Standardiséres alle spørgsmålskolonner, så spørgsmålene kommer på samme skala som i vores PCA-model:
forvent_udvidet[,2:13] <- scale(forvent_udvidet[, 2:13])
  
# Trin 3 - Beregn den vægtede forbrugertillidsindikator for hhv. PCA og PLS og indsæt i ny kolonne hver:
forvent_udvidet$fti_pca <- rowSums(forvent_udvidet[, 2:13] * load_pcr, na.rm = TRUE)

forvent_udvidet$fti_pls <- rowSums(forvent_udvidet[, 2:13] * load_pls, na.rm = TRUE)

# Trin 4 - Indsæt den årlige realvækst til datasættet og fjern alle spørgsmålene:
forvent_udvidet <- forvent_udvidet[, c("kvartal", "fti_pca", "fti_pls")]

forvent_udvidet <- merge(
  forvent_udvidet,
  pforbrug[, c("Kvartal", "aarlig_pct_vækst")],
  by.x = "kvartal",
  by.y = "Kvartal",
  all.x = TRUE)

# Trin 5 - Lav to lineære modeller, én med hver indikator som forklarende variabel:
lm_pca <- lm(aarlig_pct_vækst ~ fti_pca, data = forvent_udvidet, subset = kvartal <= "2025K2") # Kun til og med 2025K2

lm_pls <- lm(aarlig_pct_vækst ~ fti_pls, data = forvent_udvidet, subset = kvartal <= "2025K2") # Kun til og med 2025K2

summary(lm_pca) # = Forklaringsgrad (R2) på 0.342
summary(lm_pls) # = Forklaringsgrad (R2) på 0.356

# RESULTAT: Der er en meget stærk statistisk sammenhæng mellem forbrugertillidsindikatoren og den årlige realvækst i privatforbruget.
# Sandsynligheden for, at sammenhængen opstår ved tilfældighed, er næsten nul.
# Sammenligning mellem PCA og PLS:
# Begge modeller forklarer privatforbruget signifikant, men PLS har en lidt lavere p-værdi, hvilket antyder, at den forklarer forbruget en smule bedre end PCA.
# Det passer godt med teorien, fordi:
#  •	PCA fokuserer kun på variation i spørgsmålene (forbrugertilliden selv).
#  •	PLS tager samtidig højde for sammenhængen med privatforbruget (Y), og kan derfor give en mere målrettet indikator.

# Trin 6 - Find værdierne for 3. kvartal 2025.
# Lav et nyt datasæt med tilliden i 3. kvartal:
forvent_k3 <- subset(forvent_udvidet, kvartal == "2025K3")

# Trin 7 – Forudsig forbruget.
# Brug modellerne til at forudsige den årlige realvækst i 3. kvartal 2025:
k3_pca <- predict(lm_pca, newdata = forvent_k3)

k3_pls <- predict(lm_pls, newdata = forvent_k3)

forudsigelse_k3 <- data.frame(
  kvartal = forvent_k3$kvartal,
  fti_pca = forvent_k3$fti_pca,
  fti_pls = forvent_k3$fti_pls,
  forudsagt_forbrug_pca = k3_pca,
  forudsagt_forbrug_pls = k3_pls)

# RESULTAT: PCA = -0.5509937 - PLS = -0.6463266

#
# Opgave 2.4 - Forudsigelser fra DI
#

# Hvad endte den årlige realvækst i husholdningernes forbrugsudgift i 2016 reelt med at være?

# Trin 1 - Lav nyt dataframe til årlig vækst i privatforbruget:
forbrug_aar <- pforbrug[-c(101:102),1:2]

# Trin 2 - Lav en kolonne med årstal:
forbrug_aar$År <- as.numeric(substr(forbrug_aar$Kvartal, 1, 4))

# Trin 3 - Summér forbruget for hvert år:
forbrug_aar <- aggregate(as.numeric(forbrug_aar$Husholdningernes_forbrugsudgifter),
                          by = list(År = forbrug_aar$År),
                          FUN = sum)

# Trin 4 - Giv kolonnerne pæne navne:
colnames(forbrug_aar) <- c("År", "Forbrug_årlig_sum")

# Trin 5 - Beregn årlig realvækst i procent (fra et år til det næste):
forbrug_aar$realvækst_pct <- c(NA, (exp(diff(log(forbrug_aar$Forbrug_årlig_sum))) - 1) * 100)

# RESULTAT: den årlige realvækst i 2016 er 3.3101853.

# Trin 6 - Visualiser forskellen i en graf.
# Trin 6.1 - Lav et lille datasæt med de to værdier:
di_vs_reel <- data.frame(
  Kilde = c("DI's forventning", "Faktisk vækst"),
  Realvækst = c(2.0, 3.3))

# Trin 6.2 - Lav søjlediagrammet:
library(ggplot2)

ggplot(di_vs_reel, aes(x = Kilde, y = Realvækst, fill = Kilde)) +
  geom_col(width = 0.6) +
  geom_text(aes(label = paste0(Realvækst, "%")), vjust = -0.5, size = 5) +
  labs(title = "Forbruget steg mere end forventet i 2016",
       x = NULL, y = "Årlig realvækst i %",
       subtitle = "+1,3 procentpoint højere end forventet",
caption = "Kilde: Danmarks Statistik og DI") +
  scale_fill_manual(values = c("steelblue", "darkblue")) +
  theme_minimal() +
    theme(legend.position = "none",
          plot.caption = element_text(hjust = 0))
  


