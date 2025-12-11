#
# Opgave 1 – Den bedste forbrugertillidsindikator
#

#
# Opgave 1.1 – Kombinationsalgoritme i R
#
# Lav alle kombinationer af de 12 spørgsmål i forbrugerundersøgelsen af DST.

options(scipen = 999)  # Slår scientific notation fra i hele R-sessionen

#
# Trin 1 - Hent og lav forbrugertillid-tabellen vi skal bruge
# Trin 1.1 - Hent relevante pakker:
library(dkstat)
library(dplyr)
library(tidyr)

# Trin 1.2 - Hent først metadata, for at se hvilke variabler og værdier tabellen har:
forv_meta <- dst_meta(table="FORV1", lang ="da")

forv_meta$variables
forv_meta$values

# Trin 1.3 - Lav en filter-liste med de værdier vi vil have med:
forv_filter <- list(
  INDIKATOR = "*",
  Tid = "*")

# Trin 1.4 - Hent data fra DST med kriterierne fra ovenstående filter-liste:
forvent_data <- dst_get_data(table = "FORV1", query = forv_filter)

# Trin 1.5 - Gør tabellen bred, så spørgsmålene står i kolonnerne:
forvent <- forvent_data %>%
  pivot_wider(names_from = INDIKATOR, values_from = value)

# Trin 1.6 - Filtrer data fra, så vi kun har fra 2000-2025:
forvent <- forvent %>%
  filter(TID >= "2000-01-01",
         TID <= "2025-11-01")

# Trin 2 - Hent og lav privatforbrug-tabellen vi skal bruge:
# Trin 2.1 - Hent først metadata, for at se hvilke variabler og værdier tabellen har:
pforb_meta <- dst_meta(table="NKH1", lang ="da")

pforb_meta$variables
pforb_meta$values

# Trin 2.2 - Lav en filter-liste med de værdier vi vil have med:
pforb_filter <- list(
  TRANSAKT  = "P.31 Husholdningernes forbrugsudgifter",
  PRISENHED = "2020-priser, kædede værdier",
  SÆSON     = "Sæsonkorrigeret",
  Tid       = "*")

# Trin 2.3 - Hent data fra DST med kriterierne fra ovenstående filter-liste:
pforbrug_data <- dst_get_data(table = "NKH1", query = pforb_filter)

# Trin 2.4 - Fjern kolonner, så der kun er tid og value tilbage:
pforbrug <- pforbrug_data %>% 
  select(-TRANSAKT, -PRISENHED, -SÆSON)

# Trin 2.5 - Filtrer data fra, så vi kun har fra 1999K1-2025K3:
pforbrug <- pforbrug %>%
  filter(TID >= "1999-01-01",
         TID <= "2025-07-01")

# Trin 3 - Rens og ændre tabellerne
# Trin 3.1 - Ændre kolonne navne på begge tabeller:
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

colnames(pforbrug) <- c("kvartal", "Husholdningernes_forbrugsudgifter")

# Trin 3.2 - Lav pforbrugets datoer om til rigtige kvartal koder:
library(lubridate)

pforbrug <- pforbrug %>%
  mutate(
    kvartal = paste0(year(kvartal), "K", quarter(kvartal))
  )

# Trine 3.3 - Lav en vektor med navnene på kvartalerne fra privat forbrug, så de lettere kan bruges senere:
kvar_navne <- pforbrug$kvartal[-c(1:4)]

#
# Trin 4 - Brug 'combn' til at finde den kombination af spørgsmål der har den bedste forklaringsgrad:
#
# Trin 4.1 - Lav en dataframe der kun indeholder de 12 spørgsmål, omdannet til kvartaler:
forvent_comb <- data.frame(forvent[, c(3:14)])

# Trin 4.2 -Lav månederne om til kvartaler i forvent_comb, hvor det er gennemsnittet af de 3 måneder i hvert kvartal.
# Lav og brug en funktion der kan lave et gennemsnit af 3 mdr.'s værdi (kvartal):
til_kvartaler <- function(x) {
  ts_m <- ts(as.numeric(x), frequency = 12)
  ts_k <- aggregate(ts_m, nfrequency = 4, FUN = mean)
  as.numeric(ts_k)}

forvent_comb <- as.data.frame(lapply(forvent_comb, til_kvartaler))

# kun 2 decimaler
forvent_comb <- round(forvent_comb, 2)

# indsæt kvartalnavne
forvent_comb <- cbind(kvartal = kvar_navne, forvent_comb)

# Trin 4.3 - Vend fortegnene på de tre spørgsmål der egenlig har modsat betydning:
# Vend fortegn for de spørgsmål, der går i modsat retning
forvent_comb$Priser_om_1aar_ift_nu <- -forvent_comb$Priser_om_1aar_ift_nu
forvent_comb$Arbejsloeshed_om_1aar_ift_nu <- -forvent_comb$Arbejsloeshed_om_1aar_ift_nu
forvent_comb$Priser_idag_ift_1aar_siden <- -forvent_comb$Priser_idag_ift_1aar_siden

#
# Trin 5 - Lav et loop der finder kombinationerne af alle spørgmsålene.
#
# Trin 5.1 - Lav en vektor med alle spørgsmålsnavnene:
spg_names <- colnames(forvent_comb)[2:13]

# Trin 5.2 - Liste tom liste til at gemme alle kombinationer af spørgsmålsnavne:
comb_list_spm <- list()

# Trin 5.3 - Loop over antal spørgsmål for at finde alle kombinationerne (1 til 12), og gem det i listen:
for (i in 1:length(spg_names)) {    # Et loop, hvor 'i' går fra 1 til 12 (fordi der er 12 spørgsmål). For hver 'i' laves alle kombinationer af netop 'i' spørgsmål.
  # Lav alle kombinationer af 'i'-spørgsmål
  combs <- combn(spg_names, i, simplify = FALSE) # Laver indholdet - Genererer kombinationerne (f.eks. Q1+Q2, Q1+Q3 osv.)
  comb_list_spm[[paste0("komb_", i)]] <- combs}  # Gemmer indholder - Lægger kombinationerne ind i den store liste med et navn som "komb_2"


#
# Opgave 1.2 – R2 og forbrugertillidsindikatorer
#
# Hvad er R2 for den indikatorer, der bedst forklarer variationen i den kvartalsvise årlige realvækst i husholdningernes forbrugsudgift?

#
# Trin 1 - Find gennemsnit af alle kombinationerne, så vi får en indikator.
#

# Trin 1.1 - Flad alle kombinationer ud fra 'comb_list_spm':
alle_kombinationer <- unlist(comb_list_spm, recursive = FALSE)
# 'recursive = FALSE' bevarer hver kombination som et selvstændigt listeelement

# Trin 1.2 - Lav tom liste til at gemme indikatorer:
indikator_list <- list()

# Trin 1.3 - Loop over alle spørgsmålene/kombinationer:
for (i in seq_along(alle_kombinationer)) {
  kolnavne <- alle_kombinationer[[i]]  # Hent én kombination af spørgsmål – f.eks. c("Q1", "Q5", "Q9"). Gemmes i variablen kolnavne.
  indikator <- rowMeans(forvent_comb[, kolnavne, drop = FALSE], na.rm = TRUE) # Beregn gennemsnit for hver række (dvs. kvartal)
  # 'rowMeans(...)' beregner gennemsnit rækkevis (altså én indikatorværdi pr. kvartal)
  # 'drop = FALSE' vælger kun de relevante kolonner.
  #	'na.rm = TRUE' fjerner evt. tomme værdier (NA’er)
  navn <- paste(kolnavne, collapse = "_")     # Laver et sigende navn, f.eks. "Q1_Q5_Q9", hvor der bruge _ som mellemrum, da den så er bedre at arbejde med.
  indikator_list[[navn]] <- indikator         # Gem i listen
}

#
# Trin 2 - Bereng R2 for alle kombinationerne, og indsæt i datafram:
#

# Trin 2.1 - fjern de første fire rækker for forbrug, så kvartalerne matcher med indikatorerne:
pforbrug_comb <- pforbrug[-c(1:4),]

# Trin 2.2 - Opret tom data frame til at gemme resultater:
r2_resultater <- data.frame(
  indikator_navn = character(),  # Opretter tom kolonne med karakterer
  antal_spm = integer(),         # Opretter tom kolonne med integer
  r2 = numeric(),                # Opretter tom kolonne med numeric
  stringsAsFactors = FALSE)      # Dette sikrer, at tekst (character) ikke automatisk bliver lavet om til factor-variabler, som kan være besværlige at arbejde med senere.

# Trin 2.3 - Loop over alle kombinationer af spørgsmål (indikatorer):
for (i in seq_along(alle_kombinationer)) {
  kolnavne <- alle_kombinationer[[i]]       # Henter navnet på kombinationen (som vektor), f.eks. c("Q1", "Q3", "Q6").
  indikator <- indikator_list[[paste(kolnavne, collapse = "_")]]  # Hent selve indikatorvektoren for denne kombination. Her bruges navnet, som er brugt i indikator_list, for at hente den tilhørende vektor med indikatorværdier pr. kvartal.
  navn <- paste(kolnavne, collapse = ".")   # Laver et sigende navn til indikatoren, som kan bruges i tabellen – f.eks. "Q1_Q3_Q6"
  
  # Kombinér privatforbrug og indikator i ét datasæt
  df_mod <- data.frame(
    forbrug = pforbrug_comb$aarlig_pct_vækst,    # Afhængige variabel = den faktiske vækst i privatforbruget
    indikator = indikator)                       # Uafhængige variabel = kombineret tillidsindikator
  
  mod <- lm(forbrug ~ indikator, data = df_mod)  # Laver en lineær regression
  
  r2_resultater <- rbind(r2_resultater, data.frame(
    indikator_navn = navn,
    antal_spm = length(kolnavne),  
    r2 = summary(mod)$r.squared))}
# ' r2_resultater <- rbind' --> Tilføjer et nyt resultat til tabellen 'r2_resultater', hvor det gemmes:
# navnet på kombinationen (navn)
# hvor mange spørgsmål der er med (length(kolnavne))
# R²-værdien (summary(mod)$r.squared), som måler forklaringsgraden

#
# Trin 3 - Vi tester den 'bedste' indikator manualt, og laver en R2 på den, for at se om det virkelig passer:
#

# Trin 3.1 - Laver dataframe med de 5 spørgsmål der er 'bedst':
bedste_indikator <- forvent[25:330,c("DK_oekonomi_ift_1aar_siden","Ansk_stoerre_forbrugsgoder_nu","Ansk_stoerre_forbrugsgoder_inden_for_12maaneder","Mulighed_for_opsparing_kommende_12maaneder","Fam_opsparing_koeber_mere_end_tjener")]

# Trin 3.2 - Lav en indikator (gennemsnit) af de 5 spørgsmål:
bedste_indikator$Forbrugertillid <- rowMeans(bedste_indikator[ , 1:5])

# Trin 3.3 - Så bruges funktionen 'til_kvartaler' til at lave data.framen om til kvartaler i steder for måneder:
bedste_indikator <- as.data.frame(lapply(bedste_indikator, til_kvartaler))

# Trin 3.4 - Tilføj kolonnenavne til kvartalerne i datasættet:

bedste_indikator <- cbind(kvartal = kvartal_navne, bedste_indikator)

# Trin 3.5 - Lav et data.frame som indeholder det gennemsnitlige nettotal for forbrugertilliden med de 7 spørgsmål
# og den årlige realvækst i privatforbruget:
bedste_indikator_forbrug <- merge(
  bedste_indikator[ , c(1,7)],
  pforbrug_comb[ , c(1, 3)],
  by.x = 1, by.y = 1,)

# Trin 3.6 - Lav en lineær model på de forbrugertilliden og det årlige realvækst, for at finde R2:
lm_bedste_indi <- lm(aarlig_pct_vækst ~ Forbrugertillid, data = bedste_indikator_forbrug)
# Trin 3.7 - Lav summary:
summary(lm_bedste_indi)
# Det var de rigtige tal.

# Trin 3.8 - Find korrelationen på den bedste forbrugetillidsindikatore:
cor(bedste_indikator_forbrug$Forbrugertillid, bedste_indikator_forbrug$aarlig_pct_vækst, use = "complete.obs")

#
# Trin 4 - Lav en tabel der indeholder korrelation og forklaringsgraden for de to forbrugertillidsindokatorer:
#
DI_ny_tabel <- data.frame(
  Resultat   = c("Forklaringsgrad", "Korrelation"),
  `DI-FTI` = c(0.44, 0.66),
  `Ny-FTI`    = c(0.49, 0.70))

#
# Opgave 1.3 -Spørgsmål i indikatoren
#



#
# Opgave 1.4 – Forudsigelser med afsæt i jeres indikatorer
#
# Forudsig udviklingen i husholdningernes forbrugsudgift i 3. og 4. kvartal 2025.

# Trin 1 - Lav en lineær regressionsmodel:
# Hvor den afhængige variabel er den årlige realvækst i privatforbrug, og den uafhængige er den nye indikator.
# Her bruger vi den lineære regressionsmodel vi lavede i opgave 1.2:
  
  lm_bedste_indi
#(<- lm(aarlig_pct_vækst ~ DIFTI, data = DI_sammenligning2025))

# Trin 2 - Find værdien af tillidsindikatorerne i 3. kvartal 2025.
# Vi kan ikke genbruge de datasæt vi lavede i opgave 2.1 da det datasæt kun går til juni i 2025,
# da det skulle matche det data vi havde i privatforbrugstabellen.
# Derfor skal vi lave nye datasæt, som vi kan bruge til at forudsige forbruget i 3. kvartal 2025.
  
# Trin 2.1 - Først laves et nyt datasæt der indeholder den nye forbrugertillidsindiaktor, der går til og med september 2025:
bedste_indikator_ny <- data.frame(forvent[, c("Måned", "DK_oekonomi_ift_1aar_siden","Ansk_stoerre_forbrugsgoder_nu","Ansk_stoerre_forbrugsgoder_inden_for_12maaneder","Mulighed_for_opsparing_kommende_12maaneder","Fam_opsparing_koeber_mere_end_tjener")])

# Trin 2.2 - Lav et månedligt gennemsnit af de 5 spørgsmål i forventningerne, som giver den nye forbedret forbrugertillidsindikator:
bedste_indikator_ny$Forbrugertillid <- rowMeans(bedste_indikator_ny[ , c(2:6)])

# Trin 2.3 - Så tages gennemsnittet af månederne juli, august og september i bedste_indikator_k3 datasættet:
bedste_indikator_k3 <- data.frame(Forbrugertillid = mean(tail(bedste_indikator_ny$Forbrugertillid, 4)[1:3]))
# mean(tail(..., 3)) → Betyder at den tager gennemsnittet af de sidste 3 værdier.

# Trin 3 - Nu kan den årlige realvækst forudsiges, ud fra den tidligere lineære model samt det nye dataframe med tillidsindikatorena gennemsnit for 3. kvartal i 2025:
# Her bruges ‘predict()’-funktionen som i dette tilfælde tager den sammenhæng, regressionen har fundet, og bruger den til at udregne en prognose for nye observationer.

pred_nyfti <- predict(lm_bedste_indi, newdata = bedste_indikator_k3)

pred_nyfti

# RESULTAT for privatforbruget i 3. kvartal 2025: -1.255594

# Trin 4 - Forudsiges forbruget for 4. kvartal 2025.
# Trin 4.1 - Brug kun oktober (den første måned i 4. kvartal):
bedste_indikator_k4 <- data.frame(Forbrugertillid = mean(tail(bedste_indikator_ny$Forbrugertillid, 1)))

# Trin 4.2 - Forudsig 4. kvartal ud fra kun oktober måned:
pred_nyfti_k4 <- predict(lm_bedste_indi, newdata = bedste_indikator_k4)

pred_nyfti_k4

# RESULTAT for privatforbruget i 4. kvartal 2025: -1.652503

# Trin 5 - Lav 4. kvartal 2025 med DST's og DI's forbrugertillidsindikatorer:
forventDI <- data.frame(forvent[c(25:330), c(1, 3, 5, 7, 11)])

forventDI$DIFTI <- rowMeans(forventDI[ , c(2:5)])

forventDI <- as.data.frame(lapply(forventDI, til_kvartaler))

forventDI <- cbind(kvartal = kvartal_navne, forventDI)

forvent_dst <- data.frame(Forbrugertillid=forvent[c(25:330), 2])

forvent_dst <- as.data.frame(lapply(forvent_dst, til_kvartaler))

forvent_dst <- cbind(kvartal = kvartal_navne, forvent_dst)

dst_forbrug <- merge(
  forvent_dst[ , ],
  pforbrug[ , c(1, 3)],
  by.x = 1, by.y = 1,)

di_forbrug <- merge(
  forventDI[ , ],
  pforbrug[ , c(1, 3)],
  by.x = 1, by.y = 1,)

lm_dst <- lm(aarlig_pct_vækst ~ Forbrugertillid, data = dst_forbrug)

lm_di <- lm(aarlig_pct_vækst ~ DIFTI, data = di_forbrug)

dst_k4 <- data.frame(Forbrugertillid = mean(tail(dst_forbrug$Forbrugertillid, 1)))

di_k4 <- data.frame(DIFTI = mean(tail(di_forbrug$DIFTI, 1)))

pred_dst_k4 <- predict(lm_dst, newdata = dst_k4)

pred_di_k4 <- predict(lm_di, newdata = di_k4)

pred_dst_k4

pred_di_k4

# RESULTAT af DST's 4. kvartal 2025: -2.003778

# RESULTAT af DI's 4. kvartal 2025: -0.906391

# Opgave 1.5 – Sammenlign med en mikroøkonomisk indikator
# Find den bedste indikator, der alene består af mikroøkonomiske spørgsmål i forbrugertillidsundersøgelsen
# og sammenlign indikatoren med jeres tidligere svar i opgave 1.

# Trin 1 - Lav en dataframe der kun indeholder de 6 mikro økonomiske spørgsmål omdannet til kvartaler:
forvent_mikro <- data.frame(forvent[25:330, c(3, 4, 7, 11, 13, 14)])

# Omdan datasættet til kvartaler med kvartal-funktionen vi lavede i 1.1:
forvent_mikro <- as.data.frame(lapply(forvent_mikro, til_kvartaler))

# Rund tallene op til kun 2 decimaler.
forvent_mikro <- round(forvent_mikro, 2)

# Indsæt en kolonne med kvartalnavne.
forvent_mikro <- cbind(kvartal = kvartal_navne, forvent_mikro)

# Trin 2 - Lav et loop der finder kombinationerne af alle spørgsmålene.
# Trin 2.1 - Lav en vektor med alle spørgsmåls-navnene:
mikro_spg_names <- colnames(forvent_mikro)[2:7]

# Trin 2.2 - Liste tom liste til at gemme alle kombinationer af spørgsmåls-navne:
  comb_mikro_spm <- list()

# Trin 2.3 - Loop over antal spørgsmål for at finde alle kombinationerne (1 til 6), og gem dem i listen:
  for (i in 1:length(mikro_spg_names)) {
    combs <- combn(mikro_spg_names, i, simplify = FALSE) 
    comb_mikro_spm[[paste0("komb_", i)]] <- combs}
  
# Trin 3 - Find gennemsnit af alle kombinationerne, så vi får en indikator.
# Trin 3.1 - Flad alle kombinationer ud fra 'comb_list_spm':
alle_mikro_komb <- unlist(comb_mikro_spm, recursive = FALSE)

# Trin 3.2 - Lav tom liste til at gemme indikatorerne i:
mikro_indikator_list <- list()

# Trin 3.3 - Loop over alle spørgsmålene/kombinationer:
for (i in seq_along(alle_mikro_komb)) {
  kolnavne <- alle_mikro_komb[[i]]
  indikator <- rowMeans(forvent_mikro[, kolnavne, drop = FALSE], na.rm = TRUE)
  navn <- paste(kolnavne, collapse = "_")
  mikro_indikator_list[[navn]] <- indikator}

# Trin 4 - Beregn R2 for alle kombinationerne, og indsæt i dataframe.
# I dette trib genbruges privatforbrugs-dataframen "pforbrug_comb", hvor de første 4 rækker er fjernet så det matcher med antal indikatorer:
pforbrug_comb

# Trin 4.1 - Opret tom data frame til at gemme resultater:
r2_mikro_resultater <- data.frame(
   indikator_navn = character(),
   antal_spm = integer(),
   r2 = numeric(),
   stringsAsFactors = FALSE)

# Trin 4.2 - Loop over alle kombinationer af spørgsmål (indikatorer) og indsæt resultaterne i den tomme dataframe:
for (i in seq_along(alle_mikro_komb)) {
  kolnavne <- alle_mikro_komb[[i]]
  mikro_indikator <- mikro_indikator_list[[paste(kolnavne, collapse = "_")]]
  navn <- paste(kolnavne, collapse = ".")
# Kombinér privatforbrug og indikator i ét datasæt:
df_mikro <- data.frame(
   forbrug = pforbrug_comb$aarlig_pct_vækst,
   indikator = mikro_indikator)
# Lav en lineær regression:
lm_mikro <- lm(forbrug ~ indikator, data = df_mikro)
# Indsæt resultaterne i den tomme dataframe:
r2_mikro_resultater <- rbind(r2_mikro_resultater, data.frame(
  indikator_navn = navn,
  antal_spm = length(kolnavne),  
  r2 = summary(lm_mikro)$r.squared))}

# RESULTAT: Den med størst R2 er en kombi med ét spørgsmål. Dette vurderer vi er for snævert og vi ønsker et mere bredt og nuacneret billeder.
# Derfor vælger vi at gå med den kombi af spørgsmål der indeholder 3 spørgsmål, hvilket er den med den 3. største R2.

# Trin 5 - Find R2 og korrelationen mellem den nye mikro forbrugertillidsindikator og den årlige realvækst i privatforbruget.
# Trin 5.1 - Laver dataframe med de 3 spørgsmål der er 'bedst':
bedste_mikro_indi <- forvent[25:330,c("Ansk_stoerre_forbrugsgoder_nu","Ansk_stoerre_forbrugsgoder_inden_for_12maaneder","Mulighed_for_opsparing_kommende_12maaneder")]

# Trin 5.2 - Lav en indikator (gennemsnit) af de 3 spørgsmål:
bedste_mikro_indi$Forbrugertillid <- rowMeans(bedste_mikro_indi[ , 1:3])

# Trin 5.3 - Så bruges funktionen 'til_kvartaler' til at lave data.framen om til kvartaler i stedet for måneder:
bedste_mikro_indi <- as.data.frame(lapply(bedste_mikro_indi, til_kvartaler))

# Trin 5.4 - Tilføj kolonnenavne til kvartalerne i datasættet:
bedste_mikro_indi <- cbind(kvartal = kvartal_navne, bedste_mikro_indi)

# Trin 5.5 - Lav et data.frame som indeholder det gennemsnitlige nettotal for forbrugertilliden med de 3 spørgsmål og den årlige realvækst i privatforbruget:
mikro_indikator_forbrug <- merge(
  bedste_mikro_indi[ , c(1,5)],
  pforbrug_comb[ , c(1, 3)],
  by.x = 1, by.y = 1)

# Trin 5.6 - Lav en lineær model på forbrugertilliden og det årlige realvækst, for at finde R2:
lm_mikro_indi <- lm(aarlig_pct_vækst ~ Forbrugertillid, data = mikro_indikator_forbrug)

# Trin 5.7 - Lav summary:
summary(lm_mikro_indi)

# Trin 5.8 - Find korrelationen på den bedste forbrugertillidsindikator:
cor(mikro_indikator_forbrug$Forbrugertillid, mikro_indikator_forbrug$aarlig_pct_vækst, use = "complete.obs")

# RESULTAT:
# Korrelation = 0.6497
# Forklaringsgrad (R2) = 0.4221

# Trin 6 - Lav en tabel der indeholder korrelation og forklaringsgraden for forbrugertillidsindikatorerne med kun mikro spm og for den bedste med alle spm.:
mikro_alle_tabel <- data.frame(
    Resultat   = c("Forklaringsgrad", "Korrelation"),
    `Alle-FTI` = c(0.49, 0.70),
    `Mikro-FTI`    = c(0.42, 0.65))


# Lav matrix med alle indikatorer (hver kombination som én kolonne)
indikator_mat <- do.call(cbind, indikator_list)


