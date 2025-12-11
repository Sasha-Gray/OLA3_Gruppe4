#
# Opgave 4 – Stabilitet i jeres forbrugertillidsindikator
#
# Opgave 4.1 – Test af model fra opgave 1
#
# Undersøg stabiliteten af jeres fundne indikator fra opgave 1. Giv en grundig forklaring på
# opsætning til at undersøge stabiliteten.

# Trin 1 - Forbered forbrugsdata - Lav et nyt forbrug datasæt der kun indeholder rækkerne fra 2000-2025:
forbrug_stab <- as.data.frame(pforbrug[-c(1:4), "aarlig_pct_vækst", drop=FALSE])

#
# Test stabiliteten af top 10 bedste indikatorer (baseret på R2) #
#
# Trin 2 – Definér minimum antal observationer der skal være tilbage i datasættet og hvilket interval for nedskæring i datasættet:
# Vi stopper, når der er ca. 60 observationer tilbage, og fjerner 2 rækker ad gangen:
min_n <- 60
years <- seq(nrow(indikator_mat), min_n, by = -2)

# Trin 3 – Opret tom matrix til at gemme R² for hvert loop og indikator:
forbrug.ftillid.all.r2 <- matrix(NA_real_, nrow = length(years), ncol = ncol(indikator_mat))

# Trin 4 – Kør et loop, der fjerner 2 rækker ad gangen (fra bunden).
# For hver iteration beregnes en ny regression og dens R² gemmes i den tomme matrice:
for (j in years) {
  t <- 1 + (years[1] - j) / 2
  for (i in 1:ncol(indikator_mat)) {
    fit <- lm(forbrug_stab$aarlig_pct_vækst[1:j] ~ indikator_mat[1:j, i])
    forbrug.ftillid.all.r2[t, i] <- summary(fit)$r.squared
  }
}

# Trin 5 – Tilføj kolonnenavne og rækkenavne til R²-matricen:
colnames(forbrug.ftillid.all.r2) <- colnames(indikator_mat)
rownames(forbrug.ftillid.all.r2) <- paste0("n=", years)

#
# Udvælgelse af top-10 indikatorer fra opgave 1.
#

# Trin 6 – Sortér resultaterne i bedstedatasættet r2_resultater, efter R² og udtræk de 10 bedste:
r2_resultater <- r2_resultater[order(-r2_resultater$r2), ]
# Udtræk de 10 bedste kombinationer ud fra R2:
top10_indi <- head(r2_resultater$indikator_navn, 10)

# Trin 7 – Erstat "." med "_" i de top 10 indikatornavne så de matcher lm-matricen:
top10_indi <- gsub("\\.", "_", top10_indi)

# Trin 8 – Udtræk R²-værdierne for de 10 bedste indikatorer:
r2_top10_stab <- lm.forbrug.ftillid.all.r2[, top10_indi, drop = FALSE]

#
# Beregning og vurdering af stabilitet
#

# Trin 9 – Beregn gennemsnitlig R², standardafvigelse og stabilitet:
gns_r2 <- apply(X = r2_top10_stab, MARGIN = 2, FUN = mean)
sd_r2 <- apply(X = r2_top10_stab, MARGIN = 2, FUN = sd)
stabilitet <- ifelse(sd_r2 == 0, Inf, gns_r2 / sd_r2)

# Trin 10 – Beregn R² for hele perioden:
ialt_r2 <- as.numeric(cor(forbrug_stab$aarlig_pct_vækst,
                          indikator_mat[, colnames(r2_top10_stab), drop = FALSE],
                          use = "pairwise.complete.obs")^2)

# Trin 11 – Saml alle resultater i en samlet tabel:
stab_top10 <- data.frame(
  indikator = colnames(r2_top10_stab),
  ialt_r2   = ialt_r2,
  gns_r2   = gns_r2,
  sd_r2     = sd_r2,
  stabilitet = stabilitet,
  row.names = NULL,
  check.names = FALSE)

# Trin 11.1 - Tilføj et “rangnummer” som navn i en ny kolonne, så det passer med dem der havde den bedste R2 i r2_resultater:
stab_top10$indikator_nr <- 1:nrow(stab_top10)

# Trin 12 - Visualiser hvilke indikatorer der er mest stabil:
library(ggplot2)

ggplot(stab_top10[order(-stab_top10$stabilitet), ],
       aes(x = factor(indikator_nr), y = stabilitet)) +
  geom_col(fill = "steelblue") +
  labs(title = "Indikatoren med højest R² er ikke den mest stabile over tid",
       x = "Indikatornr. (rang af bedste R² fra opgave 1)",
       y = "Stabilitet (gns R² / sd R²)",
       caption = "Kilde: Danmarks Statistik og egne beregninger") +
  theme_minimal() +
  theme(plot.caption = element_text(hjust = 0))


