library(valorisationQE)
library(dplyr)
library(tibble)

# 1. Référentiel stations de test (avec STATIONS_TEXT)
ref_stations_raw <- tribble(
  ~STATIONS_TEXT, ~NomStationMesureEauxSurface, ~DOMAINE,      ~EXCEPT_O2, ~EXCEPT_FROID, ~EXCEPT_ACID, ~EXCEPT_MO, ~EXCEPT_TOURB, ~EXCEPT_CHAUD,
  "04366000",     "Station Test Salmonicole",     "Salmonicole", "non",      "non",         "non",        "non",      "non",         "non",
  "04390001",     "Station Test Froide/O2",       "Salmonicole", "oui",      "oui",         "non",        "non",      "non",         "non"
)

# 2. Chroniques d'analyses sur 2024-2026 (12 dates trimestrielles)
dates_3ans <- seq.Date(as.Date("2024-02-15"), as.Date("2026-11-15"), by = "quarter")

series_station <- function(cd_station, profil = c("bon", "degrade")) {
  profil <- match.arg(profil)

  vals <- if (profil == "bon") {
    list(
      "1301" = c(7, 9, 13, 17, 19.2, 18.5, 16.5, 14, 11, 8.5, 7.5, 8),
      "1302" = c(7.3, 7.4, 7.5, 7.6, 7.7, 7.8, 7.6, 7.5, 7.4, 7.3, 7.2, 7.4),
      "1311" = c(9.1, 8.8, 8.5, 8.2, 8.0, 8.1, 8.4, 8.7, 9.0, 9.2, 8.9, 8.6),
      "1312" = c(95, 93, 91, 89, 87, 88, 91, 94, 96, 97, 94, 92),
      "1313" = c(1.0, 1.2, 1.8, 2.5, 2.8, 2.2, 1.5, 1.1, 1.0, 1.4, 1.6, 1.2),
      "1335" = c(0.02, 0.03, 0.05, 0.08, 0.09, 0.06, 0.04, 0.03, 0.02, 0.04, 0.05, 0.03),
      "1339" = c(0.01, 0.02, 0.04, 0.07, 0.08, 0.05, 0.03, 0.02, 0.01, 0.03, 0.04, 0.02),
      "1340" = c(4.0, 5.0, 6.5, 8.0, 9.2, 8.5, 7.0, 6.0, 5.0, 4.5, 5.5, 6.0),
      "1350" = c(0.02, 0.025, 0.035, 0.045, 0.048, 0.04, 0.03, 0.025, 0.02, 0.03, 0.035, 0.025),
      "1433" = c(0.02, 0.03, 0.06, 0.08, 0.095, 0.07, 0.05, 0.04, 0.02, 0.04, 0.05, 0.03),
      "1841" = c(2.5, 3.0, 3.8, 4.5, 4.8, 4.2, 3.6, 3.1, 2.8, 3.4, 3.7, 3.2)
    )
  } else {
    list(
      "1301" = c(8, 11, 16, 20.5, 23.0, 25.5, 22.0, 18.0, 14.0, 10.0, 8.5, 9.0),
      "1302" = c(6.4, 6.1, 5.8, 5.4, 5.1, 9.3, 9.6, 9.8, 6.2, 5.7, 9.2, 5.9),
      "1311" = c(7.4, 6.8, 6.0, 5.2, 4.6, 4.1, 5.0, 5.8, 6.5, 7.1, 6.2, 5.5),
      "1312" = c(80, 74, 66, 58, 51, 45, 55, 63, 70, 76, 67, 60),
      "1313" = c(3.5, 5.0, 6.8, 8.5, 11.0, 9.5, 7.5, 6.0, 4.5, 5.5, 8.0, 6.5),
      "1335" = c(0.25, 0.60, 1.20, 2.40, 3.80, 2.80, 1.50, 0.80, 0.45, 0.90, 2.10, 1.10),
      "1339" = c(0.12, 0.25, 0.40, 0.65, 0.85, 0.60, 0.35, 0.20, 0.15, 0.30, 0.55, 0.28),
      "1340" = c(18, 28, 38, 48, 58, 52, 42, 32, 24, 35, 54, 30),
      "1350" = c(0.08, 0.18, 0.35, 0.60, 0.90, 0.70, 0.45, 0.25, 0.15, 0.30, 0.65, 0.22),
      "1433" = c(0.20, 0.45, 0.75, 1.10, 1.50, 1.20, 0.85, 0.55, 0.35, 0.65, 1.05, 0.50),
      "1841" = c(4.5, 6.2, 8.0, 10.5, 13.0, 11.0, 8.5, 6.8, 5.5, 7.5, 9.8, 7.0)
    )
  }

  bind_rows(lapply(names(vals), function(cd_p) {
    tibble(
      CdStationMesureEauxSurface = cd_station,
      DatePrel = dates_3ans,
      CdParametre = cd_p,
      RsAna = vals[[cd_p]],
      LdAna = 0.01,
      LqAna = 0.05,
      CdRqAna = "1"
    )
  }))
}

analyses_test <- bind_rows(
  series_station("04366000", "bon"),
  series_station("04390001", "degrade")
)

# 3. Étape 1 : Percentiles puis évaluation PAR PARAMÈTRE
percentiles <- f_calculer_percentiles_dce(
  analyses = analyses_test,
  annee_fin = 2026,
  fenetre = 3
)
glimpse(percentiles)

etat_parametres_filtre <- f_evaluer_parametres_physicochimie(
  analyses = analyses_test,
  referentiel_stations = ref_stations_raw,
  annee_fin = 2026,
  fenetre = 3,
  col_refstation_stations = "STATIONS_TEXT",
  nom_seuil = "AM. 25/01/2010"
)

print(etat_parametres_filtre, n = Inf)
dplyr::count(etat_parametres_filtre, CdStationMesureEauxSurface, classe)

# Vérifier l'absence de lignes dupliquées par station x paramètre x percentile
doublons <- etat_parametres_filtre |>
  dplyr::count(CdStationMesureEauxSurface, CdParametre, percentile) |>
  dplyr::filter(n > 1)
print(doublons)

# 4. Étape 2 : AGRÉGATION à partir de l'évaluation par paramètre
etat_global_depuis_param <- f_agreger_etat_physicochimique(etat_parametres_filtre)
print(etat_global_depuis_param)

# 5. Étape 3 : Vérification avec la fonction globale
etat_pc <- f_evaluer_etat_physicochimique(
  analyses = analyses_test,
  referentiel_stations = ref_stations_raw,
  annee_fin = 2026,
  fenetre = 3
)
print(etat_pc$etat_global)
