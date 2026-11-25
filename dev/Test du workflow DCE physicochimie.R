# ================================================================
# VALIDATION DU WORKFLOW DCE PHYSICOCHIMIE
# ================================================================
# Objectif :
# - vérifier la cohérence du référentiel
# - vérifier la résolution des spécificités
# - vérifier les exclusions métier
# - tester le calcul complet des états physicochimiques
# ================================================================

library(dplyr)
library(tidyr)
library(valorisationQE)

ref_stations_aelb <- readRDS("C:/workspace/valorisationQE/dev/ref_stations_aelb.rds")

cat("\n=============================\n")
cat("CONTROLE DU REFERENTIEL\n")
cat("=============================\n")

stopifnot(sum(is.na(referentiel_etat_ecologique$seuil_min)) == 0)
stopifnot(sum(is.na(referentiel_etat_ecologique$seuil_max)) == 0)

contradictions <- referentiel_etat_ecologique |>
  distinct(
    CdParametre,
    percentile,
    Type_exception,
    Valeur_exception,
    SPECIFICITE
  ) |>
  count(
    CdParametre,
    percentile,
    Type_exception,
    Valeur_exception
  ) |>
  filter(n > 1)

stopifnot(nrow(contradictions) == 0)

message("OK : référentiel cohérent")

# ================================================================
# TESTS DE SPECIFICITES
# ================================================================

station_test <- ref_stations_aelb |>
  slice(1)

res_standard <- f_adapter_referentiel_stations(
  station_test,
  referentiel = referentiel_etat_ecologique
)

stopifnot(!any(res_standard$specificite_ambigue))
message("OK : station standard")

station_o2 <- station_test
station_o2$EXCEPT_O2 <- "oui"

res_o2 <- f_adapter_referentiel_stations(
  station_o2,
  referentiel = referentiel_etat_ecologique
)

stopifnot(
  all(
    res_o2 |>
      filter(CdParametre %in% c("1311", "1312")) |>
      pull(SPECIFICITE) == "PAUVRE_O2"
  )
)
message("OK : O2 pauvre")

station_acide <- station_test
station_acide$EXCEPT_ACID <- "oui"

res_acide <- f_adapter_referentiel_stations(
  station_acide,
  referentiel = referentiel_etat_ecologique
)

stopifnot(
  all(
    res_acide |>
      filter(CdParametre == "1302") |>
      pull(SPECIFICITE) == "ACIDE"
  )
)
message("OK : station acide")

station_froide <- station_test
station_froide$EXCEPT_FROID <- "oui"

res_froide <- f_adapter_referentiel_stations(
  station_froide,
  referentiel = referentiel_etat_ecologique
)

stopifnot(any(res_froide$SPECIFICITE == "FROID"))
message("OK : station froide")

station_tourbe <- station_test
station_tourbe$EXCEPT_TOURB <- "oui"

res_tourbe <- f_adapter_referentiel_stations(
  station_tourbe,
  referentiel = referentiel_etat_ecologique
)

stopifnot(
  all(
    res_tourbe |>
      filter(CdParametre == "1841") |>
      pull(exclu)
  )
)
message("OK : station tourbière")

station_mo <- station_test
station_mo$EXCEPT_MO <- "oui"

res_mo <- f_adapter_referentiel_stations(
  station_mo,
  referentiel = referentiel_etat_ecologique
)

stopifnot(
  all(
    res_mo |>
      filter(CdParametre == "1841") |>
      pull(exclu)
  )
)
message("OK : station riche en MO")

station_chaude <- station_test
station_chaude$EXCEPT_CHAUD <- "oui"

res_chaude <- f_adapter_referentiel_stations(
  station_chaude,
  referentiel = referentiel_etat_ecologique
)

stopifnot(
  all(
    res_chaude |>
      filter(CdParametre == "1301") |>
      pull(exclu)
  )
)
message("OK : station chaude")

station_mixte <- station_test
station_mixte$DOMAINE <- "Salmonicole"
station_mixte$EXCEPT_O2 <- "oui"
station_mixte$EXCEPT_ACID <- "oui"
station_mixte$EXCEPT_FROID <- "oui"

res_mixte <- f_adapter_referentiel_stations(
  station_mixte,
  referentiel = referentiel_etat_ecologique
)

stopifnot(!any(res_mixte$specificite_ambigue))
stopifnot("PAUVRE_O2" %in% res_mixte$SPECIFICITE)
stopifnot("ACIDE" %in% res_mixte$SPECIFICITE)
stopifnot("FROID" %in% res_mixte$SPECIFICITE)
stopifnot("SALMONICOLE" %in% res_mixte$SPECIFICITE)

message("OK : station mixte")

# ================================================================
# TEST MASSIF AELB
# ================================================================

specifs_aelb <- f_adapter_referentiel_stations(
  referentiel_stations = ref_stations_aelb,
  referentiel = referentiel_etat_ecologique
)

stopifnot(sum(specifs_aelb$specificite_ambigue) == 0)

non_resolus <- specifs_aelb |>
  filter(is.na(SPECIFICITE), !exclu)

stopifnot(nrow(non_resolus) == 0)

message("OK : résolution complète des spécificités")

# ================================================================
# TEST DU CALCUL DES PERCENTILES
# ================================================================

if (exists("analyses_test")) {

  percentiles <- f_calculer_percentiles_dce(
    analyses = analyses_test,
    annee_fin = 2026,
    fenetre = 3
  )

  stopifnot(nrow(percentiles) > 0)

  message("OK : calcul des percentiles")

  evaluation <- f_evaluer_parametres_physicochimie(
    analyses = analyses_test,
    referentiel_stations = ref_stations_aelb,
    annee_fin = 2026
  )

  stopifnot(nrow(evaluation) > 0)

  message("OK : évaluation physicochimique")

  non_classes <- evaluation |>
    filter(
      is.na(classe),
      !exclu
    )

  if (nrow(non_classes) > 0) {
    warning(
      nrow(non_classes),
      " évaluations sans classe."
    )
  }

  cat("\n=============================\n")
  cat("STATISTIQUES FINALES\n")
  cat("=============================\n")

  print(
    evaluation |>
      count(classe, sort = TRUE)
  )

  cat(
    "\nNombre de stations évaluées : ",
    n_distinct(evaluation$CdStationMesureEauxSurface),
    "\n"
  )

  cat(
    "Nombre d'évaluations : ",
    nrow(evaluation),
    "\n"
  )
}

cat("\n✅ WORKFLOW VALIDE\n")
