# data-raw/prepare_referentiel_etat_ecologique.R

library(dplyr)
library(readr)
library(readxl)
library(stringr)
library(tidyr)
library(usethis)

# =============================================================================
# Fonctions utilitaires
# =============================================================================

normaliser_classe <- function(x) {

  x <- stringr::str_to_upper(x)

  dplyr::case_when(
    x == "TRES BON"  ~ "Très bon",
    x == "BON"       ~ "Bon",
    x == "MOYEN"     ~ "Moyen",
    x == "MEDIOCRE"  ~ "Médiocre",
    x == "MAUVAIS"   ~ "Mauvais",
    TRUE             ~ x
  )

}

convertir_bornes <- function(x) {

  x <- as.character(x)

  dplyr::case_when(
    x %in% c("-Inf", "-INF") ~ -Inf,
    x %in% c("Inf", "INF")   ~ Inf,
    TRUE ~ suppressWarnings(
      as.numeric(
        stringr::str_replace_all(x, ",", ".")
      )
    )
  )

}

# =============================================================================
# Lecture des seuils
# =============================================================================

base_seuils <-
  readr::read_delim(
    file = "data-raw/base_seuils.csv",
    delim = ";",
    locale = locale(decimal_mark = ","),
    show_col_types = FALSE
  ) %>%
  select(-matches("^Unnamed")) %>%
  mutate(
    PARAMETRE   = as.character(PARAMETRE),
    SUPPORT     = as.character(SUPPORT),
    FRACTION    = as.character(FRACTION),
    UNITE       = as.character(UNITE),
    SPECIFICITE = as.character(SPECIFICITE),

    seuil_min = convertir_bornes(SEUILMIN),
    seuil_max = convertir_bornes(SEUILMAX),

    classe = normaliser_classe(CLASSE),

    score = dplyr::case_when(
      classe == "Très bon" ~ 1L,
      classe == "Bon"      ~ 2L,
      classe == "Moyen"    ~ 3L,
      classe == "Médiocre" ~ 4L,
      classe == "Mauvais"  ~ 5L,
      TRUE                 ~ NA_integer_
    )
  )

# =============================================================================
# Lecture de la table d'évaluation écologique
# =============================================================================

parametres_etat_ecologique <-
  readxl::read_excel(
    "data-raw/evaluation_etat_ecologique.xlsx"
  ) %>%
  mutate(
    CdParametre = as.character(CdParametre)
  )

# =============================================================================
# Harmonisation des percentiles
# =============================================================================

parametres_etat_ecologique <-
  parametres_etat_ecologique %>%
  mutate(
    percentile = stringr::str_to_upper(percentile),

    percentile = dplyr::case_when(
      percentile %in% c("P10", "10", "0.1", "0,1") ~ "P10",
      percentile %in% c("P90", "90", "0.9", "0,9") ~ "P90",
      TRUE                                          ~ percentile
    )
  )

# =============================================================================
# Fusion avec les seuils DCE
# =============================================================================

referentiel_etat_ecologique <-
  parametres_etat_ecologique %>%
  left_join(
    base_seuils %>%
      filter(TYPE == "DCE"),
    by = c(
      "CdParametre" = "PARAMETRE"
    )
  ) %>%
  relocate(
    CdParametre,
    NOM,
    SOUS_ETAT,
    percentile
  )

# =============================================================================
# Contrôles qualité
# =============================================================================

parametres_sans_seuil <-
  parametres_etat_ecologique %>%
  anti_join(
    base_seuils %>%
      filter(TYPE == "DCE"),
    by = c(
      "CdParametre" = "PARAMETRE"
    )
  )

if (nrow(parametres_sans_seuil) > 0) {

  warning(
    nrow(parametres_sans_seuil),
    " paramètres d'évaluation ne possèdent aucun seuil DCE."
  )

}

# =============================================================================
# Compléments pratiques
# =============================================================================

referentiel_etat_ecologique <-
  referentiel_etat_ecologique %>%
  mutate(
    classe = factor(
      classe,
      levels = c(
        "Très bon",
        "Bon",
        "Moyen",
        "Médiocre",
        "Mauvais"
      ),
      ordered = TRUE
    )
  )

# =============================================================================
# Sauvegarde
# =============================================================================

usethis::use_data(
  base_seuils,
  parametres_etat_ecologique,
  referentiel_etat_ecologique,
  overwrite = TRUE,
  compress = "xz"
)
