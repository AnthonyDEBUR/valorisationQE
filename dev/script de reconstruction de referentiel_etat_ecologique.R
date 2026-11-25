# Construction de data/referentiel_etat_ecologique.rda
# Restreint à NOM_SEUIL = "AM. 25/01/2010"
# Sources attendues dans data-raw/ :
#   - evaluation_etat_ecologique.xlsx, onglet PARAMETRES_DCE
#   - base_seuils.csv, séparateur ;, décimales françaises

packages_requis <- c("dplyr", "readr", "readxl", "stringr", "tibble", "usethis")
manquants <- packages_requis[!vapply(packages_requis, requireNamespace, logical(1), quietly = TRUE)]
if (length(manquants) > 0L) {
  stop(
    "Packages requis manquants : ", paste(manquants, collapse = ", "),
    ". Installez-les avant d'exécuter ce script.",
    call. = FALSE
  )
}

nom_seuil_cible <- "AM. 25/01/2010"

fichier_parametres <- file.path("data-raw", "evaluation_etat_ecologique.xlsx")
fichier_seuils <- file.path("data-raw", "base_seuils.csv")

fichiers_absents <- c(fichier_parametres, fichier_seuils)[
  !file.exists(c(fichier_parametres, fichier_seuils))
]
if (length(fichiers_absents) > 0L) {
  stop(
    "Fichier(s) source absent(s) : ", paste(fichiers_absents, collapse = ", "),
    call. = FALSE
  )
}

nettoyer_texte <- function(x) {
  x <- stringr::str_squish(as.character(x))
  dplyr::na_if(x, "")
}

# 1. Table décrivant les paramètres et les conditions d'applicabilité ----------
parametres <- readxl::read_excel(
  path = fichier_parametres,
  sheet = "PARAMETRES_DCE",
  col_types = "text",
  na = c("", "NA")
) |>
  dplyr::mutate(dplyr::across(dplyr::everything(), nettoyer_texte)) |>
  dplyr::mutate(
    CdParametre = as.character(.data$CdParametre),
    percentile = as.character(.data$percentile),
    specificites = as.character(.data$specificites)
  ) |>
  dplyr::filter(
    !is.na(.data$id),
    !is.na(.data$CdParametre),
    !is.na(.data$specificites),
    !is.na(.data$percentile)
  ) |>
  dplyr::distinct()

colonnes_parametres <- c(
  "id", "ETAT", "SOUS_ETAT", "ELEMENT_QUALITE", "PARAMETRE",
  "CdParametre", "Type_exception", "Valeur_exception",
  "specificites", "percentile", "commentaire"
)
colonnes_absentes <- setdiff(colonnes_parametres, names(parametres))
if (length(colonnes_absentes) > 0L) {
  stop(
    "Colonnes absentes de PARAMETRES_DCE : ",
    paste(colonnes_absentes, collapse = ", "),
    call. = FALSE
  )
}

ids_non_uniques <- parametres |>
  dplyr::count(.data$id, name = "n") |>
  dplyr::filter(.data$n != 1L)
if (nrow(ids_non_uniques) > 0L) {
  stop(
    "La colonne id de PARAMETRES_DCE n'est pas unique : ",
    paste(ids_non_uniques$id, collapse = ", "),
    call. = FALSE
  )
}

compter_conditions <- function(x) {
  ifelse(is.na(x), 0L, stringr::str_count(x, "[,;]") + 1L)
}
incoherences_conditions <- parametres |>
  dplyr::mutate(
    n_types = compter_conditions(.data$Type_exception),
    n_valeurs = compter_conditions(.data$Valeur_exception)
  ) |>
  dplyr::filter(.data$n_types != .data$n_valeurs)
if (nrow(incoherences_conditions) > 0L) {
  stop(
    "Type_exception et Valeur_exception n'ont pas le même nombre d'éléments ",
    "pour les id : ", paste(incoherences_conditions$id, collapse = ", "),
    call. = FALSE
  )
}

# 2. Table des seuils (filtrée sur AM. 25/01/2010) -----------------------------
seuils <- readr::read_delim(
  file = fichier_seuils,
  delim = ";",
  locale = readr::locale(decimal_mark = ",", encoding = "UTF-8"),
  na = c("", "NA"),
  col_types = readr::cols(.default = readr::col_character()),
  trim_ws = TRUE,
  show_col_types = FALSE,
  name_repair = "unique"
) |>
  dplyr::mutate(dplyr::across(dplyr::everything(), nettoyer_texte))

colonnes_seuils <- c(
  "NOM", "SUPPORT", "FRACTION", "PARAMETRE", "UNITE",
  "SEUILMIN", "SEUILMAX", "CLASSE", "NOM_SEUIL", "TYPE",
  "TYPE_BORNE", "SPECIFICITE"
)
colonnes_absentes <- setdiff(colonnes_seuils, names(seuils))
if (length(colonnes_absentes) > 0L) {
  stop(
    "Colonnes absentes de base_seuils.csv : ",
    paste(colonnes_absentes, collapse = ", "),
    call. = FALSE
  )
}

convertir_borne <- function(x) {
  x <- trimws(as.character(x))
  res <- rep(NA_real_, length(x))

  idx_inf_neg <- x %in% c("-Inf", "-inf")
  idx_inf_pos <- x %in% c("Inf", "+Inf", "inf", "+inf")

  res[idx_inf_neg] <- -Inf
  res[idx_inf_pos] <- Inf

  idx_num <- !(idx_inf_neg | idx_inf_pos | is.na(x))
  res[idx_num] <- as.numeric(
    gsub(",", ".", x[idx_num], fixed = TRUE)
  )

  res
}

seuils <- seuils |>
  dplyr::transmute(
    ligne_source_seuil = dplyr::row_number(),
    NOM = .data$NOM,
    SUPPORT = .data$SUPPORT,
    FRACTION = .data$FRACTION,
    CdParametre = as.character(.data$PARAMETRE),
    UNITE = .data$UNITE,
    seuil_min = convertir_borne(.data$SEUILMIN),
    seuil_max = convertir_borne(.data$SEUILMAX),
    CLASSE = stringr::str_to_upper(.data$CLASSE),
    NOM_SEUIL = .data$NOM_SEUIL,
    TYPE = .data$TYPE,
    TYPE_BORNE = .data$TYPE_BORNE,
    SPECIFICITE = .data$SPECIFICITE
  ) |>
  dplyr::filter(
    .data$NOM_SEUIL == nom_seuil_cible,
    !is.na(.data$CdParametre),
    !is.na(.data$SPECIFICITE),
    !is.na(.data$seuil_min),
    !is.na(.data$seuil_max)
  ) |>
  dplyr::distinct(
    .data$NOM, .data$SUPPORT, .data$FRACTION, .data$CdParametre,
    .data$UNITE, .data$seuil_min, .data$seuil_max, .data$CLASSE,
    .data$NOM_SEUIL, .data$TYPE, .data$TYPE_BORNE, .data$SPECIFICITE,
    .keep_all = TRUE
  )

if (nrow(seuils) == 0L) {
  stop(
    "Aucun seuil trouvé dans base_seuils.csv pour NOM_SEUIL = '", nom_seuil_cible, "'.",
    call. = FALSE
  )
}

# Remise en ordre des bornes ---------------------------------------------------
seuils <- seuils |>
  dplyr::mutate(
    borne_min_source = .data$seuil_min,
    borne_max_source = .data$seuil_max,
    seuil_min = pmin(.data$borne_min_source, .data$borne_max_source, na.rm = TRUE),
    seuil_max = pmax(.data$borne_min_source, .data$borne_max_source, na.rm = TRUE),
    bornes_inversees = .data$borne_min_source > .data$borne_max_source
  )

lignes_inversees <- seuils |>
  dplyr::filter(.data$bornes_inversees)

if (nrow(lignes_inversees) > 0L) {
  warning(
    nrow(lignes_inversees),
    " ligne(s) présentent des bornes inversées dans base_seuils.csv. ",
    "Les bornes ont été remises automatiquement dans l'ordre.",
    call. = FALSE
  )

  print(
    lignes_inversees |>
      dplyr::select(
        NOM, CdParametre, SPECIFICITE,
        borne_min_source, borne_max_source,
        seuil_min, seuil_max, NOM_SEUIL
      ),
    n = Inf
  )
}

bornes_invalides <- seuils |>
  dplyr::filter(.data$seuil_min > .data$seuil_max)

if (nrow(bornes_invalides) > 0L) {
  print(
    bornes_invalides |>
      dplyr::select(
        NOM, CdParametre, SPECIFICITE,
        seuil_min, seuil_max, NOM_SEUIL
      ),
    n = Inf
  )

  stop(
    nrow(bornes_invalides),
    " ligne(s) présentent encore une borne minimale strictement supérieure à la borne maximale.",
    call. = FALSE
  )
}

types_borne_inconnus <- setdiff(
  unique(stats::na.omit(seuils$TYPE_BORNE)),
  c("BORNE_INF_EXCLUE", "BORNE_INF_INCLUE")
)
if (length(types_borne_inconnus) > 0L) {
  stop(
    "TYPE_BORNE inconnu(s) : ", paste(types_borne_inconnus, collapse = ", "),
    call. = FALSE
  )
}

# 3. Jointure restreinte aux règles couvertes par AM. 25/01/2010 ---------------
regles_hors_arrete <- parametres |>
  dplyr::anti_join(
    seuils,
    by = c("CdParametre" = "CdParametre", "specificites" = "SPECIFICITE")
  )

if (nrow(regles_hors_arrete) > 0L) {
  message(
    nrow(regles_hors_arrete),
    " règle(s) de PARAMETRES_DCE ignorée(s) car absente(s) de '", nom_seuil_cible, "' : ",
    paste(regles_hors_arrete$id, collapse = ", ")
  )
}

referentiel_etat_ecologique <- parametres |>
  dplyr::inner_join(
    seuils,
    by = c(
      "CdParametre" = "CdParametre",
      "specificites" = "SPECIFICITE"
    ),
    relationship = "many-to-many"
  )

if (nrow(referentiel_etat_ecologique) == 0L) {
  stop(
    "Aucune correspondance entre PARAMETRES_DCE et base_seuils.csv pour '",
    nom_seuil_cible, "'.",
    call. = FALSE
  )
}

referentiel_etat_ecologique <- referentiel_etat_ecologique |>
  dplyr::mutate(
    SPECIFICITE = .data$specificites,
    SEUILMIN = .data$seuil_min,
    SEUILMAX = .data$seuil_max,
    classe = dplyr::recode(
      .data$CLASSE,
      "TRES BON" = "Très bon",
      "TRÈS BON" = "Très bon",
      "BON" = "Bon",
      "MOYEN" = "Moyen",
      "MEDIOCRE" = "Médiocre",
      "MÉDIOCRE" = "Médiocre",
      "MAUVAIS" = "Mauvais",
      .default = NA_character_
    ),
    classe = factor(
      .data$classe,
      levels = c("Très bon", "Bon", "Moyen", "Médiocre", "Mauvais"),
      ordered = TRUE
    ),
    score = dplyr::case_match(
      as.character(.data$classe),
      "Très bon" ~ 1L,
      "Bon" ~ 2L,
      "Moyen" ~ 3L,
      "Médiocre" ~ 4L,
      "Mauvais" ~ 5L,
      .default = NA_integer_
    )
  ) |>
  dplyr::select(
    .data$CdParametre,
    .data$NOM,
    .data$SOUS_ETAT,
    .data$percentile,
    .data$id,
    .data$ETAT,
    .data$ELEMENT_QUALITE,
    .data$PARAMETRE,
    .data$Type_exception,
    .data$Valeur_exception,
    .data$specificites,
    .data$commentaire,
    ligne_source_seuil = .data$ligne_source_seuil,
    .data$SUPPORT,
    .data$FRACTION,
    .data$UNITE,
    .data$SEUILMIN,
    .data$SEUILMAX,
    .data$CLASSE,
    .data$NOM_SEUIL,
    .data$TYPE,
    .data$TYPE_BORNE,
    .data$SPECIFICITE,
    .data$seuil_min,
    .data$seuil_max,
    .data$classe,
    .data$score
  ) |>
  dplyr::arrange(
    .data$ETAT,
    .data$SOUS_ETAT,
    .data$CdParametre,
    .data$percentile,
    .data$SPECIFICITE,
    .data$NOM_SEUIL,
    .data$score,
    .data$seuil_min
  )

# 4. Contrôles métier finaux ---------------------------------------------------
contradictions <- referentiel_etat_ecologique |>
  dplyr::distinct(
    .data$CdParametre, .data$percentile,
    .data$Type_exception, .data$Valeur_exception,
    .data$SPECIFICITE
  ) |>
  dplyr::group_by(
    .data$CdParametre, .data$percentile,
    .data$Type_exception, .data$Valeur_exception
  ) |>
  dplyr::summarise(
    n_specificites = dplyr::n_distinct(.data$SPECIFICITE),
    specificites = paste(sort(unique(.data$SPECIFICITE)), collapse = " / "),
    .groups = "drop"
  ) |>
  dplyr::filter(.data$n_specificites > 1L)

if (nrow(contradictions) > 0L) {
  stop(
    "Le référentiel reconstruit contient des règles contradictoires :\n",
    paste0(
      "  paramètre=", contradictions$CdParametre,
      ", percentile=", contradictions$percentile,
      ", condition=", contradictions$Type_exception,
      ", valeur=", contradictions$Valeur_exception,
      ", spécificités=", contradictions$specificites,
      collapse = "\n"
    ),
    call. = FALSE
  )
}

doublons_seuils <- referentiel_etat_ecologique |>
  dplyr::count(
    .data$id, .data$NOM_SEUIL, .data$TYPE,
    .data$SPECIFICITE, .data$seuil_min, .data$seuil_max,
    .data$TYPE_BORNE, .data$classe,
    name = "n"
  ) |>
  dplyr::filter(.data$n > 1L)
if (nrow(doublons_seuils) > 0L) {
  stop(
    nrow(doublons_seuils),
    " doublon(s) de seuils subsistent après reconstruction.",
    call. = FALSE
  )
}

controle_ph <- referentiel_etat_ecologique |>
  dplyr::filter(.data$CdParametre == "1302") |>
  dplyr::distinct(
    .data$percentile,
    .data$Type_exception,
    .data$Valeur_exception,
    .data$SPECIFICITE
  )

message(
  "Règles pH détectées : ",
  nrow(controle_ph)
)
print(controle_ph, n = Inf)

# 5. Sauvegarde comme donnée du package ---------------------------------------
usethis::use_data(
  referentiel_etat_ecologique,
  overwrite = TRUE,
  compress = "xz"
)

message(
  "referentiel_etat_ecologique créé (NOM_SEUIL = '", nom_seuil_cible, "') : ",
  nrow(referentiel_etat_ecologique), " lignes, ",
  ncol(referentiel_etat_ecologique), " colonnes, ",
  dplyr::n_distinct(referentiel_etat_ecologique$id), " règles."
)
