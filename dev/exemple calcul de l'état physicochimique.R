# ==============================================================================
# Etat physicochimique des stations - workflow complet
# Table d'entrée : analyses_bassin0 (une ligne par résultat d'analyse)
#
# Sorties :
#   - bilan_parametres      : classe de chaque paramètre, station x année
#   - etat_elements         : état par élément de qualité (oxygène, nutriments...)
#   - bilan_global          : état physicochimique de la station (pire élément)
#   - bilan_global_large    : idem, une colonne par année (lecture / carto)
# ==============================================================================


library(dplyr)
library(stringr)
library(lubridate)
library(sf)
library(valorisationQE)
library(purrr)

##### PARAMETRES #####
fenetre <- 1                 # nombre d'années glissantes pour les percentiles
annee_carte<-2026
annees_bilan <- 2022:annee_carte         # NULL = toutes les années disposant d'une fenêtre
# complète ; sinon ex. 2019:2025



support <- "3"               # support Sandre "eau"

# Résultats inférieurs au seuil (CdRqAna) : DCE => LQ / 2.
codes_inf_lq <- c("2", "7","10")

# Qualification Sandre des analyses à écarter (2 = incorrecte)
qualif_exclues <- c("2")

etiquettes_etat <- c("Très bon", "Bon", "Moyen", "Médiocre", "Mauvais")

##### CHARGELENT DONNEES #####
analyses_bassin <- readRDS(
  "~/R_Anthony/Naiades/bdd_locale/analyses_bassin.rds"
)
analyses_Eaux_Vilaine2 <- readRDS("~/R_Anthony/Naiades/bdd_locale/analyses_Eaux_Vilaine2.rds")
ref_stations_aelb <- readRDS("C:/workspace/valorisationQE/dev/ref_stations_aelb.rds")

# on se limite aux analyses produites sur les stations suivies par l'unité
# (tous producteurs confondus) et sur la période considérée
nom_territoire<-"UGVE"
annee_bilan<-c(seq(year(Sys.Date())-5,year(Sys.Date())))
tableau_CdRdd_UG<-data.frame(UG=c("UGVA",
                                  "UGVE",
                                  "UGVO",
                                  "SCDI",
                                  rep("GBO",9),
                                  "EPB"),
                             cdrdd=c("0400003185",
                                     "0400003223",
                                     "0400003224",
                                     "0400003033",
                                     "0400000167",
                                     "0400000168",
                                     "0400000169",
                                     "0400000131",
                                     "0400000132",
                                     "0400000134",
                                     "0400000137",
                                     "0400000161",
                                     "0400000166",
                                     "0400003279"))


cdrdd<-tableau_CdRdd_UG[tableau_CdRdd_UG$UG==nom_territoire,]$cdrdd

# Motif correspondant exactement au code RDD,
# seul ou parmi plusieurs codes séparés par "/"
motif_rdd <- paste0(
  "(^|/)",
  paste(cdrdd, collapse = "|"),
  "($|/)"
)

# Analyses
analyses_Eaux_Vilaine2_bilan <- analyses_Eaux_Vilaine2 %>%
  filter(
    year(DatePrel) %in% annee_bilan,
    str_detect(CdRdd, motif_rdd)
  )

# Analyses
analyses_Eaux_Vilaine2_bilan <- analyses_Eaux_Vilaine2 %>%
  filter(
    year(DatePrel) %in% annee_bilan,
    str_detect(CdRdd, motif_rdd)
  )

analyses_bassin0<-analyses_bassin%>%
  filter(
    year(DatePrel) %in% annee_bilan,
    CdStationMesureEauxSurface %in% analyses_Eaux_Vilaine2_bilan$CdStationMesureEauxSurface,
    CdSupport=="3"
  )

# On supprime les données de pH, températures, O2 dissous et sat O2 réalisées au laboratoire et non sur le terrain
analyses_bassin0 <- analyses_bassin0 |>
  dplyr::filter(
    !(
      CdParametre %in% c("1302", "1301", "1311", "1312") &
        CdInsituAna == 2
    )
  )

# on recode les codes unité des paramètres équivalents à ceux attendus dans le fichier
analyses_bassin0 <- analyses_bassin0 |>
  dplyr::mutate(
    CdUniteMesure = dplyr::case_when(
      CdParametre == "1302" & CdUniteMesure == "0"   ~ "264", # pH
      CdParametre == "1311" & CdUniteMesure == "175" ~ "162", # O2 dissous
      CdParametre == "1313" & CdUniteMesure == "175" ~ "162", # DBO5
      CdParametre == "1335" & CdUniteMesure == "169" ~ "162", # NH4
      CdParametre == "1339" & CdUniteMesure == "171" ~ "162", # NO2
      CdParametre == "1340" & CdUniteMesure == "173" ~ "162", # NO3
      CdParametre == "1350" & CdUniteMesure == "177" ~ "162", # P total
      CdParametre == "1433" & CdUniteMesure == "176" ~ "162", # PO4
      CdParametre == "1841" & CdUniteMesure == "163" ~ "162", # C organique
      TRUE ~ CdUniteMesure
    )
  )



# ------------------------------------------------------------------------------
# 2. Stations à évaluer
# ------------------------------------------------------------------------------

stations <- unique(analyses_bassin0$CdStationMesureEauxSurface)

stations_hors_ref <- setdiff(stations, ref_stations_aelb$STATIONS_TEXT)

if (length(stations_hors_ref) > 0) {
  warning(
    length(stations_hors_ref), " station(s) absente(s) du référentiel AELB, ",
    "non évaluées : ", paste(head(stations_hors_ref, 10), collapse = ", "),
    if (length(stations_hors_ref) > 10) ", ..." else ""
  )
}

stations_evaluees <- intersect(stations, ref_stations_aelb$STATIONS_TEXT)

# ------------------------------------------------------------------------------
# 3. Préparation des analyses
# ------------------------------------------------------------------------------

# Paramètres du référentiel d'évaluation (physicochimie générale)
codes_pc <- referentiel_etat_ecologique |>
  filter(ETAT == "Ecologique", SOUS_ETAT == "PC") |>
  distinct(CdParametre) |>
  pull(CdParametre)

analyses_pc <- analyses_bassin0 |>
  filter(
    CdStationMesureEauxSurface %in% stations_evaluees,
    CdParametre %in% codes_pc,
    CdSupport == support,
    !(CdQualAna %in% qualif_exclues),
    !is.na(RsAna)
  ) |>
  mutate(
    RsAna_brut = RsAna,
    # pour un résultat < LQ, RsAna contient en général la LQ : on utilise LqAna
    # et, à défaut, RsAna
    RsAna = if_else(
      CdRqAna %in% codes_inf_lq,
      coalesce(LqAna, RsAna_brut) / 2,
      RsAna_brut
    )
  )

# Contrôle : analyses en doublon
doublons <- analyses_pc |>
  count(
    DatePrel, CdStationMesureEauxSurface, CdPrelevement, CdParametre,
    CdSupport, CdFractionAnalysee, name = "n"
  ) |>
  filter(n > 1)

if (nrow(doublons) > 0) {
  warning(nrow(doublons), " résultat(s) en doublon (même prélèvement, paramètre, ",
          "support et fraction) : voir l'objet 'doublons'.")
}


# Contrôle : unités des analyses vs unités du référentiel de seuils
unites_ref <- referentiel_etat_ecologique |>
  filter(ETAT == "Ecologique", SOUS_ETAT == "PC") |>
  distinct(CdParametre, UNITE) |>
  rename(CdUniteMesure = UNITE)

controle_unites <- analyses_pc |>
  count(CdParametre, CdUniteMesure, name = "n_analyses") |>
  anti_join(unites_ref, by = c("CdParametre", "CdUniteMesure"))

if (nrow(controle_unites) > 0) {
  warning("Unités différentes de celles du référentiel de seuils : voir ",
          "'controle_unites' (conversion nécessaire avant évaluation).")
  print(controle_unites)
}

# ------------------------------------------------------------------------------
# 4. Années à évaluer
# ------------------------------------------------------------------------------

annees_donnees <- analyses_pc |>
  distinct(annee = year(DatePrel)) |>
  pull(annee) |>
  sort()

if (is.null(annees_bilan)) {
  annees_bilan <- annees_donnees[annees_donnees >= min(annees_donnees) + fenetre - 1]
}

# ------------------------------------------------------------------------------
# 5. Référentiel stations adapté (une seule fois pour toutes les années)
# ------------------------------------------------------------------------------

ref_adapte <- f_adapter_referentiel_stations(
  ref_stations_aelb,
  stations = stations_evaluees
)

# Combinaisons station x paramètre sans jeu de seuils (hors paramètres écartés)
ref_adapte |>
  filter(is.na(SPECIFICITE), !exclu) |>
  count(CdParametre, percentile)

# ------------------------------------------------------------------------------
# 6. Evaluation année par année
# ------------------------------------------------------------------------------

bilan <- purrr::map(
  annees_bilan,
  \(a) f_evaluer_etat_physicochimique(
    analyses = analyses_pc,
    referentiel_stations = ref_adapte,
    annee_fin = a,
    fenetre = fenetre,
    stations = stations_evaluees
  )
) |>
  purrr::set_names(annees_bilan)

# ------------------------------------------------------------------------------
# 7. Bilan par paramètre
# ------------------------------------------------------------------------------

# Nombre de mesures dans la fenêtre de chaque évaluation
n_mesures <- map_dfr(
  annees_bilan,
  \(a) analyses_pc |>
    filter(year(DatePrel) >= a - fenetre + 1, year(DatePrel) <= a) |>
    count(CdStationMesureEauxSurface, CdParametre, name = "n_mesures") |>
    mutate(annee_fin = a)
)

bilan_parametres <- map_dfr(bilan, "parametres", .id = "annee_fin") |>
  mutate(annee_fin = as.integer(annee_fin)) |>
  left_join(
    n_mesures,
    by = c("annee_fin", "CdStationMesureEauxSurface", "CdParametre")
  )

# Contrôle : une seule ligne par station x année x paramètre x percentile
bilan_parametres |>
  count(annee_fin, CdStationMesureEauxSurface, CdParametre, percentile) |>
  filter(n > 1)

bilan_parametres_lisible <- bilan_parametres |>
  mutate(etat = etiquettes_etat[score]) |>
  select(
    annee_fin, CdStationMesureEauxSurface, ELEMENT_QUALITE, PARAMETRE,
    percentile, valeur, n_mesures, SPECIFICITE, etat, score, motif_exclusion
  ) |>
  arrange(CdStationMesureEauxSurface, annee_fin, ELEMENT_QUALITE, PARAMETRE)

# ------------------------------------------------------------------------------
# 8. Bilan par élément de qualité (pire paramètre de chaque élément)
#    Remarque : l'acidification prend la pire classe entre pH min et pH max.
# ------------------------------------------------------------------------------

etat_elements <- bilan_parametres |>
  filter(!is.na(score)) |>
  group_by(annee_fin, CdStationMesureEauxSurface, ELEMENT_QUALITE) |>
  summarise(
    score_element = max(score),
    parametres_declassants = paste(
      unique(PARAMETRE[score == max(score)]),
      collapse = " ; "
    ),
    .groups = "drop"
  ) |>
  mutate(etat_element = etiquettes_etat[score_element])

# ------------------------------------------------------------------------------
# 9. Etat physicochimique de la station (pire élément)
# ------------------------------------------------------------------------------

bilan_global <- map_dfr(bilan, "etat_global", .id = "annee_fin") |>
  mutate(annee_fin = as.integer(annee_fin)) |>
  left_join(
    bilan_parametres |>
      filter(!is.na(score)) |>
      group_by(annee_fin, CdStationMesureEauxSurface) |>
      summarise(
        n_parametres = n_distinct(CdParametre),
        parametres_declassants = paste(
          unique(PARAMETRE[score == max(score)]),
          collapse = " ; "
        ),
        .groups = "drop"
      ),
    by = c("annee_fin", "CdStationMesureEauxSurface")
  ) |>
  arrange(CdStationMesureEauxSurface, annee_fin)

bilan_global_large <- bilan_global |>
  select(CdStationMesureEauxSurface, annee_fin, etat_physicochimique) |>
  tidyr::pivot_wider(names_from = annee_fin, values_from = etat_physicochimique)

# Stations sans aucun résultat
setdiff(stations_evaluees, bilan_global$CdStationMesureEauxSurface)

# Synthèse
count(bilan_global, annee_fin, etat_physicochimique)

##### Carte des qualités écologique aux stations #####
# chargement des couches geogwilen
config <- yaml::read_yaml(
  "C:/workspace/gwilenalim/yaml/config.yml"
)

con <- DBI::dbConnect(
  RPostgres::Postgres(),
  host = config$host,
  port = config$port,
  user = config$user,
  password = config$password,
  dbname = config$dbname
)

# Stations du réseau de suivi qualité
stations_sf <- sf::st_read(
  con,
  query = "
      SELECT *
      FROM r640_stations_suivis.v_stations_suivi_qualite
    "
)

if(nom_territoire == "EPB"){
  territoire <- sf::st_read(shp_EPB)
}else
{# Stations du réseau de suivi qualité
  territoire <- sf::st_read(
    con,
    query = paste0("
    SELECT *
    FROM r300_territoire_sage.operateurs_bv
    WHERE sigle = '",nom_territoire,"'
  ")
  )}

# chargement des couches depuis LIBRESQE
# Charger la configuration
config2 <- yaml::read_yaml("C:\\workspace\\LibreSQEApp\\yaml\\config.yml")

con2 <- DBI::dbConnect(
  RPostgres::Postgres(),
  host = config2$host,
  port = config2$port,
  user = config2$user,
  password = config2$password,
  dbname = config2$dbname
)

stations_sf <- sf::st_read(
  con2,
  query = "
      SELECT *
      FROM refer.tr_stationmesure_stm
    "
)

stations_sf <- stations_sf |>
  sf::st_drop_geometry() |>
  dplyr::filter(
    !is.na(stm_x),
    !is.na(stm_y)
  ) |>
  sf::st_as_sf(
    coords = c("stm_x", "stm_y"),
    crs = 2154,
    remove = FALSE
  )

# découpage du territoire et ajout d'une station en frontière de territoire pour UGVA
if(nom_territoire=="UGVA")
{stations_sf_hors_UGVA<-stations_sf[stations_sf$stm_cdstationmesureauxsurface=="04377004",]}
stations_sf<-stations_sf[territoire,]
if(nom_territoire=="UGVA"){stations_sf<-bind_rows(stations_sf, stations_sf_hors_UGVA)}

stations_sf$CdStationMesureEauxSurface<-stations_sf$stm_cdstationmesureauxsurface

fond_carte<-f_fond_de_carte(territoire, zoom=9)

data_carte<-bilan_global%>%subset(annee_fin==annee_carte)

# cartographie
f_cartographie_classes(fond_carte=fond_carte,
                              shp_staq=stations_sf,
                              data_carte=data_carte,
                              col_stations=c("stm_cdstationmesureauxsurface",
                                             "CdStationMesureEauxSurface"),
                              col_valeurs="etat_physicochimique",
                              titre="Qualité écologique au niveau des stations suivies",
                              sous_titre=paste0("Bilan année ",
                                                annee_carte),
                              pts_size=6,
                              text_size=6,
                              nom_legende="classe")

# Heatmap de l'évolution du bon état par paramètre et année

f_heatmap_bon_etat(
  data = bilan_parametres,
  col_annee = "annee_fin",
  col_parametre = "PARAMETRE",
  col_classe = "classe",
  exclure_non_exclus = FALSE,
  inclure_na_denominateur = TRUE,
  afficher_texte = TRUE,
  afficher_effectifs = TRUE,
  nb_decimales = 0,
  titre = "Part d'état Bon ou Très bon par paramètre et par année",
  sous_titre = "Toutes lignes de bilan_parametres (sans filtrage)"
)

