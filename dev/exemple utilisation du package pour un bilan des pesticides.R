# exemple utilisation package pour les données pesticides

library(dplyr)
library(stringr)
library(lubridate)
library(sf)
library(valorisationQE)

analyses_bassin <- readRDS("~/R_Anthony/Naiades/bdd_locale/analyses_bassin.rds")
analyses_Eaux_Vilaine2 <- readRDS("~/R_Anthony/Naiades/bdd_locale/analyses_Eaux_Vilaine2.rds")


# on se limite aux analyses produites sur les stations suivies par l'unité
# (tous producteurs confondus) et sur la période considérée
nom_territoire<-"UGVO"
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


str(tableau_CdRdd_UG)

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

analyses_bassin0 <- f_convert_ngl_to_microgl(analyses_bassin0)

# chargement de la liste des pesticides depuis pestibase
base_pesticides<-importe_ref_pestibase()
liste_pesticides <- base_pesticides[["liste_pesticides_et_metab_pertinents"]]


# Calcul des sommes de pesticides et métabolites par station

# --------------------------------------------------
# 2. Préparation des données
# --------------------------------------------------

analyses_pesticides <- analyses_bassin0 |>
  mutate(
    annee = lubridate::year(DatePrel)
  ) |>
  filter(
    CdParametre %in% liste_pesticides$SA_CodeSANDRE
  )



# --------------------------------------------------
# 3. Calcul des sommes par station et année
# --------------------------------------------------

somme_pesticides <- valorisationQE::calcule_somme_pesticides(
  data = analyses_pesticides,
  liste_pesticides = as.character(liste_pesticides$SA_CodeSANDRE),
  resultat_seul = TRUE
)

# on retient les max de pesticides par station et année
somme_pesticides_annuelle <- somme_pesticides |>
  mutate(
    annee = lubridate::year(DatePrel)
  ) |>
  group_by(
    CdStationMesureEauxSurface,
    annee
  ) |>
  dplyr::summarise(
    max_pesticides = max(
      RsAna,
      na.rm = TRUE
    ),
    n_prelevements = dplyr::n(),
    .groups = "drop"
  )


somme_pesticides_sur_periode <- somme_pesticides |>
  mutate(
    annee = lubridate::year(DatePrel)
  ) |>
  group_by(
    CdStationMesureEauxSurface

  ) |>
  dplyr::summarise(
    max_pesticides = max(
      RsAna,
      na.rm = TRUE
    ),
    n_prelevements = dplyr::n(),
    .groups = "drop"
  )

##### Carte des max de pesticides #####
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


if(nom_territoire=="UGVA")
  {stations_sf_hors_UGVA<-stations_sf[stations_sf$stm_cdstationmesureauxsurface=="04377004",]}

stations_sf<-stations_sf[territoire,]

if(nom_territoire=="UGVA"){stations_sf<-bind_rows(stations_sf, stations_sf_hors_UGVA)}

stations_sf$CdStationMesureEauxSurface<-stations_sf$stm_cdstationmesureauxsurface

fond_carte<-f_fond_de_carte(territoire, zoom=9)


f_cartographie_concentrations(fond_carte=fond_carte,
                              shp_staq=stations_sf,
                              data_carte=somme_pesticides_sur_periode,
                              col_stations=c("stm_cdstationmesureauxsurface",
                                             "CdStationMesureEauxSurface"),
                              col_valeurs="max_pesticides",
                               titre="Maximum de pesticides et métabolites pertinents mesurés",
                              sous_titre=paste0("Bilan année ",
                                                min(annee_bilan),
                                                ifelse(length(annee_bilan)>1,
                                                       paste0(" à ",max(annee_bilan)))),
                              breaks=c(0, 0.5, 5, Inf),
                              values = c("cyan", "yellow", "red"),
                              pts_size=6,
                              text_size=6,
                              unite="µg/L",
                              nom_legende="Concentrations",
                              nb_decimal_text=1)


##### graph répartition des différentes classes de pesticides par année #####

g <- f_graph_repartition_somme_pesticides(
data = somme_pesticides,
breaks = c(0, 0.5, 5, Inf),
labels = c(
  "< 0,5 µg/L",
  "0,5 à 5 µg/L",
  "> 5 µg/L"
),
colors = c(
  "cyan",
  "yellow",
  "red"
)
)

g



##### Graph des quantifications par substance individuelle #####

library(tools4DCE)

liste_pesticides <- base_pesticides[["liste_pesticides"]]

analyses_pesticides_complet<-analyses_bassin0 |>
  mutate(
    annee = lubridate::year(DatePrel)
  ) |>
  filter(
    CdParametre %in% liste_pesticides$SA_CodeSANDRE
  )

analyses_pesticides_complet<-ajoute_nom_param(analyses_pesticides_complet, type_nom="long")


bilan_pesticides<-f_graph_pesticides_quantifies(
  data = analyses_pesticides_complet,
  col_parametre = "CdParametre",
  col_nom_parametre = "NomParametre",
  col_resultat = "RsAna",
  col_lq = "LqAna",
  col_code_remarque = "CdRqAna",
  methode_agregation = "mean",
  traitement_censure = "half_lq",
  axe_x = "taux_quantification",
  afficher_labels = TRUE,
  nb_labels = 24,
  table_fonctions = liste_pesticides,
  col_ref_fonction_parametre = "SA_CodeSANDRE",
  col_fonction = "function_finale_bis",
  position_legende = "bottom",
  titre=paste0("Bilan sur les pesticides et métabolites quantifiés",
               ifelse(length(annee_bilan)==1,
                      paste0(" en ", annee_bilan),
                 paste0(" entre ", min(annee_bilan)," et ", max(annee_bilan))
                 )
  )
)


bilan_pesticides$graph+scale_y_log10() + geom_hline(yintercept=0.1)

# analyse des fonctions
analyse_fonctions_pesticides(analyses_pesticides_complet,
                             code_remarque="CdRqAna",
                             code_parametre="CdParametre",
                             liste_pesticides=liste_pesticides)


