##### Bilan sur suivis E&V #####

library(valorisationQE)
library(geogwilenR)
library(DBI)
library(RPostgres)
library(yaml)

###### Chargement des données #####

# analyses_bassin <- readRDS("~/R_Anthony/Naiades/bdd_locale/analyses_bassin.rds")

analyses_Eaux_Vilaine2 <- readRDS("~/R_Anthony/Naiades/bdd_locale/analyses_Eaux_Vilaine2.rds")
cond_env_Eaux_Vilaine2 <- readRDS("~/R_Anthony/Naiades/bdd_locale/cond_env_Eaux_Vilaine2.rds")
operations_Eaux_Vilaine2 <- readRDS("~/R_Anthony/Naiades/bdd_locale/operations_Eaux_Vilaine2.rds")

str(analyses_Eaux_Vilaine2)
str(cond_env_Eaux_Vilaine2)
str(operations_Eaux_Vilaine2)

# on se limite aux analyses produites par l'unité et sur la période considérée
annee_bilan<-c(2026)
cdrdd="0400003185" # code Rdd UGVA

library(dplyr)
library(stringr)
library(lubridate)

# Motif correspondant exactement au code RDD,
# seul ou parmi plusieurs codes séparés par "/"
motif_rdd <- paste0("(^|/)", cdrdd, "($|/)")

# Analyses
analyses_Eaux_Vilaine2_bilan <- analyses_Eaux_Vilaine2 %>%
  filter(
    year(DatePrel) %in% annee_bilan,
    str_detect(CdRdd, motif_rdd)
  )

# Conditions environnementales
cond_env_Eaux_Vilaine2_bilan <- cond_env_Eaux_Vilaine2 %>%
   filter(
     year(as.Date(DateParEnv)) %in% annee_bilan,
     str_detect(CdRdd, motif_rdd)
   )


# Opérations de prélèvement
operations_Eaux_Vilaine2_bilan <- operations_Eaux_Vilaine2 %>%
  filter(
    year(as.Date(DatePrel)) %in% annee_bilan,
    str_detect(CdRdd, motif_rdd)
  )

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

# Stations du réseau de suivi qualité
territoire <- sf::st_read(
  con,
  query = "
    SELECT *
    FROM r300_territoire_sage.operateurs_bv
    WHERE sigle = 'UGVA'
  "
)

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



stations_sf_hors_UGVA<-stations_sf[stations_sf$stm_cdstationmesureauxsurface=="04377004",]

stations_sf<-stations_sf[territoire,]
stations_sf<-bind_rows(stations_sf, stations_sf_hors_UGVA)


##### Bilan de la réalisation des campagnes #####

bilan <- bilan_realisation_campagnes(
  operations     = operations_Eaux_Vilaine2_bilan,
  analyses       = analyses_Eaux_Vilaine2_bilan,
  cond_env       = cond_env_Eaux_Vilaine2_bilan
)

bilan$synthese_generale

bilan$synthese_stations

bilan$campagnes_non_realisees

bilan$synthese_hydrologique


f_motifs_non_prelevement(
  synthese_hydrologique = bilan$synthese_hydrologique,
  synthese_generale = bilan$synthese_generale
)

##### Carte des campagnes de prélèvements #####


fond_carte <- f_fond_de_carte(
  territoire,
  zoom = 10
)
# +
#   ajoute_cours deau(territoire, con, size = 0.3)


# ATTENTION LA FONCTION AFFICHER LABEL NE FONCTIONNE PAS

 f_cartographie_suivi_reseau(
  fond_carte = fond_carte,
  shp_stations = stations_sf,
  synthese_stations = bilan$synthese_stations,
  col_station = "stm_cdstationmesureauxsurface",
  taille_points = 5,
  afficher_labels=TRUE
)


