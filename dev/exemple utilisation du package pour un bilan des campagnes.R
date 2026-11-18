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

stations_sf<-stations_sf[territoire,]



##### Bilan de la réalisation des campagnes #####

bilan <- bilan_realisation_campagnes(
  operations = operations_Eaux_Vilaine2,
  analyses = analyses_Eaux_Vilaine2,
  cond_env = cond_env_Eaux_Vilaine2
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
  col_station = "cdstationm",
  taille_points = 5,
  afficher_labels=FALSE
)


