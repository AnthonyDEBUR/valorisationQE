# exemple utilisation package pour les données nitrates

library(dplyr)
library(stringr)
library(lubridate)
library(sf)
library(valorisationQE)

analyses_bassin <- readRDS("~/R_Anthony/Naiades/bdd_locale/analyses_bassin.rds")
analyses_Eaux_Vilaine2 <- readRDS("~/R_Anthony/Naiades/bdd_locale/analyses_Eaux_Vilaine2.rds")


# on se limite aux analyses produites sur les stations suivies par l'unité
# (tous producteurs confondus) et sur la période considérée
nom_territoire<-"GBO"
annee_bilan<-c(seq(year(Sys.Date())-5,year(Sys.Date())))
tableau_CdRdd_UG<-data.frame(UG=c("UGVA",
                                  "UGVE",
                                  "UGVO",
                                  "SCDI",
                                  rep("GBO",10),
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
                                     "0400000310",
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

##### cartographie des ME selon les objectifs NO3 du SAGE 2015 #####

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

# BV MESUP
shp_ME<-sf::st_read(
  con,
  query = "
      SELECT *
      FROM r311_dce_masse_deau_2025.etat_ecologique_bvme
    "
)

BV_Vilaine <- sf::st_read(
  con,
  query = paste0("
    SELECT *
    FROM r300_territoire_sage.operateurs_bv
    "))

shp_ME<-shp_ME[BV_Vilaine,]

# création de noms courts pour les ME
shp_ME <- f_nommer_bassin_versant(
  shp = shp_ME,
  col_in = "nombvspemd",
  col_out = "nombv",
  overwrite = TRUE
)


# 1. Découpage de shp_ME par l'emprise de territoire (Lambert-93 / EPSG:2154)
shp_ME <- shp_ME |>
  st_make_valid() |>
  st_intersection(st_geometry(st_make_valid(territoire))) |>
  st_collection_extract("POLYGON", warn = FALSE)



# 2. Suppression des polygones de moins de 1 km² (>= 1 000 000 m²)
seuil_m2 <- units::set_units(1, km^2) |> units::set_units(m^2)

shp_ME <- shp_ME[st_area(shp_ME) >= seuil_m2, ]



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

data("zonageNO3", package = "valorisationQE")
zonage<-zonageNO3

res <- analyser_nitrates_dce(
  analyses = analyses_bassin0,
  stations_sf = stations_sf,
  zonageNO3 = zonage,
  shp_ME = shp_ME,
  con = con,
  date_debut = "2025-10-01",
  date_fin = "2026-09-30",
  seuil_min = 10,
  couleurs_me = c(
    sans_station = "grey80",
    objectif_atteint = "#2E8B57",
    objectif_non_atteint = "#D9534F"
  ),
  couleur_cours_eau = "black",
  epaisseur_cours_eau = 0.3,
  etiqueter_non_atteint = TRUE,
  champ_etiquette = "nombv"
)

# Consulter le tableau récapitulatif
print(res$tableau)

# Afficher la carte
print(res$carte)


