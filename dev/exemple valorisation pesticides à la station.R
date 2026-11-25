##### Bilan sur le meu à Talensac #####

library(dplyr)
library(stringr)
library(lubridate)
library(sf)
library(valorisationQE)
library(tools4DCE)

analyses_bassin <- readRDS("~/R_Anthony/Naiades/bdd_locale/analyses_bassin.rds")
analyses_meu<-analyses_bassin%>%subset(CdStationMesureEauxSurface=="04208570")

# chargement de la liste des pesticides depuis pestibase
base_pesticides<-importe_ref_pestibase()
liste_pesticides <- base_pesticides[["liste_pesticides_et_metab_pertinents"]]

# Calcul des sommes de pesticides et métabolites par station
analyses_meu <- analyses_meu |>
  mutate(
    annee = lubridate::year(DatePrel)
  ) |>
  filter(
    CdParametre %in% liste_pesticides$SA_CodeSANDRE
  )

somme_pesticides <- valorisationQE::calcule_somme_pesticides(
  data = analyses_meu,
  liste_pesticides = as.character(liste_pesticides$SA_CodeSANDRE),
  resultat_seul = TRUE
)

base_seuils<-base_seuils

# graph DCE
graphDCE_points(somme_pesticides,
                seuils=makeSeuils(CdParametre="6276",
                                  CdSupport = "3",
                                  type_seuil = "AEP",
                                  specificites = "ARS56"),
                xmini=2024,
                ymini=0,
                ymaxi=5.5,
                titre="Somme des pesticides et métabolites pertinents",
                sous_titre = "Le Meu à Talensac",
                coef_axes_date=0.4) +
  scale_y_continuous(
    breaks = seq(0, 5.5, by = 0.5)
  )
