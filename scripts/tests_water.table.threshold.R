#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
#                             Functions - Category selection
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-

# Description -------------------------------------------------------------
###########################################################################-
# Fait par :      Alizée Girard
# Affiliation :   ULaval
# Date création : 2026-12-11
# Date mise à jour : 
# Pourquoi : si + de 2-5 cm de différence de WTD d'une heure à l'autre, inscription dans nouvelle colonne de la différence et filter (conserver toute ligne où ya un signal)
# NOTES : 
# tidy.WTD.data[[1:n]] <- fichiers barométriques, utilisés pour la calibration mais NULL dans la liste finale.
# 
# LEXIQUE :
# - WTD : water table depth
# - blo : blowing pipe, bulleur
###########################################################################-

# Initialisation ----
# Librairies
# appelées dans fonctions_phd_v3.3.R

# Dossier de travail et fonctions
setwd("~/Documents/Doctorat/_R_Stats_PhD")
fonctions.phd <- list.files("/Users/Aliz/Documents/Doctorat/_R_Stats_PhD/connectivite/scripts/", pattern = "fonctions_phd_v")[-grep("^x.", list.files("/Users/Aliz/Documents/Doctorat/_R_Stats_PhD/connectivite/scripts/", pattern = "fonctions_phd_v"))] # ^ : starts with
source(paste0("/Users/Aliz/Documents/Doctorat/_R_Stats_PhD/connectivite/scripts/", fonctions.phd[sort.list(fonctions.phd, decreasing = T)][1]))

# Import des fichiers de données récents
tidy.WTD.data.df <- readRDS("connectivite/data/clean/tidy.WTD.data.df.RDS") # format long

# Seuil
str(tidy.WTD.data.df)

tidy.WTD.data.df.thrshld <- tidy.WTD.data.df |> 
  dplyr::filter(!source_calib == "blo") |> # pose problème car juste une mesure "blo" de temps en temps
  group_by(file.uid, source_calib) |> 
  arrange(scan.id, .by_group = TRUE) |> 
  mutate(diff = calibrated.value.cm - dplyr::lag(calibrated.value.cm))

# ,
#          thrshld.2cm = ifelse(diff >= 2, diff, NA), 
         # thrshld.5cm = ifelse(diff >= 5, diff, NA))



