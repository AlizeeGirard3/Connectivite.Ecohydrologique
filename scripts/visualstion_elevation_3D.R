#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
#                             Elevation profile graphs
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-

# Description -------------------------------------------------------------
###########################################################################-
# Fait par :      Alizée Girard
# Affiliation :   ULaval
# Date création : 2026-12-07
# Date mise à jour : 
# -
# Fonction : pour visualiser les données d'élévation en 3D
#
# Notes : 
# 

###########################################################################-

# ============================================================================= /
# Initialisation ----
# ============================================================================= /
#  Libraries
if (!require("conflicted")) install.packages("conflicted") # Use the conflicted package to force all conflicts to become errors    ---->>>>  devtools::install_github("r-lib/conflicted")
if (!require("ggplot2")) install.packages("ggplot2")
if (!require("patchwork")) install.packages("patchwork")
# autres packages dans le script sourcé

# Données, dossier directeur fonctions et à charger directement
setwd("/Users/Aliz/Documents/Doctorat/_R_Stats_PhD")
# charger packages généraux (+ récente version)
fonctions.phd <- list.files("/Users/Aliz/Documents/Doctorat/_R_Stats_PhD/connectivite/scripts/", pattern = "fonctions_phd_v")[-grep("^x.", list.files("/Users/Aliz/Documents/Doctorat/_R_Stats_PhD/connectivite/scripts/", pattern = "fonctions_phd_v"))] # ^ : starts with
source(paste0("/Users/Aliz/Documents/Doctorat/_R_Stats_PhD/connectivite/scripts/", fonctions.phd[sort.list(fonctions.phd, decreasing = T)][1]))

# data_siteUID.xlsx -> lu et modifié dans data_sites_all.R (extration des onglets, modifications génériques), création de connectivite/data/extracted_raw/microtopo.csv ou .rds
# modifications ultérieures dans data_elevation.profiles.R, création de connectivite/data/clean/elevation.profiles.RDS
# ici : VISUALISATION 3D, création de 

# ============================================================================= /
# Lecture, nettoyage, visualisation des fichier bruts ----
# ============================================================================= /
# ok 2026-12-4 (sauf section examination) REEXTRAIRE DONNÉES ** -> CHANGÉ NOMS DES COLONNES
ele.profiles.raw <- readr::read_delim(
  "connectivite/data/extracted_raw/microtopo.csv", 
  delim = ";", 
  locale = readr::locale(decimal_mark = ",", grouping_mark = "")) # "le point ne sert à rien d'autre qu'à l'écriture normale"

# Nettoyage des données
str(ele.profiles.raw)
ele.profiles <- filter.raw.file(ele.profiles.raw) # script "fonctions_phd_v3.0.R"
str(ele.profiles)
colnames(ele.profiles)
ele.profiles$distance.m <- round(as.numeric(ele.profiles$distance.m), digits = 2)
ele.profiles$elevation.cm <- round(as.numeric(ele.profiles$elevation.cm), digits = 2)
ele.profiles <- ele.profiles %>% 
  mutate(elevation.m = elevation.cm/100)

# dates
ele.profiles$`date.aaaa.mm.dd` <- ymd(ele.profiles$`date.aaaa.mm.dd`)

# ============================================================================= /
# Extraction unique des Lat, Long pour insertion dans QGIS ----
# ============================================================================= /
ele.profiles$lat.long <- paste0(ele.profiles$trnsct.uid.pp.rep.aaaa, ";", ele.profiles$lat.garmin.dd, ";", ele.profiles$long.garmin.dd, ";", ele.profiles$lat.long.location)

lat.long.column <- data.frame(unique(ele.profiles$lat.long))
colnames(lat.long.column)[1] <- "trnsct.uid.aaaa;lat;long;location"

# ============================================================================= /
# Décision d'archivage de version existante ----
# ============================================================================= /
# explication : si les fichiers N'existent PAS déjà, écrire les fichiers
# s'ils existent, aller vérifier ce qu'en faire, et écraser/réécrire en conservant la version précédante au besoin (uncomment suivant)
if("_microtopo_lat.long.csv" %in% list.files("/Users/Aliz/Desktop/QGIS/_Connectivite_PhD/Mergin/_Connectivite_PhD_Mergin_20260824/_Connectitite_PhD_Mergin_20260824/"))  {
  stop("Attention, un fichier du même nom se trouve dans le dossier. En outrepassant cet avertissement, le fichier ancier sera effacé et remplacé.") }
# write_csv(lat.long.column, file = "/Users/Aliz/Desktop/QGIS/_Connectivite_PhD/Mergin/_Connectivite_PhD_Mergin_20260824/_Connectitite_PhD_Mergin_20260824/_microtopo_lat.long.csv")

# ============================================================================= /
# Visualisation des fichier bruts ----
# ============================================================================= /
## Graphique avec purrrr (tidyverse) ----
list <- split(ele.profiles, ele.profiles$trnsct.uid.pp.rep.aaaa) # équivalent à toute la boucle sous "graph.topo.list <- list()"
chaque.graph <- map(list, ~ ggplot(.x, aes(distance.m, elevation.m)) + 
                      geom_line() +
                      ggtitle(unique(.$trnsct.uid.pp.rep.aaaa)) +
                      theme_bw() + 
                      theme(plot.title = element_text(hjust = 0.5)))

# tous graphiques arrangés automatiquement (merci aux nouvelles fonctions apparues depuis mon M.Sc. <3 !!)
mes_graphiques <- wrap_plots(chaque.graph, 
                             nrow = length(list),
                             widths = 2, 
                             heights = 10)
# merci à l'IA qui m'a aidée... débuts avec purrr / prompt : "faire un graphique par objet dans une liste avec map() et R"
ggsave(mes_graphiques,
       filename = "connectivite/output/figures/mes_graphiques_elevation_20261204.jpeg",
       device = "jpeg", height = 250, width = 30, units = "cm", limitsize = FALSE)
# arranger affichage de l'élévation, etc !
# arriver à naviguer pour extraire le bon graph avec le mon level logger et afficher au dessus ou en background (?)


# idée : fonction où les arguments sont les identifiants de traitements où je veux confondre les points de repère spatiaux

# ============================================================================= /
#  Examination des données brutes et nettoyage ----
# ============================================================================= /
# transect (trmnt.uid.aaaa) en cours de résolution (résolus plus loin ci-dessous)
# BRISÉ, réparer (2026-12-04, probablement nom colonne changé : trmnt.uid.aaaa -> trnsct.uid.pp.rep.aaaa)
## STH ----
#### STH.D2.2025.2 vs STH.D2.2025.1 ----
# Pente retravaillée. Est-ce que j'élimine les données avant ou si elles risquent d'avoir affecté la dynaimque de nappe en pente ?
# A priori, le retravail (peaufinage suite au reprofilage) de pente visait une meilleure répartition de l'eau pour la végétation 
# plutôt que la dynamique d'écoulement. Vérifier si très différentes, dans quel cas ne pas les joindre. Si assez similaire, en faire une moyenne.
trmnt.to.compare <- c("STH.ch2.D2.2025.2", "STH.ch2.D2.2025.1")
ele.profiles.subset <- ele.profiles[ele.profiles$trmnt.uid.aaaa %in% trmnt.to.compare,]
# rejoindre les points de repère (*le zéro du transect n'est pas à la même place*)
# puits (m1m) à 0,67 m vs à 1,5 m -> ajouter 0.83 partout au transect STH.D2.2.2025
ele.profiles.subset <- ele.profiles.subset %>% 
  mutate(distance.m = ifelse(trmnt.uid.aaaa == "STH.ch2.D2.2025.2", distance.m + 0.83, distance.m))
GRAPH <- ggplot(ele.profiles.subset) +
  geom_line(aes(distance.m, elevation.m,
                group = trmnt.uid.aaaa, 
                color = trmnt.uid.aaaa)) +
  # geom_smooth(aes(distance.m, elevation.m, # tentatives de smoothing...
  #               group = trmnt.uid.aaaa, 
  #               color = trmnt.uid.aaaa), se = F) +
  # stat_smooth(aes(y = elevation.m, x = distance.m), method = lm, formula = y ~ poly(x, 19), se = F, fullrange = F)+
  # ggtitle(paste0("Transect et année :", trmnt.to.compare)) +
  theme_bw() +
  theme(legend.position = c(0.8, 0.2))
GRAPH

## transect (trmnt.uid.aaaa) résolus ---- 


## INK ----
### INK.ch3.sprd.2025.2, INK.ch3.sprd.2025.1 et INK.ch3.rmvd ----
trmnt.to.compare.2 <- c("INK.ch3.sprd.2025.2", "INK.ch3.sprd.2025.1", "INK.ch3.rmvd.2025")
ele.profiles.subset.2 <- ele.profiles[ele.profiles$trmnt.uid.aaaa %in% trmnt.to.compare.2,]
unique(na.omit(ele.profiles.subset.2$trmnt.uid.aaaa))
GRAPH <- ggplot(ele.profiles.subset.2) +
  geom_line(aes(distance.m, elevation.m,
                group = trmnt.uid.aaaa, 
                color = trmnt.uid.aaaa)) +
  ggtitle(paste0("Transect et année :", trmnt.to.compare.2[1],"\n",
                 trmnt.to.compare.2[2], ", ", trmnt.to.compare.2[3])) +
  theme_bw() +
  theme(legend.position = c(0.8, 0.2))
GRAPH

## transect (trmnt.uid.aaaa) résolus ---- 

# ============================================================================= /
#  Enregistrement des données bruttes propres ----
# ============================================================================= /
# Format RDS des ele.profiles nettoyé ----
if("elevation.profiles.RDS" %in% list.files("connectivite/data/clean"))  { # si TRUE = STOP et warning // si FALSE = continuer la boucle (donc rien, donc IF statement)
  stop("Attention, un fichier du même nom se trouve dans le dossier. En outrepassant cet avertissement, le fichier ancier sera effacé et remplacé.")
} else { saveRDS(ele.profiles, file = "connectivite/data/clean/elevation.profiles.RDS") } # RDS fonctionne mieux avec ma liste que RData// save(ll.clean, file = "connectivite/data/clean/ll.clean.RData") }


# ============================================================================= /
# ============================================================================= /





