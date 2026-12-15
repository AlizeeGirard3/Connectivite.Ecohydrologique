#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=- #
#                             Tree cores, cleaning script
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=- #

# Description -------------------------------------------------------------
########################################################################## -
# Fait par :      Alizée Girard
# Affiliation :   ULaval
# Date création initiale : 2026-11-10
# Date mise à jour :
# Pourquoi : 
# tree cores data -> tidy
# ** Données tirées de .csv (modifications dans /Users/Aliz/Library/CloudStorage/OneDrive-UniversitéLaval/_FIELD_LAB.WORK/_Feuilles_données_pas_local/aaaammdd_peat.csv)

# Structure :
# —— connectivite
#         |—— archive
#         |—— data
#                     |—— raw (ici feuilles numériques terrain comportant plusieurs onglets pour un site; data_SITE.UID)
#                     |—— extracted_raw (fichiers légèrement modifiés ou joints avec métadonnées ou quadrat_uid)
#                     |—— clean
#         |—— output
#                     |—— data
#                     |—— figures
#         |—— scripts
# NOTES : 
# À FAIRE dans script analysis : anova one-way : bulk density groupe-site ou pas ? (mixt des routes et écotone, et aussi en les séparant ?)
#
# LEXIQUE :
# T : température
# EC: conductivité électrique
########################################################################## -

# ============================================================================= /
# Initialisation ----
# ============================================================================= /
# Librairies
if (!require("tidyverse")) install.packages("tidyverse") # gosser avec des suites de caractères, str_replace, [...]
if (!require("readxl")) install.packages("readxl") # lire les excel

# Données, dossier directeur fonctions et à charger directement
# .rs.restartR()
# setwd("/Users/Aliz/Library/CloudStorage/OneDrive-UniversitéLaval/_FIELD.LAB WORK 2025/Laboratoire/LOI")
setwd("~/Documents/Doctorat/_R_Stats_PhD/connectivite")
# charger packages généraux (+ récente version)
fonctions.phd <- list.files("/Users/Aliz/Documents/Doctorat/_R_Stats_PhD/connectivite/scripts/", pattern = "fonctions_phd_v")[-grep("^x.", list.files("/Users/Aliz/Documents/Doctorat/_R_Stats_PhD/connectivite/scripts/", pattern = "fonctions_phd_v"))] # ^ : starts with
source(paste0("/Users/Aliz/Documents/Doctorat/_R_Stats_PhD/connectivite/scripts/", fonctions.phd[sort.list(fonctions.phd, decreasing = T)][1]))

# Mise à jour données récentes, tree.core_all.xlsx ----
# retrait de la date du nom des feuilles de données (aaaammjj_tree.core_all.xlsx -> tree.core_all.xlsx)
if (length(list.files(path = "data/", pattern = "_tree.core_all")) != 0) { # s'il y a un fichier correspondant au motif (pattern)
  tree.core_file <- list.files(path = "data/", pattern = "_tree.core_all") |>
    basename() |> # basename(conserve le "path" dans le nom, en arrière-plan)
    str_remove("\\d+?(?=_)_") # enlève la date; explications sur le regex : voir section Mise à jour [...] ci-haut
  file.rename(from = list.files(path = "~/Documents/Doctorat/_R_Stats_PhD/connectivite/data", pattern = "_tree.core_all", full.names = TRUE), to = tree.core_file)
} # puis, mettre le fichier renommé dans data/raw en acceptant d'écraser la version précédante (ATTENTION)

# Import données récentes
tree.core_all.pre <- read.xlsx("data/raw/tree.core_all.xlsx")
tree.core.metadata.pre <- readRDS("/Users/Aliz/Documents/Doctorat/_R_Stats_PhD/connectivite/data/extracted_raw/tree.core.metadata.RDS") # fonction uid.to.column() appliquée par le script qui a généré peat.sample.metadata.RDS (data_sites_all.R)
# tree.core_join <- readRDS("/Users/Aliz/Documents/Doctorat/_R_Stats_PhD/connectivite/data/extracted_raw/peat.sample_join.RDS")

# ============================================================================= /
# Nettoyages, expolorations, join ----
# ============================================================================= /
## tree.core_all ----
colnames(tree.core_all.pre)
as.numeric(tree.core_all.pre$ring.width_mm)
tree.core_all.pre.fltrd <- filter.raw.file(tree.core_all.pre) # enlève les measure.status == "rejected", enlève certaines métadonnées (commentaires exemple, voir .pré pour toutes colonnes)
tree.core_all.pre.cols <- uid.to.columns(tree.core_all.pre.fltrd, type = "tree.core") |>  # séparer tree.core_uid en colonnes contenant les métadonnées (site, réplica, année)
  select(!c(year, date.CooRecord.aaaa.mm.dd)) |> # l'année des carotte est une métadonnée qui ne sert qu'à interdater, la date = jour de l'analyse
  mutate(ring.width_mm = round(as.numeric(ring.width_mm), digits = 3),
         replicate.no = if_else(replicate.no == "NA", "1", replicate.no)) # si un seul réplica, mettre 1 à la place de NA (stratégie était que si je vois NA dans le UID, je n'ai pas à me demander où est le 2e réplicat, mais pour la suite je dois les numéroter)
str(tree.core_all.pre.cols)
colnames(tree.core_all.pre.cols)
nrow(tree.core_all.pre.cols)

## tree.core.metadata ----
tree.core.metadata <- tree.core.metadata.pre |> 
  select(!c("year", date.aaaa.mm.dd, quadrat.letter)) # enlever la colonne année des métadonnées, l'année des carotte est une métadonnée qui permet d'interdater
str(tree.core.metadata)
colnames(tree.core.metadata)
nrow(tree.core.metadata)
head(tree.core.metadata)

## join ----
tree.core_join <- left_join(tree.core_all.pre.cols, tree.core.metadata, by = c("tree.core_uid", "site.uid")) # j'ai pas toutes les années dans tree.core.metadata ça créait des erreurs, supprimé cette info
unique(tree.core_join$tree.core_sp)

# ============================================================================= /
#  Transformation vers/de interdatation ----
# ============================================================================= /
## VERS format interdatation ----

# ok // coller _R1 ou _R2 à la fin de tree.core_uid

# diff .xlsx par RÉGION (QC, NB) et ESPÈCE (picmar, larlar) = 4 fichiers
# réordonner -> années
# ligne-année, colonnes-échantillon
# aucune autre information

# region : PRO+STH (QC), BRNTC+INK+STR (NB); pas de carotte d'arbres à STR*
tree.core_intrdatation <- tree.core_join |> 
  mutate(ech_UID = paste0(tree.core_uid, "_R", replicate.no),
         region = if_else(site.uid %in% c("PRO", "STH"), "QC", "NB"),
         ID_fichier = paste0(region, "_", tree.core_sp)) |> 
  select(!region) |> 
  # group_by(ID_fichier) |> 
  # group_split()
# •	Scinder en sous-tableaux : Utilisez group_split() (de dplyr) qui transforme automatiquement votre grand tableau en une liste de petits dataframes, chacun correspondant exactement à une paire espèce × site existante (sans créer de fichiers vides pour les combinaisons inexistantes)# 3. Exporter en boucle silencieuse
# •	Extraire les noms : Récupérez les clés uniques avec group_keys() dans le même ordre que le découpage pour construire dynamiquement les chemins de sortie (ex. dossier_sortie/SITE_ESPECE.csv).
# •	Parcourir et écrire sans encombrer la console : Utilisez walk2() (du package purrr) pour parcourir simultanément la liste des sous-tableaux et la liste des noms de fichiers, en appliquant votre fonction d'exportation (write_csv(), write_xlsx(), etc.) à chaque paire. Contrairement à map(), walk() exécute l'action d'enregistrement sans rien afficher ni stocker inutilement en mémoire.



## DE format interdatation ----


# ____________ CHANTIER - CHANTIER - CHANTIER - CHANTIER____________

# ============================================================================= /
# [...] ----
# ============================================================================= /

# ============================================================================= /
# [...] ----
# ============================================================================= /

