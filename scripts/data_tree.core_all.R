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
}

# Import données récentes
tree.core_all.pre <- read.xlsx("data/raw/tree.core_all.xlsx")
tree.core.metadata <- readRDS("/Users/Aliz/Documents/Doctorat/_R_Stats_PhD/connectivite/data/extracted_raw/tree.core.metadata.RDS") # fonction uid.to.column() appliquée par le script qui a généré peat.sample.metadata.RDS (data_sites_all.R)
# tree.core_join <- readRDS("/Users/Aliz/Documents/Doctorat/_R_Stats_PhD/connectivite/data/extracted_raw/peat.sample_join.RDS")


# ============================================================================= /
# Expolorations initiales ----
# ============================================================================= /
## tree.core_all ----
str(tree.core_all.pre)
colnames(tree.core_all.pre)
nrow(tree.core_all.pre)

## tree.core.metadata ----
str(tree.core.metadata)
colnames(tree.core.metadata)
nrow(tree.core.metadata)

# ============================================================================= /
# Nettoyages et agglomération ----
# ============================================================================= /
## join avec le tree.core ----
tree.core_join.pre <- full_join(tree.core.metadata, tree.core_all.pre)

# visualisation / lecture fichier
tree.core_join.pre
cat(paste(colnames(tree.core_join.pre), collapse=";"))
str(tree.core_join.pre)




# ____________ CHANTIER - CHANTIER - CHANTIER - CHANTIER____________




# ## filtre des lignes vides ----
# col.vector <- colnames(peat.pre)[!colnames(peat.pre) %in%
#                                    c("peat.sample_measure.status", "perm.plot.uid")] # spécification des colonnes à examiner (exclure colonnes qui ne sont jamais vides)
# peat.sample_join <- peat.sample_join.pre |> 
#   dplyr::filter(if_any(all_of(col.vector), ~ !is.na(.)))
# 
# ## éliminer objets intermédiaires ----
# rm(list = ls(.GlobalEnv, pattern = "\\.pre"))
# 
# ## visualisation / lecture fichier ----
# peat.sample_join
# colnames(peat.sample_join)
# cat(paste(colnames(peat.sample_join), collapse = ""))
# str(peat.sample_join)
# nrow(peat.sample_join)
# 
# ## filtre global ----
# peat.sample_join_fltrd <- filter.raw.file(peat.sample_join) # script "fonction_phd_vX" (AG, 2025+)
# colnames(peat.sample_join_fltrd) # √ ok enlevé métadonnées de traitement en laboratoire (voir fichier brut peat.pre au besoin)

# ============================================================================= /
# [...] ----
# ============================================================================= /


# ============================================================================= /
# [...] ----
# ============================================================================= /

# ============================================================================= /
# [...] ----
# ============================================================================= /

