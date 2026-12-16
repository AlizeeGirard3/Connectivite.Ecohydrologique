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
if (!require("stringr")) install.packages("stringr") # trouver séquences charactères en REGEX
if (!require("plotly")) install.packages("plotly") # graph interactifs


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
tree.core.metadata <- list()
tree.core.metadata[[1]] <- tree.core.metadata.pre |> 
  select(!c("year", date.aaaa.mm.dd, quadrat.letter)) # enlever la colonne année des métadonnées, l'année des carotte est une métadonnée qui permet d'interdater
str(tree.core.metadata)
colnames(tree.core.metadata)
nrow(tree.core.metadata)
head(tree.core.metadata)

## join ----
tree.core_join <- left_join(tree.core_all.pre.cols, tree.core.metadata[[1]], by = c("tree.core_uid", "site.uid")) # j'ai pas toutes les années dans tree.core.metadata ça créait des erreurs, supprimé cette info
unique(tree.core_join$tree.core_sp)

# ============================================================================= /
#  Transformation vers/de interdatation (logiciel Dendro2022) ----
# ============================================================================= /
## VERS format interdatation ----
# dir.create("data/extracted_raw/interdatation", showWarnings = FALSE) # une fois interdaté, mettre dans data/clean
## region : PRO+STH (QC), BRNTC+INK+STR (NB); pas de carotte d'arbres à STR*
### arrangements préliminaires au df ----
tree.core_intrdatation <- tree.core_join |> 
  mutate(ech_UID.pre = paste0(tree.core_uid, "_R", replicate.no),
         region = if_else(site.uid %in% c("PRO", "STH"), "QC", "NB"),
         ID_fichier = paste0(region, ".", tree.core_sp)) |> 
  select(!region) |> 
  arrange(growth.year, tree.core_uid) |> # tri essentiel au pivotement
  group_by(ID_fichier)

### une fois que _RX est ajouté à ech_UID, modifier le ech_UID pour que DENDRO 2022 retrouve facilement les 2 échantillons à combiner en moyenne ----
tree.core_intrdatation$ech_UID <- str_replace(tree.core_intrdatation$ech_UID.pre, "^([^.]+\\.[^.]+)\\.[0-9]+(?=\\.)", "\\1") # REGEX (merci à GGIA) : "^" -> part du début de la chaîne; ([^.]+\\.[^.]+\\.)-> capture le 1er bloc + 1er point + 2e bloc + 2e point dans le groupe \\1 (#1); [0-9]+ : sélectionne chiffre situé juste après ce 2e point; (?=\\.) : vérifie qu'un 3e point suit juste après (sans l'inclure, évite double point ..; remplacement \\1 -> "\\1" est une référence arrière (backreference), recolle groupe #1
# ## séquence pour revenir au tree.core_UID, utiliser sur df FINAL (post-interdatation ou modifications du df original aaaammjj_tree.core_all.xlsx)
# tree.core_intrdatation$tree.core_UID.final <- str_replace(
#   tree.core_intrdatation$ech_UID,
#   "^([^.]+\\.[^.]+\\.)(.*)_R([1-2])$", # (capture le 1e groupe, soit avant le 2e point), (capture le 2e groupe, soit après _R)$ si ce 2e groupe est exactement à la fin de la chaîne de caractères
#   "\\1\\3.\\2") # recolle les groupes dans cet ordre avec un point entre 3 et 2 (dans stringr, le point n'est pas un motif regex...)
# any(tree.core_intrdatation$tree.core_UID.final == tree.core_intrdatation$tree.core_uid)
# ## [1] FALSE (2026-12-16)

noms_fichiers <- tree.core_intrdatation |>
  group_keys() |>
  mutate(chemin = paste0("data/extracted_raw/interdatation/", ID_fichier, ".csv")) |>
  pull(chemin) # pull() is similar to $. It's mostly useful because it looks a little nicer in pipes, it also works with remote data frames, and it can optionally name the output.

### décision d'archivage de version existante ----
# explication : si les fichiers N'existent PAS déjà, écrire les fichiers
# s'ils existent, aller vérifier ce qu'en faire, et écraser/réécrire en conservant la version précédante au besoin (uncomment suivant)
if(all(noms_fichiers %in% list.files("data/extracted_raw/interdatation", full.names = T)))  {
  stop("Attention, des fichiers du même nom se trouvent dans le dossier. En outrepassant cet avertissement, les fichiers ancien seront effacés et remplacés.") }

#### écriture des fichiers (écrase version précédante, donc enregistrer fichier MODIFIÉ par DENDRO 2022 -> AUTRE DOSSIER (clean)) ----
tree.core_intrdatation |> # scinder en liste de sous-tableaux et exporter chaque fichier
  group_split() |> # crée une liste pour chaque groupe
  walk2(noms_fichiers, ~ write_csv(.x, .y)) # chemin dynamique

### modifications subséquentes (long to wide) ----
files <- list.files("/Users/Aliz/Documents/Doctorat/_R_Stats_PhD/connectivite/data/extracted_raw/interdatation/")
files.list <- list()
for (file in 1:length(files)) {
  # file <- 3
  print(file)
  file.path <- files[file]
  df <- read.csv(paste0("data/extracted_raw/interdatation/", file.path)) |> 
    select('ech_UID','growth.year','ring.width_mm') |> # enlever les colonnes inutiles dans Dendro2022
    pivot_wider(names_from = ech_UID, values_from = ring.width_mm) |> # names_from: devient en-tête de colonnes; colonnes restantes deviennent automatiquement les lignes
    select(growth.year, sort(tidyselect::peek_vars()))
  files.list[[file]] <- df
  
  { ## visualisation, données originales (DENDRO 2022 ombine les rayons en moyenne + applique un spleen)
  # graph <- plot_ly() |> 
  #   add_lines(
  #     data = df,
  #     x = ~ growth.year,
  #     y = ~ ring.width_mm) 
  # graph
    } ## visualisation (caduque), données originales (DENDRO 2022 ombine les rayons en moyenne + applique un spleen)
}
### métadonnées ----
metadata.pre <- data.frame("df" = 1:4, "content" = files, "nb.ech" = purrr::map_int(files.list, ~ ncol(.x) - 1), "nb.lines" = purrr::map_int(files.list, ~ nrow(.x)))
# nombre d'échantillon de chaque site
ech <- purrr::map(files.list, ~ str_extract(colnames(.x)[-1], "(.*?)(?=\\.)")) # colnames - 1e colonnes (assurément "growth.year") // REGEX : (.*?) -> tout ce qu'il y a avant (lazy/non greedy); (?=\\.) -> avant le point, non-inclusif (positive look ahead)
counts <- map_dfr(ech, ~ tibble(site = .x) |> count(site), .id = "df") |> # df = l'ordre correspond à la liste originale (files.list) mélange impossible tel quelle (2026-12-16)
  mutate(df = as.integer(df)) |> 
  pivot_wider(names_from = site, values_from = n, values_fill = 0)
metadata <- full_join(metadata.pre, counts, by = "df") 
# ajouter ce tableur à tree.core.metadata.RDS
tree.core.metadata[[2]] <- metadata # où la liste [[1]] (extraction brutte de data_SITE.UID.xlsx) suivra toujours si je roule en entier les scripts dans l'ordre (ici liste [[1]] mise en place dans la section # Nettoyages, expolorations, join ----)
saveRDS(tree.core.metadata, file = "data/extracted_raw/tree.core.metadata.RDS")
  
## DE format interdatation ----
## test 2026-12-16
# files <- list.files("/Users/Aliz/Documents/Doctorat/_R_Stats_PhD/connectivite/data/extracted_raw/interdatation/")
# files.list <- list()
# for (file in 1:length(files)) {
#   # file <- 3
#   print(file)
#   file.path <- files[file]
#   df <- read.csv(paste0("data/extracted_raw/interdatation/", file.path)) |> 
#     select('ech_UID','growth.year','ring.width_mm') |> # enlever les colonnes inutiles dans Dendro2022
#     pivot_wider(names_from = ech_UID, values_from = ring.width_mm) |> # names_from: devient en-tête de colonnes; colonnes restantes deviennent automatiquement les lignes
#     select(growth.year, sort(tidyselect::peek_vars()))
#   files.list[[file]] <- df
#   }
# ## séquence pour revenir au tree.core_UID, utiliser sur df FINAL (post-interdatation ou modifications du df original aaaammjj_tree.core_all.xlsx)
# tree.core_intrdatation$tree.core_UID.final <- str_replace(
#   tree.core_intrdatation$ech_UID,
#   "^([^.]+\\.[^.]+\\.)(.*)_R([1-2])$", # (capture le 1e groupe, soit avant le 2e point), (capture le 2e groupe, soit après _R)$ si ce 2e groupe est exactement à la fin de la chaîne de caractères
#   "\\1\\3.\\2") # recolle les groupes dans cet ordre avec un point entre 3 et 2 (dans stringr, le point n'est pas un motif regex...)
# any(tree.core_intrdatation$tree.core_UID.final == tree.core_intrdatation$tree.core_uid)
# ## [1] FALSE (2026-12-16)


# [à faire]



# ____________ CHANTIER - CHANTIER - CHANTIER - CHANTIER____________

# ============================================================================= /
# [...] ----
# ============================================================================= /

# ============================================================================= /
# [...] ----
# ============================================================================= /

