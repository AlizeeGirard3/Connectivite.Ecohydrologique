#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=- #
#                             Peat sample, cleaning script
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=- #

# Description -------------------------------------------------------------
########################################################################## -
# Fait par :      Alizée Girard
# Affiliation :   ULaval
# Date création initiale : 2026-10-13
# Date mise à jour : 2026-12-16
# Pourquoi : peat_data -> tidy
# ** Données tirées de peat.csv (modifications dans /Users/Aliz/Library/CloudStorage/OneDrive-UniversitéLaval/_FIELD_LAB.WORK/_Feuilles_données_pas_local/aaaammdd_peat.csv)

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
# LOI/PAF : loss on ignition/perte au feu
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

# Mise à jour données récentes, tous peat.xlsx
# retrait de la date du nom des feuilles de données (aaaammjj_peat.xlsx -> peat.xlsx)
if (length(list.files(path = "data/", pattern = "_peat")) != 0) { # s'il y a un fichier correspondant au motif (pattern)
  peat_file <- list.files(path = "data/", pattern = "_peat") |>
    basename() |> # basename(conserve le "path" dans le nom, en arrière-plan)
    str_remove("\\d+?(?=_)_") # enlève la date; explications sur le regex : voir section Mise à jour [...] ci-haut
  file.rename(from = list.files(path = "~/Documents/Doctorat/_R_Stats_PhD/connectivite/data", pattern = "_peat", full.names = TRUE), to = peat_file)
}
# aller déplacer le fichier vers data/raw, remplacer = OUI, le cas échéant

# Import données récentes
peat.pre <- read.xlsx("data/raw/peat.xlsx")
peat.sample.metadata.pre <- readRDS("/Users/Aliz/Documents/Doctorat/_R_Stats_PhD/connectivite/data/extracted_raw/peat.sample.metadata.RDS")  # fonction uid.to.column() appliquée par le script qui a généré peat.sample.metadata.RDS (data_sites_all.R)
# peat.sample_join <- readRDS("/Users/Aliz/Documents/Doctorat/_R_Stats_PhD/connectivite/data/extracted_raw/peat.sample_join.RDS")


# ============================================================================= /
# Expolorations initiales ----
# ============================================================================= /
## peat.pre ----
str(peat.pre)
colnames(peat.pre)
nrow(peat.pre) # contient des "rejected"

## peat.sample.metadata ----
peat.sample.metadata <- peat.sample.metadata.pre |> 
  dplyr::filter(if_any(contains("sample_"), ~ !is.na(.) & !(. %in% c("NO", "NA")))) |> # si je n'ai pas pris d'échantillon (NO ou NA)
  select(!contains("sample_")) # plus besoin de ces colonnes
str(peat.sample.metadata)
colnames(peat.sample.metadata)
nrow(peat.sample.metadata)


# ============================================================================= /
# Nettoyages, complétions ----
# ============================================================================= /
## calculs ----
### masse et densité échantillons ----
# stratégie : soustration container mass, vérification de valeurs automatiquement calculées sur excel
# association colonnes à comparer (pour effectuer les calculs dans une boucle)
{ 
  col.pairs <- data.frame(container.peat = c(colnames(peat.pre)[grep("BD_container.dry.peat", colnames(peat.pre))],
                                           colnames(peat.pre)[grep("LOI_container.dry.peat.mass.", colnames(peat.pre))]),
                        container = c(colnames(peat.pre)[grep("BD_container.mass", colnames(peat.pre))],
                                      colnames(peat.pre)[grep("LOI_container.mass", colnames(peat.pre))]),
                        peat = c(colnames(peat.pre)[grep("BD_dry.peat.mass", colnames(peat.pre))],
                                 colnames(peat.pre)[grep("LOI_dry.peat.mass", colnames(peat.pre))]),
                        volume = c(colnames(peat.pre)[grep("_cm3", colnames(peat.pre))],
                                   rep("NA", 3)),
                        container.ash = c("NA", colnames(peat.pre)[grep("LOI_container.ash.mass", colnames(peat.pre))]),
                        ash = c("NA", colnames(peat.pre)[grep("LOI_ash.mass", colnames(peat.pre))]),
                        name = c("BD.data.R", "LOI.1_mass_R", "LOI.2_mass_R", "LOI.3_mass_R"))
} # col.pairs
#### boucle (ou l'art de se compliquer la vie) ----
for(pair in 1:nrow(col.pairs)) {
  
  ## définition des éléments de la boucle
  # pair <- 1
  print(pair)
  
  ##### masse échantillon SEC (container.dry.peat - container = dry peat) ----
  # vérification des calculs R (vs les calculs automatisés d'Excel (pour vérifications en laboratoire)) et remplacement
  print("Échantillons secs: ")
  (col.1 <- sym(col.pairs[pair, grep("container.peat", colnames(col.pairs))])) # rlang::sym() / convertit des chaînes de caractères en symbole pour utiliser l'opérateur bang-bang
  (col.2 <- sym(col.pairs[pair, grep("^container$", colnames(col.pairs))])) # ^container$ : DU DÉBUT(^) À LA FIN ($)
  (new.name <- col.pairs$name[pair])
  verif.pair.R <- peat.pre |> 
    mutate(!!new.name := round(!!col.1 - !!col.2, 2)) |> # := walrus operator (l'opérateur morse)
    select(!!new.name); head(verif.pair.R, 2)
  (excel.col <- sym(col.pairs$peat[pair]))
  verif.pair.Excel <- peat.pre |> # pré-calculé dans Excel
    select(!!excel.col) |>
    mutate(!!excel.col := round(!!excel.col, 3)); head(verif.pair.Excel, 2)
  
  if(all(na.omit(verif.pair.R == verif.pair.Excel)))  { # si TOUS TRUE (fonction all()) = utiliser valeurs calculées automatiquement dans excel
    print(paste0("Valeur identique, ok. Valeurs originales de ", excel.col, " conservées (arrondies)."))
    } else { 
    print(paste0("La colonne ", excel.col, " sera effacée et remplacée par le calcul automatisé de R; ", new.name, "."))
    peat.pre <- peat.pre |>
      mutate(!!excel.col := verif.pair.R) # conserver les NOUVELLES valeurs, effacer la colonne !!new.name (doublon exact)
  }
  rm(new.name)
  
  ##### BULK DENSITY (dry peat / volume.cm3) ----
  if(pair == 1) {
    print("Bulk density: ")
    
    # vérification des calculs R (vs les calculs automatisés d'Excel (pour vérifications en laboratoire)) et remplacement
    (col.1 <- sym(col.pairs[pair, grep("^peat$", colnames(col.pairs))]))
    (col.2 <- sym(col.pairs[pair, "volume"])) # 
    (new.name <- col.pairs$name[pair])
    verif.pair.R.vol <- peat.pre |> 
      mutate(!!new.name := round(!!col.1 / !!col.2, 3)) |> 
      select(!!new.name); head(verif.pair.R.vol, 2)
    (excel.col.vol <- sym(colnames(peat.pre)[grep("_g.cm3", colnames(peat.pre))]))
    verif.pair.Excel.vol <- peat.pre |> 
      select(!!excel.col.vol) |> 
      mutate(!!excel.col.vol := round(!!excel.col.vol, 3)); head(verif.pair.Excel.vol, 2)
    
    if(all(na.omit(verif.pair.R.vol == verif.pair.Excel.vol)))  { 
      print(paste0("Valeur identique, ok. Valeurs originales de ", excel.col.vol, " conservées (arrondies)."))
      peat.pre <- peat.pre |>
        mutate(!!excel.col.vol := round(!!excel.col.vol, 3))
      } else { 
      print(paste0("La colonne ", excel.col.vol, " sera effacée et remplacée par le calcul automatisé de R; ", new.name, "."))
      peat.pre <- peat.pre |>
        mutate(!!excel.col.vol := verif.pair.R.vol) # conserver les NOUVELLES valeurs, effacer la colonne !!new.name (doublon exact)
    }
  }
  ##### LOI (ash) ----
  if(any(2:4 %in% pair)) { 
    print("LOI: ")
    
    # vérification des calculs R (vs les calculs automatisés d'Excel (pour vérifications en laboratoire)) et remplacement
    (col.1 <- sym(col.pairs[pair, grep("^container.ash$", colnames(col.pairs))])) # rlang::sym() / convertit des chaînes de caractères en symbole pour utiliser l'opérateur bang-bang
    (col.2 <- sym(col.pairs[pair, grep("^container$", colnames(col.pairs))])) # ^container$ : DU DÉBUT(^) À LA FIN ($)
    (new.name <- col.pairs$name[pair])
    verif.pair.R.ash <- peat.pre |> 
      mutate(!!new.name := round(!!col.1 - !!col.2, 4)) |> 
      select(!!new.name);  table(verif.pair.R.ash)
    (excel.col.ash <- sym(col.pairs$ash[pair]))
    verif.pair.Excel.ash <- peat.pre |> # pré-calculé dans Excel
      select(!!excel.col.ash) |>
      mutate(!!excel.col.ash := round(!!excel.col.ash, 4)); table(verif.pair.Excel.ash)
    
    if(all(na.omit(verif.pair.R.ash == verif.pair.Excel.ash)))  { 
      # si TOUS TRUE (fonction all()) = utiliser valeurs calculées automatiquement dans excel
      print(paste0("Valeur identique, ok. Valeurs originales de ", excel.col.ash, " conservées."))
    } else { 
      print(paste0("La colonne ", excel.col.ash, " sera effacée et remplacée par le calcul automatisé de R; ", new.name, "."))
      peat.pre <- peat.pre |>
        mutate(!!excel.col := verif.pair.R)
    }
  }
}

### correction EC ~ (pH, T) (Sjörs, 1950) ----
# Le pH-conductimètre Fisher Accumet AB200 Benchtop pH-Conductivity Meter compense automatiquement les données de conductivité 
# électrique (EC) en fonction de la température. Il faut toutefois appliquer une correction à l’EC mesurée puisque le pH influence
# la mesure. Pour se faire, on utilise la formule de Sjörs (1950) adaptée aux tourbières :
# Conductivité électrique corrigée (ECcorr) = 
# ECmesurée – ((10 ^- pH) x constante à la température de correction du pH-conductimètre, soit 20°C))
# Où la constante = 325 000 à 20 °C et 349 820 à 25 °C (interpolation linéaire : C = (4964 * température (°C)) + 225720).
# La correction de l’EC permet de compenser l’effet des ions H+ et se calcul à partir de la formule tirée de Sjörs (1950) 
# lorsque l’EC est prise ou compensée pour une température de 20 °C, ce qui est le cas de la plupart des appareils.
peat.pre <- peat.pre |> 
  mutate(peat.sample_corrEC_micS.cm = round(peat.sample_EC_micS.cm - ((10 ^ - peat.sample_pH) * 325000), digits = 0)) |>
  # éliminer décimales et CONSERVER valeur EC négative (selon GGIA, 2026.11.10, voir impression de la conversation Doctorat/_Connectivité/revue de litt.endnote/Sjors.Sjörs...google Search.pdf)
  select("peat.sample_measure.status", "perm.plot.uid", "peat.sample_UID_R.randNum", "peat.sample_pH.EC_temperature_dC", "peat.sample_corrEC_micS.cm", "peat.sample_EC_micS.cm", everything())

## join avec le peat.sample ----
peat.sample_join.pre <- full_join(peat.sample.metadata, peat.pre)

## filtre des lignes vides ----
col.vector <- colnames(peat.pre)[!colnames(peat.pre) %in% c("peat.sample_measure.status", "perm.plot.uid")] # spécification des colonnes à examiner (exclure colonnes qui ne sont jamais vides)
peat.sample_join <- peat.sample_join.pre |> 
  dplyr::filter(if_any(all_of(col.vector), ~ as.vector(!is.na(.))))
# 313 -> 234 obs (2026-12-16)

## éliminer objets intermédiaires ----
# rm(list = ls(.GlobalEnv, pattern = "\\.pre"))

## visualisation / lecture fichier ----
colnames(peat.sample_join)
# cat(paste(colnames(peat.sample_join_fltrd), collapse = "','"))
str(peat.sample_join)
nrow(peat.sample_join)

## filtre global ----
peat.sample_join_fltrd <- filter.raw.file(peat.sample_join) |> # script "fonction_phd_vX" (AG, 2025+)
  select(!c(contains(c("dry.peat.mass", "date")), peat.sample_measure.status, peat.sample_UID_R.randNum, peat.sample_pH.EC_temperature_dC, peat.sample_EC_micS.cm, peat.sample_BD_cm3))
colnames(peat.sample_join_fltrd) # √ ok enlevé métadonnées de traitement en laboratoire (voir fichier brut peat.pre au besoin)

## large to long format
cols <- c('peat.sample_corrEC_micS.cm','peat.sample_pH','peat.sample_BD_g.cm3','peat.sample_LOI_ash.mass.1_g','peat.sample_LOI_ash.mass.2_g','peat.sample_LOI_ash.mass.3_g')
peat.sample_long <- peat.sample_join_fltrd |> 
  pivot_longer(cols = cols, names_to = "analysis", values_to = "value") 



##### RENDUE LÀ 2026-12-18 ##### 
# me donne le nombre de décimale du type de donnée en ayant le + (soit 4), voir comment continuer pour décider quoi faire (3 bases de données ? dépend des anovas et affichages)







# ============================================================================= /
# [...] ----
# ============================================================================= /


# ============================================================================= /
# [...] ----
# ============================================================================= /

# ============================================================================= /
# [...] ----
# ============================================================================= /

