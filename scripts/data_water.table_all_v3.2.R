#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=- -
#                 Water table -  extraction, calibration, cleaning
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=- -

# Description -------------------------------------------------------------
########################################################################## -
# Fait par :      Alizée Girard
# Affiliation :   ULaval
# Date création initiale : 2024-12-09
# Date mise à jour : 
# - 2026-05-01 (2 versions, .res et originales)
# - 2026-11-27 (hobo->HOBO -> toupper() pour ignorer la case)

# Pourquoi : pour l'ensemble du traitement des données de nappe phréatique
# Structure :
# —— connectivite
#         |—— archive
#         |—— data
#                     |—— raw
#                     |—— extracted_raw    <- raw feuilles numériques terrain (plusieurs onglets pour un site), extrait en un df par onglet, tous site confondu (script "data_sites_all")
#                     |—— clean
#         |—— output
#                     |—— data
#                     |—— figures
#         |—— scripts
# NOTES : 
# version avec la calibration corrigée
# V3.0 tranféré en fonctions dans "fonction_phd_v2.0.R" et complété la calibration automatisée des sondes Odyssey et Hobo
# V3.1 ajout de la calibration avec SONDES BAROMÉTRIQUES dans FONCTIONS V3.1
# V3.2 déplacement ICI du téléchargement des données météo annuelle obligatoires pour la calibration (était dans fonctions, mais utilisé 1x annuellement donc je le cherchais à tout coup); fonctions_phd_v3.3 aussi

# LEXIQUE :
{ 
  # bs : barometric station
  # cal.data : syn. connectivite/data/raw/level_logger_calibration_all.csv
  # ll : level logger; sonde de niveau hydrostatique / synonymes : sonde, probe, SNH
  # ms : MeteoStat
  # NP : Nappe phréatique / synonymes : water table
  # patron universel d'appellation des fichiers de SNH : probe.uid_site.uid_datedextraction_probe.brand.csv
  # res : residuals/résidus (résidus de la pression non-expliqué par la régression linéaire ~ température et effet aléatoire de site)
  # SNH : sonde de niveau hydrostatique / synonymes : LL : level logger; sonde, probe
  # tz : time zone, syn. fuseau horaire
}
########################################################################## -

# ============================================================================= /
#  MeteoStat data (once a year : download and overwrite) ----
# ============================================================================= /
### tableau avec les station ID de chaque site (utilisé ci-dessous)
# source : meteoStat
#### MANUELLEMENT : trouvé la station ID (canada+(lat, long) et la distance du site de recherche et trouver le station ID sur MeteoStat[-> sur le site de MétéoStat])
# station_id.phd <- data.frame("phd.site.UID" = NA, "phd.site.name"= NA,"station_name" = NA, "station_id_canada" = NA, "station_id_MeteoStat" = NA,
#                              "lat.station" = NA, "long.station" = NA, "dist_from_zone" = NA, "start.hourly" = NA, "end.hourly" = NA) # start et end à jour : 1ier décembre
# station_id.phd[1,1:10] <- c("STH", "St-Henri","BEAUPORT",27803,71578,46.8,-71.2,18.14627, "2003", "2025-11-22")
# station_id.phd[2,1:10] <- c("INK", "Inkerman","TRACADIE",6205,71719,48.01,-64.49, 49.50673, "1977", "2025-04-27") # MISCOU ISLAND (AUT)
# station_id.phd[3,1:10] <- c("BRNTC", "Burnt Church","MIRAMICHI RCS", 10808,"AOYMS",47.01,-65.47,27.63049, "2020", "2022-12-14")
# station_id.phd[4,1:10] <- c("PRO", iconv("Président-Ouest", to = "UTF-8-MAC"),"RIVIERE-DU-LOUP",8539,71578,47.81,-69.55,3.021966, "2003", "2025-11-22") # merci google IA pourm'aider à traiter mes noms de site avec un accent francophone...
# station_id.phd[5,1:10] <- c("STR", "St-Raphael","TRACADIE",6205,71719,48.01,-64.49, 49.50673, "1977", "2025-04-27")
# # write.csv(station_id.phd, file = "connectivite/data/raw/station_id.phd.csv", row.names = FALSE)
## ok (10 déc. 2026), ajouter des sites au besoin

## télécharger données horaires (10 décembre 2026 fonctionne)
if (!require("data.table")) install.packages("data.table") # ℹ Use the conflicted package to force all conflicts to become errors    ---->>>>  devtools::install_github("r-lib/conflicted")
if (!require("tidyverse")) install.packages("tidyverse") # méta package // gosser avec des suites de caractères, str_replace, [...]
station_id.phd <- read.csv("connectivite/data/raw/station_id.phd.csv") # issu du script "Recherche_station_meteo_ID_v2.0.r"
cur.year <- strsplit(as.character(Sys.Date()), "-")[[1]][1]
years <- (2024:cur.year) # ajouter 2026 en 2026 et dans bind_rows aussi
list.data.format <- c("hourly", "daily", "monthly", "normals") # ajouter boucle pour données d'autres type au besoin
list.data.hourly <- list.data.format[1]
meteoStat.site.year <- list()
for(n in 1:nrow(station_id.phd)) {
  for (i in 1:length(years)) {
    # n<-1
    URL <- paste0("https://data.meteostat.net/", list.data.hourly, "/", years[i],"/", station_id.phd$station_id_MeteoStat[n],".csv.gz")
    temp <- tempfile()
    download.file(url = URL, temp)
    meteoStat.site.year[[i]] <- fread(temp)
  }
  aggr.meteoStat.site <- bind_rows(meteoStat.site.year[[1]], meteoStat.site.year[[2]]) # ajouter 3e année et + (2026, +) ou coder différemment
  write.csv(aggr.meteoStat.site,  paste0("connectivite/data/raw/meteoStat.data.hourly.", station_id.phd$phd.site.UID[n], ".csv"), row.names = FALSE)
}
{
## CADUQUE : télécharger données quotidiennes (22 janvier 2026) 
# list.data.daily <- list.data.format[2]
## for(n in 1:nrow(station_id.phd)) {
##   for (i in 1:length(year)) {
##     # n<-1
##     URL <- paste0("https://data.meteostat.net/", list.data.format[2], "/", year[i],"/", station_id.phd$station_id_MeteoStat[n],".csv.gz")
##     temp <- tempfile()
##     download.file(url = URL, temp)
##     meteoStat.site.year[[i]] <- fread(temp)
##   }
##   aggr.meteoStat.site.daily <- bind_rows(meteoStat.site.year[[1]], meteoStat.site.year[[2]]) # ajouter 3e année et + (2026, +) ou coder différemment
##   write.csv(aggr.meteoStat.site.daily,  paste0("connectivite/data/raw/meteoStat.data.daily.", station_id.phd$phd.site.UID[n], ".csv"), row.names = FALSE)
## }
} # données quotidiennes

# ============================================================================= /
# Initialisation ----
# ============================================================================= /
# Librairies
# -> packages dans le code sourcé "fonctions_phd_vX.R"

# Données, dossier directeur fonctions et à charger directement
# .rs.restartR()
setwd("~/Documents/Doctorat/_R_Stats_PhD")
# charger packages généraux (+ récente version)
fonctions.phd <- list.files("/Users/Aliz/Documents/Doctorat/_R_Stats_PhD/connectivite/scripts/", pattern = "fonctions_phd_v")[-grep("^x.", list.files("/Users/Aliz/Documents/Doctorat/_R_Stats_PhD/connectivite/scripts/", pattern = "fonctions_phd_v"))] # ^ : starts with
source(paste0("/Users/Aliz/Documents/Doctorat/_R_Stats_PhD/connectivite/scripts/", fonctions.phd[sort.list(fonctions.phd, decreasing = T)][1]))

# fichiers "R data serialized" (RDS) à charger directement
# tidy.WTD.data <-readRDS("~/Documents/Doctorat/_R.&.Stats_PhD/connectivite/data/clean/tidy.WTD.data.RDS") # issu du code ci-présent
# tidy.WTD.data.df et tidy.cal.data systématiquement produits avec dernière version de tidy.WTD.data, par concaténation des sous-listes

# ============================================================================= /
# Boucle (brutes -> calibrées, propres) ----
# ============================================================================= /
## préalables pour transformer les fichiers bruts ----
raw.ll.files.pre <- order.list(path = "connectivite/data/raw", pattern = "_odyssey|_hobo|_HOBO|barometric.station") # ordonner avec "barometric.station" en premier, pour ensuite aider à calibrer
raw.ll.files <- filter.raw.file(object.to.filter = raw.ll.files.pre[[1]], path.filtering.object = "connectivite/data/raw/level_logger_calibration_all.csv") # script "fonctions_phd_v3.X.R"
barometric.station <- raw.ll.files.pre[[2]]
cal.data.file.pre <- filter.raw.file(path.filtering.object = "connectivite/data/raw/level_logger_calibration_all.csv") # © AlizéeGirard, script "fonctions_phd_vX.r"
cal.data.file <- uid.to.columns(file.to.restructure = cal.data.file.pre, type = "cal.data") # © AlizéeGirard, script "fonctions_phd_vX.r"

rm(list=c(ls(pattern='.pre')))

## boucle ----
tidy.WTD.data <- list()
s = Sys.time() # compte le temps d'exécution
for (i in 1:length(raw.ll.files)) {
  # i <- X # début des ODYSSEY
  # i <- 5
  print(i)
  raw.ll.files[i]
  
  #### lecture et séparation des données et métadonnées
  raw.ll.files.i.init <- data.metadata(raw.ll.files[i]) # objet temporaire pour ajouter des lignes
  raw.ll.files.i <- metadata(raw.ll.files.i.init)
  
  files.uid.df <- files.uid(raw.ll.files.i.init); rm(raw.ll.files.i.init) # EXPLICATIONS ?
  
  #### ménage de la date et heure
  tz <- zone.tz("/Users/Aliz/Desktop/QGIS/_Connectivite_PhD/Mergin/_Connectivite_PhD_Mergin_20260824/_Connectitite_PhD_Mergin_20260824/Ecotone.restauration.zone.pt.gpkg")
  files.uid.df$tz_orig[i] <- tz
  
  ##### cal.bulleur.list.appendd (liste des cal.data, séparées en bulleur et en données de calibration Odyssey. Si autre marque, la l'élément [[2]] donne juste des NA)
  if (!grepl("barometric.station", raw.ll.files[i])) {
    cal.bulleur.list.appendd <- raw.to.clean_cal.data(cal.data.file, time.zone = tz) # import et nettoyage, bon format de date
    files.uid.df$probe.brand[i] <- cal.bulleur.list.appendd[[1]]$probe.brand
  }
    
  #### créer le level.logger propre 
  # -> sondes de niveau hydrostatique : reste à concatener + calibrer
  # -> sondes de niveau hydrostatique : FIN (enregistrement en .RDS dans cette fonction, utilisation pour calibration des sondes du même site.UID)
  ll.clean <- raw.to.clean_ll(raw.ll.files.i[[1]])  # NOTES : début = installation du puits + 48h de rabattement de la NP / ou non, si puits intallé d'avance, dans quel cas inscrire début officiel - 24h) # fin = heure de retrait // note : données de date en format xlsx ça lit TOUT CROCHE, transformé en csv fonctionne bien
  
  if (!grepl("barometric.station", raw.ll.files[i])) {
    #### concaténation des périodes valides
    ll.cal.pre.i <- concatenate.ll(ll.clean)
    #### calibration des sondes
    tidy.WTD.data[[i]] <- clean.to.calibrated_ll(ll.cal.pre.i)
    files.uid.df$well.uid[i] <- unique(tidy.WTD.data[[i]]$verif.data$well.uid)
  }
  # rm(tz)
}
Sys.time()-s # temps d'exécution de la boucle
# warnings() # vérifier que les erreurs sont tjrs la meme affaire inutile -> incomplete final line, tenté de régler le problème, mais sans succès; 

## stockage LISTE et métadonnées (écrase version précédante) ====
# format .csv du files.uid.df (metadonnées, utile pour des joins)
if("files.uid.df.csv" %in% list.files("connectivite/data/clean"))  { # si TRUE = STOP et warning // si FALSE = continuer la boucle (donc rien, donc IF statement)
  stop("Attention, un fichier du même nom se trouve dans le dossier. En outrepassant cet avertissement, le fichier ancier sera effacé et remplacé.")
} else { write_csv(files.uid.df, file = "connectivite/data/clean/files.uid.df.csv") } # RDS fonctionne mieux avec ma liste que RData// save(ll.clean, file = "connectivite/data/clean/ll.clean.RData") }

# format R des tidy.WTD.data (une liste)
if("tidy.WTD.data.RDS" %in% list.files("connectivite/data/clean"))  { # si TRUE = STOP et warning // si FALSE = continuer la boucle (donc rien, donc IF statement)
  stop("Attention, un fichier du même nom se trouve dans le dossier. En outrepassant cet avertissement, le fichier ancier sera effacé et remplacé.")
} else { 
  saveRDS(tidy.WTD.data, file = "connectivite/data/clean/tidy.WTD.data.RDS") # données originales
  # saveRDS(tidy.WTD.data, file = "connectivite/data/clean/tidy.WTD.data.res.RDS") # données résiduelles compensées pour la relation linéaire (temps ~ pressure)
}

# ============================================================================= /
# Enregistrement RDS (overwrite) ----
# ============================================================================= /
## format tableur LONG des tidy.WTD.data ----
extracted.list_data <- lapply(tidy.WTD.data, `[[`, 1) # tidy.WTD.data[[1]] -> data
# colnames_verif.data.tidy.WTD <- map(extracted.list_data, names) # tidy.WTD.data[[3]] -> verif.data
tidy.WTD.data.df.large <- do.call(rbind, extracted.list_data) # bind_rows identique à rbind, mais ne donne pas de message d'erreur
tidy.WTD.data.df <- tidy.WTD.data.df.large %>%
  pivot_longer(cols = contains("calibrated.value.cm"),
               names_to = "source_calib",
               values_to = "calibrated.value.cm") %>%
  mutate(source_calib = as.factor(gsub("calibrated.value.cm.", "", source_calib))) %>%
  dplyr::filter(!is.na(calibrated.value.cm))
{ ## enregistrement en RDS
  if("etiquette.source_calib.fr.txt" %in% list.files("connectivite/data/clean"))  {
    stop("Attention, un fichier du même nom se trouve dans le dossier. En outrepassant cet avertissement, le fichier ancier sera effacé et remplacé.")
  } else {
    etiquette.source_calib.fr <- 
      'c("blo" = "Mesure manuelle avec le bulleur",
"bs" = "Pression atmosphérique (sonde barométrique in situ)",
"lin" = "Interpolation linéaire (Dataflow Systems PTY Ltd.,2026),
"ms" = "Pression atmosphérique (MeteoStat.org, 2025")'
    writeLines(text = etiquette.source_calib.fr, con = "connectivite/data/clean/etiquette.source_calib.fr.txt")
  }
} ## enregistrement en RDS de la légende pour les graphiques et tableaux ----
# format RDS des tidy.WTD.data.df (formaté en wide-to-long)
if("tidy.WTD.data.df.RDS" %in% list.files("connectivite/data/clean"))  { # si TRUE = STOP et warning // si FALSE = continuer la boucle (donc rien, donc IF statement)
  stop("Attention, un fichier du même nom se trouve dans le dossier. En outrepassant cet avertissement, le fichier ancien sera effacé et remplacé.")
} else { # RDS fonctionne mieux avec ma liste que RData// save(ll.clean, file = "connectivite/data/clean/ll.clean.RData") }
  saveRDS(tidy.WTD.data.df, file = "connectivite/data/clean/tidy.WTD.data.df.RDS") # données originales
  # saveRDS(tidy.WTD.data.df, file = "connectivite/data/clean/tidy.WTD.data.df.res.RDS") # données résiduelles compensées pour la relation linéaire (temps ~ pressure)
}
  
# format tidy des cal.data (formaté en wide-to-long)
extracted.list_verif.data <- lapply(tidy.WTD.data, `[[`, 3) # tidy.WTD.data[[3]] -> verif.data
# colnames_verif.data <- map(extracted.list_verif.data, names) # tidy.WTD.data[[3]] -> verif.data
tidy.cal.data <- do.call(rbind, extracted.list_verif.data)    #   / archive (ligne suivante) : # tidy.cal.data <- tidy.cal.data %>% dplyr::filter(is.na(tidy.cal.data) %>% rowSums() != length(tidy.cal.data)) # enlever les lignes complètement composées de NA (tous les hobo en date du 7 janvier)
# format RDS des tidy.cal.data (formaté en wide-to-long)
if("tidy.cal.data.RDS" %in% list.files("connectivite/data/clean"))  { # si TRUE = STOP et warning // si FALSE = continuer la boucle (donc rien, donc IF statement)
  stop("Attention, un fichier du même nom se trouve dans le dossier. En outrepassant cet avertissement, le fichier ancier sera effacé et remplacé.")
} else { saveRDS(tidy.cal.data, file = "connectivite/data/clean/tidy.cal.data.RDS") } # RDS fonctionne mieux avec ma liste que RData// save(ll.clean, file = "connectivite/data/clean/ll.clean.RData") }

# 16 avril 2026; examination des offsets
extracted.list_verif.data <- lapply(tidy.WTD.data, `[[`, 4) # tidy.WTD.data[[4]] -> offsets Odyssey
offsets <- do.call(rbind, extracted.list_verif.data)
offsets.all <- unnest(offsets, cols = c(offsets, time))
# format RDS des tidy.cal.data (formaté en wide-to-long)
if("20260416_offsets.all.RDS" %in% list.files("connectivite/data/clean"))  { # si TRUE = STOP et warning // si FALSE = continuer la boucle (donc rien, donc IF statement)
  stop("Attention, un fichier du même nom se trouve dans le dossier. En outrepassant cet avertissement, le fichier ancier sera effacé et remplacé.")
} else { saveRDS(offsets.all, file = "connectivite/data/clean/20260416_offsets.all.RDS") } # RDS fonctionne mieux avec ma liste que RData// save(ll.clean, file = "connectivite/data/clean/ll.clean.RData") }
