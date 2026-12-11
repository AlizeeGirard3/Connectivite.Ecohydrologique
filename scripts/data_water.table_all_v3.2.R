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
  # i <- 72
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
# 2026-12-10: 1.351066 mins, 183 fichiers de série chronologique
# warnings() # vérifier que les erreurs sont tjrs la meme affaire inutile 
#-> incomplete final line, tenté de régler le problème, mais sans succès; 
#-> parfois aussi des erreurs de parse (date/heure invalide, quelques lignes sur l'ensemble des données horaire != grave)

## stockage LISTE et métadonnées (écrase version précédante) ====
# format .csv du files.uid.df (metadonnées, utile pour des joins)
if("files.uid.df.csv" %in% list.files("connectivite/data/clean"))  { # si TRUE = STOP et warning // si FALSE = continuer la boucle (donc rien, donc IF statement)
  stop("Attention, un fichier du même nom se trouve dans le dossier. En outrepassant cet avertissement, le fichier ancier sera effacé et remplacé.")
} else { 
  write_csv(files.uid.df, file = "connectivite/data/clean/files.uid.df.csv") 
  } # RDS fonctionne mieux avec ma liste que RData// save(ll.clean, file = "connectivite/data/clean/ll.clean.RData") }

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
} else { 
  saveRDS(tidy.cal.data, file = "connectivite/data/clean/tidy.cal.data.RDS") 
  } # RDS fonctionne mieux avec ma liste que RData// save(ll.clean, file = "connectivite/data/clean/ll.clean.RData") }

# 16 avril 2026; examination des offsets
extracted.list_verif.data <- lapply(tidy.WTD.data, `[[`, 4) # tidy.WTD.data[[4]] -> offsets Odyssey
offsets <- do.call(rbind, extracted.list_verif.data)
offsets.all <- unnest(offsets, cols = c(offsets, time))
# format RDS des tidy.cal.data (formaté en wide-to-long)
if("20260416_offsets.all.RDS" %in% list.files("connectivite/data/clean"))  { # si TRUE = STOP et warning // si FALSE = continuer la boucle (donc rien, donc IF statement)
  stop("Attention, un fichier du même nom se trouve dans le dossier. En outrepassant cet avertissement, le fichier ancien sera effacé et remplacé.")
} else { 
  saveRDS(offsets.all, file = "connectivite/data/clean/20260416_offsets.all.RDS") 
  } # RDS fonctionne mieux avec ma liste que RData// save(ll.clean, file = "connectivite/data/clean/ll.clean.RData") }
