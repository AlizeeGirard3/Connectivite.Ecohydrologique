#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
#                       Daily weather data cleaning and visualisation
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
# Description -------------------------------------------------------------
##########################################################################-
# Fait par :      Alizée Girard
# Affiliation :   ULaval
# Date création initiale : 2025-05-25
# Date mise à jour : 
# - avril/janvier 2026 -> MAJ : enlevé données journalières et nettoyages pour fitter le data_water.table_all_vX.R
# - 10 décembre 2026 : utilisation -> 
# Pourquoi : TÉLÉCHARGER données annuelles + nettoyer (en prévision usage calibration sonde dans script data_water.table_all_vX.R)
# afficher données de MétéoStat
# [au besoin, faire des analyses sur le jeu de données (corriger pour l'oscillation quotidienne)]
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
# on sait que la pression ne change pas à l’échelle régionale, mais capteurs mauvais a une erreur à cause de la température // 
# et voir les articles sur l’ÉT horaire

# LEXIQUE :
# NP : Nappe phréatique / synonymes : water table
# ECCC/CSSS : Environnement and Climate Change Canada / Canadian Centre for Climate Services 
# tz : time zone, syn. fuseau horaire
# .res = résidus (voir code)

##########################################################################-

# ============================================================================= /
# Initialisation ----
# ============================================================================= /
# Librairies (autres initialisées dans le script sourcé)
if (!require("lubridate")) install.packages("lubridate") # hour()
if (!require("nlme")) install.packages("nlme") # lme()
if (!require("slider")) install.packages("slider") # sélection d'une fenêtre glissante
if (!require("tidyverse")) install.packages("tidyverse")
if (!require("moments")) install.packages("moments") # coefficient d'asymétrie (pour évaluer normalité avec > 5000 observations)
if (!require("sf")) install.packages("sf") # GIS in R

# Données, dossier directeur fonctions et à charger directement
# .rs.restartR()
setwd("~/Documents/Doctorat/_R_Stats_PhD")
# charger packages généraux (+ récente version)
fonctions.phd <- list.files("/Users/Aliz/Documents/Doctorat/_R_Stats_PhD/connectivite/scripts/", pattern = "fonctions_phd_v")[-grep("^x.", list.files("/Users/Aliz/Documents/Doctorat/_R_Stats_PhD/connectivite/scripts/", pattern = "fonctions_phd_v"))] # ^ : starts with
source(paste0("/Users/Aliz/Documents/Doctorat/_R_Stats_PhD/connectivite/scripts/", fonctions.phd[sort.list(fonctions.phd, decreasing = T)][1]))
source("/Users/Aliz/Documents/Doctorat/_R_Stats_PhD/general.scripts/scripts/fonctions_generales.R") # month.df

# ============================================================================= /
#  MeteoStat data (once a year : download and overwrite) ----
# ============================================================================= /
# avant 2026-12-10 c'était encore le bordel; fonction trouvée dans fonctions_phd_v3.1.R, déménagée ici + inscrit version fonctions_phd_v3.2.R
# COMMENT/UNCOMMENT HERE (next line)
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
    # i<-3
    URL <- paste0("https://data.meteostat.net/", list.data.hourly, "/", years[i],"/", station_id.phd$station_id_MeteoStat[n],".csv.gz")
    temp <- tempfile()
    download.file(url = URL, temp)
    meteoStat.site.year[[i]] <- fread(temp)
  }
  aggr.meteoStat.site <- bind_rows(meteoStat.site.year) # ajouter 3e année et + (2026, +) ou coder différemment
  write.csv(aggr.meteoStat.site,  paste0("connectivite/data/raw/meteoStat.data.hourly.", station_id.phd$phd.site.UID[n], ".csv"), row.names = FALSE)
}
{
## CADUQUE : télécharger données quotidiennes (22 janvier 2026)
# list.data.daily <- list.data.format[2]
## for(n in 1:nrow(station_id.phd)) {
##   for (i in 1:length(year)) {
##     # n<-1
##     URL <- paste0("https://data.meteostat.net/", list.data.daily, "/", year[i],"/", station_id.phd$station_id_MeteoStat[n],".csv.gz")
##     temp <- tempfile()
##     download.file(url = URL, temp)
##     meteoStat.site.year[[i]] <- fread(temp)
##   }
##   aggr.meteoStat.site.daily <- bind_rows(meteoStat.site.year) # ajouter 3e année et + (2026, +) ou coder différemment
##   write.csv(aggr.meteoStat.site.daily,  paste0("connectivite/data/raw/meteoStat.data.daily.", station_id.phd$phd.site.UID[n], ".csv"), row.names = FALSE)
## }
} # données quotidiennes
# COMMENT/UNCOMMENT HERE (previous line)

# ============================================================================= /
# Lecture, agglomération des données ----
# ============================================================================= /
# listes de données
weather.files <- list.files(path = "connectivite/data/raw", pattern = "meteoStat.data.", full.names = T) # issus directement de MeteoStat, script "recherche_station_meteo_ID_v2.0.r"
# https://dev.meteostat.net/parameters
# https://dev.meteostat.net/formats.html
# https://dev.meteostat.net/faq.html
zones <- read_sf("/Users/Aliz/Desktop/QGIS/_Connectivite_PhD/Mergin/_Connectivite_PhD_Mergin_20260824/_Connectitite_PhD_Mergin_20260824/Ecotone.restauration.zone.pt.gpkg") %>% # couche géomatique (QGIS) à laquelle référer avec la fonction read_sf("")
  as.data.frame(zones) %>% 
  dplyr::filter(descriptio == "Site confirmé")
station_id.phd <- read.csv("connectivite/data/raw/station_id.phd.csv") # issu du script "Recherche_station_meteo_ID_v2.0.r", trouver "station.name"

# consigne de données
weather.data.list <- list()

# boucle pour chaque site, agglomérer les onglets pertinents
for(file.no in 1:length(weather.files)) {
  file.step <- weather.files[file.no]
  site.uid <- iconv(str_extract(file.step, "(?<=(hourly|daily)\\.).*(?=\\.csv)"), to = "UTF-8-MAC") # merci à Google IA... C'est compliqué les regex /  # merci google IA pour m'aider à traiter mes noms de site avec un accent francophone...
  coords <- c(zones$latitude[zones$site.uid==site.uid], zones$longitude[zones$site.uid==site.uid]) # extraire la bonne lat, long selon le nom du site
  tz <- tz_lookup_coords(coords[1], coords[2], method = "fast", warn = FALSE) # trouver le UTC selon la lat long
  
  weather.pre <- read.csv(file.step)
  weather <- weather.pre %>% 
    mutate(station.name = station_id.phd$station_name[station_id.phd$phd.site.UID == site.uid],
           "site.uid" = site.uid,
           "tz" = tz,
           date.time = make_datetime(year, month, day, hour, tz = tz) + 1) # +1 SECONDE pour éviter les arrondissements
  
  weather.data.list[[file.no]] <- weather # placer dans la liste de recueil des fichiers, à l'endroit "file.no"
}

# joindre les données 
tidy.weather.data.raw <- weather.data.list %>%
  map(~ .x %>% mutate(across(everything(), as.character))) %>% # d'abord, tout en caractères, car classe des NA en arrière plan posait problème
  reduce(full_join, na_matches = "na") %>% # précision de la gestion des NA pour débugger (voir code débuggage ci-dessous), cela ajoutait 13 lignes autrement; merci à GoogleIA pour l'aide au débuggage
  mutate(pres.kpa = as.numeric(pres)/10) %>%  # pression donnée en hPa (hectopascal). 1 hPa = 0,1 kPa. Example: convert 15 hPa to kPa: 15 hPa = 15 × 0.1 kPa = 1.5 kPa
  select(site.uid, station.name, pres.kpa, pres_source, everything(), -"pres") # avant nécessitait "-X" mais non nécessaire en date du 2026-12-10

# ============================================================================= /
# Relation pression atmophérique ~ température ambiante ----
# ============================================================================= /
## transformations ----
tidy.weather.data.raw.1 <- tidy.weather.data.raw %>% 
  mutate(across(c(temp, pres.kpa),
                ~ scale(as.numeric(.x)),
                .names = "{.col}.std")) %>% 
  # # vérfication, standardisation manuelle, sans scale(), donne mm chose 14 avril 2026 √
  # mutate(pres.kpa.mean = mean(pres.kpa, na.rm = T)) %>% 
  # mutate(pres.kpa.sd = sd(pres.kpa, na.rm = T)) %>% 
  mutate(across(station.name, as.factor)) # %>% 
  # mutate(hour = lubridate::hour(date.time.SiteTZ))

## analyse de corrélation sur l'ensemble du jeux de données ----
cor.test(tidy.weather.data.raw.1$temp.std, tidy.weather.data.raw.1$pres.kpa.std, method = "spearman")
# Spearman's rank correlation rho
# 
# data:  tidy.weather.data$temp and tidy.weather.data$pres
# S = 5.3203e+13, p-value < 2.2e-16
# alternative hypothesis: true rho is not equal to 0
# sample estimates:
#         rho 
# -0.03509721 
# Un rho de -0,035 signifie que la température n'explique quasiment aucune variation de la pression dans ce jeu de données précis

# ## analyse de corrélation sur 24h  ----
# df_24h <- tidy.weather.data.raw.1 %>%
#   arrange(date.time.UTC.0) %>% # refaire, caduque
#   mutate(
#     # calcul de la corrélation sur une fenêtre glissante de 24h
#     cor_glissante = slide2_dbl(
#       .x = temp.std, 
#       .y = pres.kpa.std, 
#       .f = ~cor(.x, .y, method = "spearman"),
#       .before = 24,
#       .complete = TRUE
#     )
#   )
# summary(df_24h$cor_glissante)
# # Min. 1st Qu.  Median    Mean 3rd Qu.    Max.    NA's 
# #   -1.00   -0.71   -0.33   -0.22    0.23    1.00   37748 
# #     Médiane à -0.33 : La relation est globalement négative (la pression baisse quand il fait chaud), ce qui valide votre capteur.
# #     Min à -1.00 : Certains jours, la corrélation est parfaite (thermique pure).
# #     Max à +1.00 : Certains jours, la pression monte avec la température 
# #     Moyenne à -0.22 : C'est bien plus significatif que le -0.03 global, car cela montre l'effet thermique quotidien moyen

## correction de l'effet température, calcul des résidus de modèle pres~temp ----
### i. vérification de la distribution de la variable réponse ----
hist(tidy.weather.data.raw.1$pres.kpa)
ks.test(x = tidy.weather.data.raw.1$pres.kpa, y = 'pnorm', alternative = 'two.sided')
qqnorm(tidy.weather.data.raw.1$pres.kpa)
qqline(tidy.weather.data.raw.1$pres.kpa)
# shapiro.test(tidy.weather.data$pres.kpa) # + de 5000 données, non-normal presque automatiquement
# est-ce donc "assez" normal ?, coefficient d'asymétrie (pckg moments) :
skewness(tidy.weather.data.raw.1$pres.kpa, na.rm = TRUE)
# [1] -0.519292
# La décision statistique (selon google IA) :
# si Test T ou une Régression Linéaire : ignorer ce résultat; théorème central limite compense largement une asymétrie de -0.52

### ii. mod.climate -----
plot(tidy.weather.data.raw.1$pres.kpa.std, tidy.weather.data.raw.1$temp.std)
mod.climate.0 <- lm(pres.kpa.std ~ temp.std,
                    data = tidy.weather.data.raw.1, 
                    na.action = na.exclude) 

mod.climate.1 <- lme(pres.kpa.std ~ temp.std, 
                     random = ~ 1 | station.name, 
                     data = tidy.weather.data.raw.1, 
                     na.action = na.exclude)
summary(mod.climate.1)
#### summary mod.climate.1 ----
# Linear mixed-effects model fit by REML
# Data: tidy.weather.data.tr 
# AIC      BIC    logLik
# 191262 191298.5 -95627.02
# 
# Random effects:
#   Formula: ~1 | station.name
# (Intercept)  Residual
# StdDev:  0.09301493 0.9962314
# 
# Fixed effects:  pres.kpa.std ~ temp.std 
# Value  Std.Error    DF   t-value p-value
# (Intercept)  0.00050454 0.04666514 67557  0.010812  0.9914
# temp.std    -0.03410255 0.00382762 67557 -8.909600  0.0000
# Correlation: 
#   (Intr)
# temp.std 0     
# 
# Standardized Within-Group Residuals:
#   Min          Q1         Med          Q3         Max 
# -5.37124448 -0.55194908  0.06653494  0.65633898  3.43461339 
# 
# Number of Observations: 67562
# Number of Groups: 4 
#### fin summary mod.climate.1 ----

mod.climate.2 <- lm(pres.kpa.std ~ temp.std + 
                      as.factor(hour) +
                      station.name,
                    data = tidy.weather.data.raw.1,
                    na.action = na.exclude)

mod.climate.3 <- lm(pres.kpa.std ~ 
                      temp.std + 
                      as.factor(hour),
                    data = tidy.weather.data.raw.1, 
                    na.action = na.exclude)
summary(mod.climate.3)
#### summary mod.climate.3 ----
# Call:
#   lm(formula = pres.kpa.std ~ temp.std + hour, data = tidy.weather.data.tr)
# 
# Residuals:
#   Min      1Q  Median      3Q     Max 
# -5.4397 -0.5480  0.0677  0.6634  3.5227 
# 
# Coefficients:
#                Estimate Std. Error t value Pr(>|t|)    
# (Intercept)  0.0255653  0.0074891   3.414 0.000641 ***
#   temp.std    -0.0304565  0.0038622  -7.886 3.17e-15 ***
#   hour        -0.0022241  0.0005589  -3.979 6.92e-05 ***
#   ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Residual standard error: 0.9994 on 67559 degrees of freedom
# (3622 observations deleted due to missingness)
# Multiple R-squared:  0.001271,	Adjusted R-squared:  0.001242 
# F-statistic:    43 on 2 and 67559 DF,  p-value: < 2.2e-16
#### fin summary mod.climate.3 ----

### iii. sélection de modèle ----
AIC(mod.climate.0, mod.climate.1, mod.climate.2, mod.climate.3)
# df       AIC
# mod.climate.0  3 191667.54
# mod.climate.1  4 191262.04
# mod.climate.3 26 191572.58

### iv. vérification des suppositions ----
plot(mod.climate.1) # pas tant hétéroscédastique
hist(residuals(mod.climate.1)) # ça a l'air normal, même si légère asymétrie à gauche
skewness(na.omit(residuals(mod.climate.1))) # asymétrie modérée

### v. résidus de pression enregistré pour calibrer sondes ----
# explications : pression résiduelle + moyenne (pour revenir aux données bruttes et non centrées-réduites),
# signifie pression non-expliquée par le modèle mod.climate.1, comportant l'effet de la station ou de la température) 
# calibration des sondes, voir les fonctions (fonctions_phs_v3.1.R) et le traitement complet des sondes 
# (data_water.table_all_v3.1.R) pour la calibration utilisant ces données corrigée (implantée 13 avril 2026)
# tidy.weather.data.raw.2 <- tidy.weather.data.raw.1 %>% 
#   mutate(pres.kpa.res = 
#            (residuals(mod.climate.1) * 
#               sd(tidy.weather.data.raw.1$pres.kpa, na.rm = T)) +
#            mean(tidy.weather.data.raw.1$pres.kpa, na.rm = T)) %>%
#   # vérif : données originales donnent la même valeur (pres.kpa.res et pres.kpa.res.2)
#   # mutate(pres.kpa.res.2 =
#   #          (residuals(mod.climate.1) * pres.kpa.sd) + pres.kpa.mean)
#   select(site.uid, station.name, pres.kpa, pres.kpa.res, everything(), -c(temp.std, pres.kpa.std)) # enlever colonnes inutiles (temporaires, utilisées pour la régression linéaire seulement)
# voir résultat -> output/documents/20260414_tests.pres.res.kpa/water.table_visualisation_resMOD.1.pdf
# pas super satisfaisant, test mod.3

tidy.weather.data.raw.2 <- tidy.weather.data.raw.1 %>% 
  mutate(pres.kpa.res = 
           (residuals(mod.climate.3) * 
              sd(tidy.weather.data.raw.1$pres.kpa, na.rm = T)) +
           mean(tidy.weather.data.raw.1$pres.kpa, na.rm = T)) %>%
  # vérif : données originales donnent la même valeur (pres.kpa.res et pres.kpa.res.2)
  # mutate(pres.kpa.res.2 =
  #          (residuals(mod.climate.1) * pres.kpa.sd) + pres.kpa.mean)
  select(site.uid, station.name, pres.kpa, pres.kpa.res, everything(), -c(temp.std, pres.kpa.std)) # enlever colonnes inutiles (temporaires, utilisées pour la régression linéaire seulement)

# ============================================================================= /
# Nettoyage final (originales et .res) ----
# ============================================================================= /
## .res ----
# nettoyage de date et heures, préparation pour ouvrir données propres dans fonctions_phd_v3.2.R direct (usage dans data_WT_all_v3.1.R)
tidy.weather.data.raw.3 <- tidy.weather.data.raw.2 %>% 
  mutate(date.time = paste(year, month, day, hour))
tidy.weather.data.raw.3$date.time <- ymd_h(tidy.weather.data.raw.3$date.time, tz = tz) + 1
tidy.weather.data.raw.4 <- tidy.weather.data.raw.3 %>%
  select(date.time, everything(), -c("year", month, day, hour, "wdir","wdir_source","wspd","wspd_source","cldc","cldc_source","coco","coco_source")) %>%  # ajuster la date et l'heure et ajout d'une seconde, sinon, les données 00:00:00 étaient effacées !
  rename_all(~ paste0(.x, ".ms")) %>% # ajout de ".ms" pour identifier les colonnes issues de MeteoStat
  # convertir au bon format de date et manip de colonnes (idem aux infos temporelles de fichier de sonde) / date.time.UTC selon norme iso
  mutate(date.time.UTC.0.pre = with_tz(ymd_hms(date.time.ms, tz = tz), tzone = "GMT")) # les heures sont ainsi ramenées à UTC +0 / ceci écrase la colonne du mm nom
tidy.weather.data.raw.5 <- tidy.weather.data.raw.4 %>%  # enlever l'espace entre date et heure (ISO 8601)
  mutate(date.time.UTC.0.pre.1 = str_replace(date.time.UTC.0.pre, " ", "T")) %>%
  select(date.time.ms, date.time.UTC.0.pre, date.time.UTC.0.pre.1, everything())
tidy.weather.data.raw.5$date.time.UTC.0 <- str_replace_all(tidy.weather.data.raw.5$date.time.UTC.0.pre.1, "00:01","00:01Z") # ajouter le Z à la fin (ISO 8601)
tidy.weather.data.res <- tidy.weather.data.raw.5 %>% 
  select(date.time.ms, date.time.UTC.0, everything()) %>% 
  select(!c(date.time.UTC.0.pre, date.time.UTC.0.pre.1))

## originales ----
# nettoyage de date et heures, préparation pour ouvrir données propres dans fonctions_phd_v3.2.R direct (usage dans data_WT_all_v3.1.R)
tidy.weather.data.raw.i <- tidy.weather.data.raw %>% 
  mutate(date.time = paste(year, month, day, hour))
tidy.weather.data.raw.i$date.time <- ymd_h(tidy.weather.data.raw.i$date.time, tz = tz) + 1
tidy.weather.data.raw.ii <- tidy.weather.data.raw.i %>%
  select(date.time, everything(), -c("year", month, day, hour, "wdir","wdir_source","wspd","wspd_source","cldc","cldc_source","coco","coco_source")) %>%  # ajuster la date et l'heure et ajout d'une seconde, sinon, les données 00:00:00 étaient effacées !
  rename_all(~ paste0(.x, ".ms")) %>% # ajout de ".ms" pour identifier les colonnes issues de MeteoStat
  # convertir au bon format de date et manip de colonnes (idem aux infos temporelles de fichier de sonde) / date.time.UTC selon norme iso
  mutate(date.time.UTC.0.pre = with_tz(ymd_hms(date.time.ms, tz = tz), tzone = "GMT")) # les heures sont ainsi ramenées à UTC +0 / ceci écrase la colonne du mm nom
tidy.weather.data.raw.iii <- tidy.weather.data.raw.ii %>%  # enlever l'espace entre date et heure (ISO 8601)
  mutate(date.time.UTC.0.pre.1 = str_replace(date.time.UTC.0.pre, " ", "T")) %>%
  select(date.time.ms, date.time.UTC.0.pre, date.time.UTC.0.pre.1, everything())
tidy.weather.data.raw.iii$date.time.UTC.0 <- str_replace_all(tidy.weather.data.raw.iii$date.time.UTC.0.pre.1, "00:01","00:01Z") # ajouter le Z à la fin (ISO 8601)
tidy.weather.data.originales <- tidy.weather.data.raw.iii %>% 
  select(date.time.ms, date.time.UTC.0, everything()) %>% 
  select(!c(date.time.UTC.0.pre, date.time.UTC.0.pre.1))

# ============================================================================= /
# Enregistrement final (originales et .res) ----
# ============================================================================= /
## version résiduelle (.res) ----
# si fichier n'existe pas déjà :
# filter la base de données, recréer des fichier distincts par site.uid, stocker dans data/clean
# sinon, arrêt et avertissement
URLs.list <- vector()
site.uids <- unique(tidy.weather.data.res$site.uid.ms)
for (site in 1:length(site.uids)) {
  URLs.list[site] <- paste0("meteoStat.data.hourly.res.", unique(tidy.weather.data.res$site.uid.ms)[site], ".csv")
}
if(any(URLs.list %in% list.files("connectivite/data/clean")))  { # si TRUE = STOP et warning // si FALSE = continuer la boucle (donc rien, donc IF statement)
  stop("Attention, un fichier du même nom se trouve dans le dossier. En outrepassant cet avertissement, le fichier ancier sera effacé et remplacé.")
} else { 
  for (j in 1:length(site.uids)) {
    # j<-1
    tidy.weather.data.j <- tidy.weather.data.originales %>% 
      dplyr::filter(site.uid.ms == site.uids[j]) %>% 
      select(-site.uid.ms)
    write.csv(tidy.weather.data.j,  paste0("connectivite/data/clean/meteoStat.data.hourly.", site.uids[j], ".res.csv"), row.names = FALSE)
  }
}

## version originale ----
URLs.list <- vector()
site.uids <- unique(tidy.weather.data.originales$site.uid.ms)
for (site in 1:length(site.uids)) {
  URLs.list[site] <- paste0("meteoStat.data.hourly.", unique(tidy.weather.data.originales$site.uid.ms)[site], ".csv")
}
if(any(URLs.list %in% list.files("connectivite/data/clean")))  { # si TRUE = STOP et warning // si FALSE = continuer la boucle (donc rien, donc IF statement)
  stop("Attention, un fichier du même nom se trouve dans le dossier. En outrepassant cet avertissement, le fichier ancier sera effacé et remplacé.")
} else {
  for (j in 1:length(site.uids)) {
    # j<-1
    tidy.weather.data.j <- tidy.weather.data.originales %>%
      dplyr::filter(site.uid.ms == site.uids[j]) %>%
      select(-site.uid.ms)
    write.csv(tidy.weather.data.j,  paste0("connectivite/data/clean/meteoStat.data.hourly.", site.uids[j], ".csv"), row.names = FALSE)
  }
}

# ============================================================================= /
# Autres tests ----
# ============================================================================= /
# mm données que sur ECCC en ligne ?
tidy.weather.data.beauport.oct.2025 <- tidy.weather.data %>% 
  dplyr::filter(station.name == "BEAUPORT",
                date.time.SiteTZ >= "2025-10-01",
                date.time.SiteTZ <= "2025-10-30") # mm valeurs que sur Environnement Canada mm date (26 janvier 2026)
# différence que sur ECCC pas de données de pression...
# oui..
