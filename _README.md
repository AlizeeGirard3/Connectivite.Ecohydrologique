---
output:
  pdf_document: default
  html_document: default
editor_options: 
  markdown: 
    wrap: 72
---

# IMPORTANT :

voir /Épreuves de fin de thèse/\_Rédaction/Articles pour le fichier
\_AG_PhD_article_first_drafts dans lequel j'ai commencé à inscrire la
méthodologie d'analyse. \# Notes analyses à faire BACI : VOIR COURS 8
diapo 20-2 bayésien

# Nom dépôt

Dépôt de code complet de mon projet de doctorat. Version(s) de R :
2026.05.1+225 (2026.05.1+225)

# Ressources

## QGIS Python API [application programming interface]:

- <https://qgis.org/pyqgis/3.40/index.html>

# exemple :

# Commencer par une petite description du README lui-même avec un numéro de version.

Fichier généré le XXXXXXX par XXXXXX, version XX

INFORMATIONS GÉNÉRALES \# Des informations sur le projet dans son
ensemble. \# Vous pouvez décrire aussi le but de l'étude \# (étude
d'impact, évaluation, conservation, projet citoyen, etc.) 1. Titre de la
base de données: Restauration des processus écohydrologiques à l'échelle
du paysage - Tourbières extraites comme modèle de recherche 2.
Information des auteurs Chercheuse correspondante Nom: Alizée Girard
Institution: Université laval, Québec, Québec, Canada Courriel:
[alizee.girard.1\@ulaval.ca](mailto:alizee.girard.1@ulaval.ca){.email}
Co-investigatrice 1 Nom: Line Rochefort (directrice) Institution:
Université laval, Québec, Québec, Canada Co-investigateur 2 Nom: Sylvain
Jutras (co-directeur) Institution: Université laval, Québec, Québec,
Canada 3. Date de collecte des données : 2024-2027 4. Localisation
géographique de la collecte des données : Provinces du Québec et du
Nouveau-Brunswick (Est du Canada) 5. Sources de financement ayant
soutenu la collecte des données : CSPMA, CRSNG, Famille Fafard 6.
Citation recommandée pour cet ensemble de données : Girard, A. 2028.
Données du projet "Restauration des processus écohydrologiques à
l'échelle du paysage - Tourbières extraites comme modèle de recherche"
Mots-clé \# Paysage fragmenté, Restauration hydrologique, Écotone,
Connectivité écologique, Science des systèmes complexes, Fonctions et
services écosystémiques, Cycle du carbone, Toposéquence, Processus
hydrologique, Habitat de la sphaigne License \# Type de licence pour les
données. Souvent différent du code source. (à venir) \# Par exemple, les
données pourraient être sous CC-BY 4.0 et \# le code sous GNU V3. Vous
devriez discuter de cela avec vos collègues.

https://mitcommlab.mit.edu/broad/commkit/file-structure/

APERÇU DES DONNÉES ET DES FICHIERS 1. Description of dataset 2. Liste
des fichiers : **fichier :** microtopo.xlsx/.csv\
**script de nettoyage:** REMPLIR ICI\
**REMLIR ICI : descr tableau** \| lat \| long \| Commentaire 1 \|
Commentaire 2 \| \|---\|---\|---\|---\| \| EPSG : 4269, NAD83 \| REMPLIR
ICI \| REMPLIR ICI \| REMPLIR ICI \| \|---\|---\|---\|---\| \| **Fichier
traité** \| **Commentaire 1** \| **Commentaire 2** \| **Commentaire 2**
\| \| REMPLIR ICI \| REMPLIR ICI \| REMPLIR ICI \| REMPLIR ICI \|

3.  Scripts \| Structure de fichiers \| Usage : 3.1. Scripts,
    nomenclature Localisation :
    \~/Documents/Doctorat/\_R_Stats_PhD/connectivite/scripts
    Nomenclature : · "data_X.R" : nettoyage/extraction initial·e ·
    "visalstion_X.R" : graphiques · "analysis_X.R" : analyses ·
    "fonction_X.R" : fonctions réutilisables · "x.archive_X.R" :
    caduque, pour archives

3.2. Structure de fichiers, nomenclature

- \~/OneDrive-UniversitéLaval/\_FIELD_LAB.WORK/\_Feuilles_données_pas_local

  - Pour prise de données bruttes, possibilité d'accorder accès à mes
    auxiliaires

  - \~/Documents/Doctorat/\_R_Stats_PhD/connectivite/data

    - Pour stockage local (redondance) et travail dans R

3.2. Structure de fichiers, nomenclature
- Arborescence des dossiers : Structure :x
  
3.3. Usage des fichiers et codes : 00. modifier à la source
(/Users/Aliz/Library/CloudStorage/OneDrive-UniversitéLaval/\_FIELD_LAB.WORK/\_Feuilles_données_pas_local)
0. transférer localement à l'aide des scripts respectifs
(/Users/Aliz/Documents/Doctorat/\_R_Stats_PhD/connectivite/data/raw) 1.
toujours rouler les scripts à partir du nettoyage, vers les analyses
1.1. pour les analyses subséquentes en laboratoire (peat, tree.core),
rouler data_sites_all.R pour joindre les nouveaux UID annuels et les UID
déjà analysés [...] Poursuivre le protocole d'usage

X.X.n. data_water.table_all.vX.R 
-> météo journalière : tous sites dans station.ID.phd
-> télécharger données annuelles (environ 1 mois de délais) sur météo stat (manuellement, spécifier plage de dates, bon nom, remplacer fichiers précédants)
-\> données bruttes (terrain) = -\>
travail dans le tableur brut :
/Users/Aliz/Library/CloudStorage/OneDrive-UniversitéLaval/\_FIELD_LAB.WORK/\_Feuilles_données_pas_local/
-\> extraire en-tête (nom de colonnes) + LIGNES complètes finales et
coller dans
Users/Aliz/Documents/Doctorat/*R_Stats_PhD/connectivite/data/raw/level_logger_calibration_all.csv
en vérifiant la compatibilité des colonnes (supprimer le doublon
d'en-tête ensuite) -\> rouler script data_water.table_all_v3.X.R -\>
enregistrer les données (écraser evrsions précédantes, ou ajouter le
préfixe "x.preaaaammjj*" pour conserner en archive) -\> rouler
visualstion_water.table_v4.Rmd

INFORMATIONS MÉTHODOLOGIQUES \# Décrire ici les informations
méthodologiques de la collecte de données. Les formats de prise de
données numériques diffèrent des formats finaux de données tidy pour
usage dans les analyses (le temps de prise de données-terrain doit être
optimisé). Voir les protocoles [...].

INFORMATIONS SPÉCIFIQUES AUX DONNÉES POUR : \# Pour chaque base de
données, vous pouvez spécifier ce qui se retrouve à l'intérieur. 1.
Nombre de variables : 2. Nombre de cas ou rangées : 3. Liste des
variables : 4. Codes de données manquants : 5. Abréviations utilisées :
6. Autres informations pertinentes :

RÉFÉRENCES \# Vous pouvez ajouter des références à d'autres données ou
dépositaire de données"
