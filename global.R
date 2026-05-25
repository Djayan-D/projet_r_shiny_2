# ==============================================================================
# global.R — Naolib Live | Prochains passages TAN en temps réel
# ==============================================================================

# ------------------------------------------------------------------------------
# 1. LIBRAIRIES
# ------------------------------------------------------------------------------

library(shiny)
library(dplyr)
library(tidyr)
library(shinythemes)
library(rAmCharts)
library(DT)
library(leaflet)
library(shinyWidgets)
library(shinyBS)
library(shinyjs)
library(httr)
library(data.table)
library(pipeR)

`%ni%` <- Negate(`%in%`)
`%||%`  <- function(x, y) if (!is.null(x) && length(x) > 0) x else y





# ------------------------------------------------------------------------------
# 2. DONNÉES STATIQUES GTFS
# ------------------------------------------------------------------------------

## Source  : ZIP GTFS TAN Naolib - Open Data Nantes Métropole
## Dataset : 244400404_transports_commun_naolib_nantes_metropole_gtfs
## URL     : https://data.nantesmetropole.fr/api/explore/v2.1/catalog/datasets/
##           244400404_transports_commun_naolib_nantes_metropole_gtfs/files/
##           0cc0469a72de54ee045cb66d1a21de9e
##
## Ces données sont chargées depuis des fichiers CSV locaux (www/) plutôt que
## téléchargées dynamiquement via l'API à chaque lancement. Ce choix est justifié
## par la nature même du format GTFS : il s'agit d'horaires théoriques planifiés,
## mis à jour seulement 1 à 2 fois par an (rentrée scolaire de septembre,
## éventuellement janvier). Télécharger et dézipper un fichier de ~16 Mo à chaque
## démarrage de l'application introduirait un délai de plusieurs secondes sans
## aucune valeur ajoutée, puisque les données n'auraient pas changé.
##
## Les informations temps réel (prochains passages) sont elles récupérées
## dynamiquement via l'API open.tan.fr - voir section 3.
##
## Pour mettre à jour les données statiques (nouvelle rentrée scolaire) :
##   1. Télécharger le nouveau ZIP GTFS depuis l'URL ci-dessus
##   2. Extraire stops.txt, trips.txt et stop_times.txt
##   3. Relancer le script d'enrichissement pour régénérer stops_enriched.csv
##      et freq_horaire.csv
##   4. Remplacer les fichiers dans www/


    #----- 2.1. Importer les données qui concernent les arrêts -----

base_arrets <- fread("www/stops_enriched.csv",
                     encoding   = "UTF-8",
                     colClasses = list(
                       character = c("stop_id","stop_name","lignes","dom_type"),
                       numeric   = c("stop_lat","stop_lon")
                     )) |>
  mutate(nb_lignes = sapply(strsplit(lignes, "\\|"),
                            function(x) sum(nchar(trimws(x)) > 0)))



    #----- 2.2. Importer les données qui concernent les lignes -----

base_routes <- fread("www/routes_clean.csv", encoding = "UTF-8")



    #----- 2.3. Importer les données sur le temps d'attente -----

## Intervalle moyen d'attente par heure (calculé depuis stop_times.txt du GTFS)

base_freq_horaire <- fread("www/freq_horaire.csv", encoding = "UTF-8")



    #----- 2.4. Définir les noms d'arrêts (proprement) -----

## Labels selectInput : "Nom arrêt - ID", triés alphabétiquement

arrets_choices <- setNames(
  base_arrets$stop_id,
  paste0(base_arrets$stop_name, " - ", base_arrets$stop_id)
)
arrets_choices <- arrets_choices[order(names(arrets_choices))]



    #----- 2.5. "Calculer" les données dérivées pour les graphiques stat -----

    #----- 2.5.1. Top 25 lignes par nb d'arrêts desservis -----

## Pas conservé au final

# lignes_vec <- trimws(unlist(strsplit(base_arrets$lignes, "\\|")))
# 
# lignes_vec <- lignes_vec[nchar(lignes_vec) > 0]
# 
# base_arrets_par_ligne <- as.data.frame(table(Ligne = lignes_vec)) |>
#   rename(Nb_arrets = Freq) |>
#   arrange(desc(Nb_arrets)) |>
#   head(25)



    #----- 2.5.2. Top 15 hubs (arrêts avec le plus de lignes différentes) -----

base_top_correspondances <- base_arrets |>
  arrange(desc(nb_lignes)) |>
  distinct(stop_name, .keep_all = TRUE) |>
  select(Arret = stop_name, Nb_lignes = nb_lignes) |>
  head(15)





# ------------------------------------------------------------------------------
# 3. APPEL API - open.tan.fr (temps réel TAN Naolib)
# ------------------------------------------------------------------------------

## Source    : API JSON temps réel TAN Naolib - https://open.tan.fr
## Opérateur : SEMITAN / Naolib
##
## Endpoint utilisé :
##   GET http://open.tan.fr/ewp/tempsattente.json/{codeLieu}
##
## Paramètre de chemin : codeLieu  (string) - Code court de la zone d'arrêt 
## (stop_id GTFS, location_type=1), ex : "COMM", "CRQU", "HALV"
##
## Authentification : aucune clé requise (API publique ouverte)
##
## Format de retour : tableau JSON, ex :
##   [
##     { "sens"     : 1,
##       "terminus" : "Orvault Grand Val",
##       "temps"    : "7mn",
##       "tempsReel": "true", <- STRING "true"/"false", pas un booléen JSON !
##       "ligne"    : { "numLigne": "2", "typeLigne": 1 },
##       "arret"    : { "codeArret": "CRQU1" }
##     }, ...
##   ]
##
## Note : le champ typeLigne n'est pas fiable pour déterminer le mode de transport
## (ex: la ligne 2 tram retourne typeLigne=1). On utilise numLigne à la place :
##   tram    : numLigne %in% c("1","2","3")
##   navibus : numLigne commence par "N"
##   chrono  : numLigne commence par "C"
##   bus     : tous les autres cas
##
## Fréquence de mise à jour : ~30 secondes
## Passages retournés       : 1-2 prochains par ligne et par sens

get_temps_attente <- function(code_lieu) {
  url  <- paste0("http://open.tan.fr/ewp/tempsattente.json/",
                 toupper(trimws(code_lieu)))
  resp <- tryCatch(
    GET(url, accept_json(), timeout(10)),
    error = function(e) NULL
  )
  if (is.null(resp) || status_code(resp) != 200) return(NULL)
  res <- httr::content(resp, as = "parsed", type = "application/json")
  if (length(res) == 0) return(NULL)

  rbindlist(lapply(res, function(p) {
    num <- p$ligne$numLigne %||% "?"
    # Déduction du mode depuis le numéro de ligne (plus fiable que typeLigne)
    mode_transport <- dplyr::case_when(
      num %in% c("1","2","3")  ~ "tram",
      grepl("^N", num)         ~ "navibus",
      grepl("^C", num)         ~ "chrono",
      TRUE                     ~ "bus"
    )
    data.frame(
      ligne           = num,
      terminus        = p$terminus   %||% "—",
      temps           = trimws(p$temps %||% ""),
      # tempsReel est retourné comme string "true"/"false" par l'API (pas un booléen JSON)
      temps_reel      = identical(p$tempsReel, "true") || isTRUE(p$tempsReel),
      mode_transport  = mode_transport,
      stringsAsFactors = FALSE
    )
  }), fill = TRUE) |>
    filter(nchar(temps) > 0) |>
    arrange(desc(temps_reel), temps)
}





# ------------------------------------------------------------------------------
# 4. GÉOCODAGE D'ADRESSE - api-adresse.data.gouv.fr
# ------------------------------------------------------------------------------

## Endpoint         : GET https://api-adresse.data.gouv.fr/search/
## Paramètres       : q (adresse texte libre), limit (nb résultats)
## Authentification : aucune clé requise | Format retour : GeoJSON

geocoder_adresse <- function(adresse, limit = 1) {
  resp <- tryCatch(
    GET("https://api-adresse.data.gouv.fr/search/",
        query = list(q = adresse, limit = limit),
        accept_json(), timeout(8)),
    error = function(e) NULL
  )
  if (is.null(resp) || status_code(resp) != 200) return(NULL)
  res <- httr::content(resp, as = "parsed", type = "application/json")
  if (length(res$features) == 0) return(NULL)
  feat <- res$features[[1]]
  list(
    lon   = feat$geometry$coordinates[[1]],
    lat   = feat$geometry$coordinates[[2]],
    label = feat$properties$label
  )
}





# ------------------------------------------------------------------------------
# 5. UTILITAIRES
# ------------------------------------------------------------------------------

    #----- 5.1. Calculer la distance approx. en km entre deux points GPS (Haversine simplifié) -----

dist_km <- function(lat1, lon1, lat2, lon2) {
  dlat <- (lat2 - lat1) * pi / 180
  dlon <- (lon2 - lon1) * pi / 180
  a    <- sin(dlat/2)^2 + cos(lat1*pi/180)*cos(lat2*pi/180)*sin(dlon/2)^2
  6371 * 2 * atan2(sqrt(a), sqrt(1 - a))
}



    #----- 5.2. Attribuer un icône véhicule selon le mode de transport -----

icone_mode <- function(mode) {
  dplyr::case_when(
    mode == "tram"    ~ "🚋 Tram",
    mode == "navibus" ~ "🚢 Navibus",
    mode == "chrono"  ~ "🚌 Chronobus",
    TRUE              ~ "🚌 Bus"
  )
}
