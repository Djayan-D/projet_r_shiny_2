# ==============================================================================
# ui.R — Naolib Live | Prochains passages TAN en temps réel
# ==============================================================================

library(shiny)

shinyUI(fluidPage(
  theme = shinythemes::shinytheme("flatly"),
  useShinyjs(),

  tags$head(
    includeCSS("www/styles.css"),
    tags$title("Naolib Live - TAN Nantes")
  ),

  
  # ----- 0. En-tête -----
  
  div(class = "app-header",
    tags$span(style = "font-size:26px; line-height:1;", "🚌"),
    div(
      tags$h1("Naolib Live — Transports en commun de Nantes"),
      div(class = "subtitle",
          "1 134 arrêts · Temps réel · Réseau TAN Naolib")
    )
  ),

  navbarPage(title = "", id = "nav",

    # --------------------------------------------------------------------------
    # ONGLET 1 - Carte
    # --------------------------------------------------------------------------
    tabPanel("🗺️️ Carte des arrêts",
      fluidRow(

        # ----- 1.1. Panneau filtres -----
        
        column(3,
          div(class = "side-panel",

            tags$h4("Recherche"),

            # WIDGET 1 - textInput : recherche par adresse libre
            textInput(
              inputId     = "adresse_saisie",
              label       = "Adresse (rue, lieu, ville...)",
              value       = "",
              placeholder = "Ex : 1 place du Commerce, Nantes"
            ),
            actionButton("btn_geocoder", "🔍 Rechercher cette adresse",
                         class = "btn-primary btn-block",
                         style = "margin-bottom:10px;"),

            tags$p("— ou sélectionnez un arrêt —",
                   style = "text-align:center;color:#95a5a6;font-size:12px;margin:4px 0;"),

            
            # WIDGET 2 - selectInput : centrer sur un arrêt ("Nom - ID")
            selectInput(
              inputId  = "centre_arret",
              label    = "Arrêt de référence",
              choices  = NULL,
              selected = NULL
            ),

            hr(style = "margin:10px 0;"),
            tags$h4("Filtres"),

            
            # WIDGET 3 - pickerInput : filtre par type de transport
            pickerInput(
              inputId  = "filtre_type",
              label    = "Type de transport",
              choices  = list(
                "Tram (lignes 1, 2, 3)"  = "tram",
                "Chronobus (C1…C20)"     = "chrono",
                "Bus standard"           = "bus",
                "Navibus (N1…N3, NGG)"   = "navibus"
              ),
              selected = c("tram","chrono","bus","navibus"),
              multiple = TRUE,
              options  = list(
                `actions-box`          = TRUE,
                `selected-text-format` = "count > 2",
                `count-selected-text`  = "{0} types affichés",
                title                  = "Choisir les types..."
              )
            ),

            
            # WIDGET 4 - sliderInput : rayon d'affichage
            sliderInput(
              inputId = "rayon_km",
              label   = "Rayon autour du point de référence (km)",
              min = 0.5, max = 10, value = 2, step = 0.5
            ),

            hr(style = "margin:10px 0;"),

            # Commentaire réactif 1
            uiOutput("com_carte")
          )
        ),

        
        
        # ----- 1.2. Carte + KPI -----
        
        column(9,
          uiOutput("kpi_carte"),
          leafletOutput("carte_arrets", height = "530px"),
          tags$p(
            icon("info-circle"),
            em("Cliquez sur l'arrêt de référence (orange) pour les passages en temps réel. 
               Pour les autres arrêts, utilisez l'onglet 📋 Prochains passages."),
            style = "font-size:11px; color:#95a5a6; margin-top:6px;"
          )
        )
      )
    ),

    
    
    # --------------------------------------------------------------------------
    # ONGLET 2 - Statistiques réseau
    # --------------------------------------------------------------------------
    
    navbarMenu("📊 Statistiques réseau",

      # ----- 2.1. Fréquence horaire des passages -----
      
      tabPanel("Fréquence horaire des passages",
        fluidRow(style = "margin-top:14px;",
          column(4,
            div(class = "side-panel",
                
              tags$h4("Filtrer"),

              ## checkboxGroupInput : plusieurs types de jour sélectionnables
              checkboxGroupInput(
                inputId  = "types_jour_sel",
                label    = "Types de jour à afficher",
                choices  = c("Semaine", "Samedi", "Dimanche"),
                selected = c("Semaine")
              ),

              hr(style = "margin:10px 0;"),
              tags$h4("Lecture du graphique"),
              tags$p(
                "Ce graphique représente l'intervalle moyen d'attente entre deux  
                passages consécutifs sur une même ligne, par heure et par type de 
                jour calculé depuis les horaires GTFS officiels (avril-juillet
                2026). Une barre haute indique une attente longue (service rare),
                une barre basse une attente courte (service fréquent). Les cases
                vides correspondent aux heures où moins de 3 lignes circulent 
                simultanément (trop peu pour être représentatif). En semaine, 
                l'attente descend à environ 12 minutes aux heures de pointe 
                (7h-8h et 16h-18h). Le samedi affiche un service régulier autour
                de 16-18 minutes toute la journée, sans pic marqué. Le dimanche, 
                l'attente dépasse 30 minutes en journée, avec quasiment aucun 
                service entre 1h et 4h du matin.",
                style = "font-size:13px; color:#555; line-height:1.6;"
              ),
              hr(style = "margin:10px 0;"),
              uiOutput("com_freq_horaire")
            )
          ),
          column(8,
            uiOutput("graph_freq_horaire_ui")
          )
        )
      ),

      
      
      # ---- 2.2. : Hubs de correspondance -----
      
      tabPanel("Hubs de correspondance",
        fluidRow(style = "margin-top:14px;",
          column(4,
            div(class = "side-panel",

              tags$h4("Filtrer"),

              sliderInput(
                inputId = "top_n_hubs",
                label   = "Nombre de hubs à afficher",
                min = 5, max = 20, value = 10, step = 1
              ),

              hr(style = "margin:10px 0;"),
              tags$h4("Lecture du graphique"),
              tags$p(
                "Un hub est un arrêt où convergent de nombreuses lignes différentes.
                Plus un arrêt est bien classé, plus il offre de correspondances
                et plus il est stratégique dans le réseau TAN.
                Utilisez le curseur pour afficher plus ou moins de hubs.",
                style = "font-size:13px; color:#555; line-height:1.6;"
              ),
              hr(style = "margin:10px 0;"),
              uiOutput("com_hubs")
            )
          ),
          column(8,
            amChartsOutput("graph_hubs", height = "420px")
          )
        )
      )
    ),

    
    
    # --------------------------------------------------------------------------
    # ONGLET 3 — Tableau temps réel
    # --------------------------------------------------------------------------
    
    tabPanel("📋 Prochains passages",
      fluidRow(style = "margin-top:14px;",
        column(3,
          div(class = "side-panel",
            tags$h4("Sélectionner un arrêt"),
            selectInput(
              inputId  = "arret_tableau",
              label    = "Arrêt",
              choices  = NULL,
              selected = NULL
            ),
            actionButton("btn_actualiser", "🔄 Actualiser",
                         class = "btn-success btn-block",
                         style = "margin-top:6px;"),
            hr(style = "margin:12px 0;"),
            tags$p(icon("clock"), " Données en temps réel - ",
                   tags$a("open.tan.fr", href = "http://open.tan.fr",
                          target = "_blank"),
                   style = "font-size:11px; color:#7f8c8d;"),
            tags$p(icon("database"), " Arrêts - ",
                   tags$a("Open Data Nantes Métropole",
                          href = "https://data.nantesmetropole.fr",
                          target = "_blank"),
                   style = "font-size:11px; color:#7f8c8d;")
          )
        ),
        column(9,
          uiOutput("titre_tableau"),
          DT::dataTableOutput("tableau_passages")
        )
      )
    )
  ),

  
  
  # ----- 4. Pied de page -----
  
  div(class = "app-footer",
    tags$span("Données statiques : "),
    tags$a("GTFS TAN Naolib - Open Data Nantes Métropole (ODbL)",
           href   = "https://data.nantesmetropole.fr/explore/dataset/244400404_tan-arrets-horaires-circuits/",
           target = "_blank"),
    tags$span(" | Temps réel : "),
    tags$a("open.tan.fr", href = "http://open.tan.fr", target = "_blank"),
    tags$span(" | Géocodage : "),
    tags$a("api-adresse.data.gouv.fr",
           href = "https://adresse.data.gouv.fr", target = "_blank"),
    tags$span(" | Développé par "),
    tags$a("Djayan-D", href = "https://github.com/Djayan-D", target = "_blank")
  )
))
