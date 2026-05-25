# ==============================================================================
# server.R — Naolib Live | Prochains passages TAN en temps réel
# ==============================================================================
library(shiny)

shinyServer(function(input, output, session) {

  # Timer : rafraîchissement de l'heure toutes les 60 secondes
  
  timer_heure <- reactiveTimer(60000)
  
  
  # ----------------------------------------------------------------------------
  # Initialisation des selectInput (labels "Nom - ID")
  # ----------------------------------------------------------------------------
  
  observe({
    updateSelectInput(session, "centre_arret",
                      choices  = arrets_choices,
                      selected = "COMM")
    updateSelectInput(session, "arret_tableau",
                      choices  = arrets_choices,
                      selected = "COMM")
  })

  # Flag anti-boucle pour la synchronisation entre les deux selectInput
  syncing <- reactiveVal(FALSE)

  
  
  # ----------------------------------------------------------------------------
  # 1. Point de référence réactif
  # ----------------------------------------------------------------------------
  
  ## Source : arrêt sélectionné (mode "arret") ou adresse géocodée (mode "adresse")
  
  point_ref <- reactiveValues(
    lat   = 47.2144,
    lon   = -1.5625,
    label = "Commerce, Nantes",
    mode  = "arret"
  )

  # ----- 1.1. Mise à jour depuis le selectInput carte (page 1) -----
  
  ## -> synchronise aussi le selectInput tableau (page 3)
  
  observeEvent(input$centre_arret, {
    if (syncing()) return()
    code <- input$centre_arret
    row  <- base_arrets[stop_id == code]
    if (nrow(row) == 0) return()
    point_ref$lat   <- row$stop_lat[1]
    point_ref$lon   <- row$stop_lon[1]
    point_ref$label <- paste0(row$stop_name[1], " (", code, ")")
    point_ref$mode  <- "arret"
    # Synchroniser le selectInput de la page 3
    syncing(TRUE)
    updateSelectInput(session, "arret_tableau", selected = code)
    syncing(FALSE)
  })

  
  
  # ----- 1.2. Mise à jour depuis le selectInput tableau (page 3) -----
  
  ## -> synchronise aussi le selectInput carte (page 1) et le point de référence
  
  observeEvent(input$arret_tableau, {
    if (syncing()) return()
    code <- input$arret_tableau
    row  <- base_arrets[stop_id == code]
    if (nrow(row) == 0) return()
    point_ref$lat   <- row$stop_lat[1]
    point_ref$lon   <- row$stop_lon[1]
    point_ref$label <- paste0(row$stop_name[1], " (", code, ")")
    point_ref$mode  <- "arret"
    # Synchroniser le selectInput de la page 1
    syncing(TRUE)
    updateSelectInput(session, "centre_arret", selected = code)
    syncing(FALSE)
  })

  
  
  # ----- 1.3. Mise à jour depuis la recherche d'adresse -----
  
  observeEvent(input$btn_geocoder, {
    adresse <- trimws(input$adresse_saisie)
    if (nchar(adresse) < 3) {
      showNotification("Veuillez saisir une adresse.", type = "warning")
      return()
    }
    geo <- geocoder_adresse(adresse)
    if (is.null(geo)) {
      showNotification("Adresse introuvable. Essayez d'être plus précis.",
                       type = "warning")
      return()
    }
    point_ref$lat   <- geo$lat
    point_ref$lon   <- geo$lon
    point_ref$label <- geo$label
    point_ref$mode  <- "adresse"
    showNotification(paste0("✓ ", geo$label), type = "message", duration = 3)
    leafletProxy("carte_arrets") |>
      setView(lng = geo$lon, lat = geo$lat, zoom = 15)
  })

  
  
  # ----------------------------------------------------------------------------
  # 3. Arrêts dans le rayon, filtrés par type (pickerInput)
  # ----------------------------------------------------------------------------
  
  arrets_rayon <- reactive({
    lat_ref <- point_ref$lat
    lon_ref <- point_ref$lon
    r       <- input$rayon_km
    types   <- input$filtre_type

    ## Si aucun type sélectionné (Deselect All) -> aucun arrêt affiché
    if (is.null(types) || length(types) == 0) {
      return(base_arrets[0, ] |> mutate(dist = numeric(0)))
    }

    base_arrets |>
      filter(dom_type %in% types) |>
      mutate(dist = mapply(dist_km, stop_lat, stop_lon, lat_ref, lon_ref)) |>
      filter(dist <= r) |>
      arrange(dist)
  })

  
  
  # ----------------------------------------------------------------------------
  # 4. KPI - Bandeau résumé
  # ----------------------------------------------------------------------------
  
  output$kpi_carte <- renderUI({
    timer_heure()
    df <- arrets_rayon()
    div(class = "kpi-row",
      div(class = "kpi-card",
        div(class = "kpi-val", nrow(base_arrets)),
        div(class = "kpi-lbl", "Arrêts réseau")
      ),
      div(class = "kpi-card",
        div(class = "kpi-val", nrow(df)),
        div(class = "kpi-lbl", paste0("Dans ", input$rayon_km, " km"))
      ),
      div(class = "kpi-card",
        div(class = "kpi-val", nrow(base_routes)),
        div(class = "kpi-lbl", "Lignes TAN")
      ),
      div(class = "kpi-card",
        div(class = "kpi-val",
            style = "font-size:18px; padding-top:3px;",
            format(Sys.time(), "%H:%M")),
        div(class = "kpi-lbl", "Heure actuelle")
      )
    )
  })

  
  
  # ----------------------------------------------------------------------------
  # 5. COMMENTAIRE RÉACTIF 1 - Carte
  # ----------------------------------------------------------------------------
  
  ## En mode "arret" : affiche l'arrêt voisin le plus proche (pas lui-même)
  ## En mode "adresse" : affiche l'arrêt le plus proche de l'adresse
  
  output$com_carte <- renderUI({
    df    <- arrets_rayon()
    nb    <- nrow(df)
    types <- input$filtre_type
    label_types <- c(tram="Tram", chrono="Chronobus", bus="Bus", navibus="Navibus")
    types_str   <- paste(label_types[types], collapse=", ")

    if (nb == 0) {
      return(div(class = "com-box com-warn", HTML(paste0(
        "Aucun arrêt <strong>", types_str, "</strong> dans un rayon de ",
        "<strong>", input$rayon_km, " km</strong>.<br>",
        "Essayez d'élargir le rayon ou de changer les filtres."
      ))))
    }

    if (point_ref$mode == "adresse") {
      plus_proche <- df$stop_name[1]
      dist_pp     <- round(df$dist[1] * 1000)
      msg <- paste0(
        "<strong>", nb, " arrêt(s)</strong> (",
        "<em>", types_str, "</em>) dans <strong>", input$rayon_km,
        " km</strong> autour de <strong>", point_ref$label, "</strong>.<br>",
        "Arrêt le plus proche : <strong>", plus_proche,
        "</strong> (", dist_pp, " m)."
      )
    } else {
      # Mode arrêt : le 1er = l'arrêt lui-même (dist ~ 0), on affiche le 2e
      voisin   <- if (nrow(df) >= 2) df$stop_name[2] else "-"
      dist_voi <- if (nrow(df) >= 2) round(df$dist[2] * 1000) else 0
      msg <- paste0(
        "<strong>", nb, " arrêt(s)</strong> (",
        "<em>", types_str, "</em>) dans <strong>", input$rayon_km,
        " km</strong> autour de <strong>", point_ref$label, "</strong>.<br>",
        "Arrêt voisin le plus proche : <strong>", voisin,
        "</strong> (", dist_voi, " m)."
      )
    }
    div(class = "com-box com-info", HTML(msg))
  })

  
  
  # ----------------------------------------------------------------------------
  # 6. CARTE RÉACTIVE - Leaflet
  # ----------------------------------------------------------------------------
  
  output$carte_arrets <- renderLeaflet({
    df       <- arrets_rayon()
    lat_ref  <- point_ref$lat
    lon_ref  <- point_ref$lon
    code_sel <- input$centre_arret

    # Appel API temps réel pour l'arrêt de référence (mode arrêt uniquement)
    pass_sel <- if (point_ref$mode == "arret" && !is.null(code_sel)) {
      tryCatch(get_temps_attente(code_sel), error = function(e) NULL)
    } else NULL

    # Construction du tableau HTML des passages temps réel
    popup_tr <- function(p_df) {
      if (is.null(p_df) || nrow(p_df) == 0)
        return("<em style='color:#95a5a6'>Aucun passage disponible.</em>")
      lignes <- p_df |>
        filter(nchar(temps) > 0) |>
        mutate(temps_sort = ifelse(
          temps == "proche", 0L,
          ifelse(grepl("^[0-9]+", temps),
                 as.integer(regmatches(temps, regexpr("^[0-9]+", temps))),
                 999L)
        )) |>
        arrange(temps_sort) |>
        head(6)
      rows_html <- paste(sapply(seq_len(nrow(lignes)), function(j) {
        col_bg <- "#1a3a5c"
        tr_icon  <- if (lignes$temps_reel[j]) "✓" else "~"
        tr_class <- if (lignes$temps_reel[j]) "popup-tr-badge" else "popup-est-badge"
        sprintf(
          "<tr><td><span class='badge-ligne' style='background:%s'>%s</span></td>
           <td>%s</td><td><strong>%s</strong></td>
           <td class='%s'>%s</td></tr>",
          col_bg, lignes$ligne[j],
          lignes$terminus[j], lignes$temps[j], tr_class, tr_icon
        )
      }), collapse = "")
      paste0(
        "<table class='popup-table'><thead><tr>",
        "<th>Ligne</th><th>Vers</th><th>Dans</th><th>TR</th>",
        "</tr></thead><tbody>", rows_html, "</tbody></table>"
      )
    }

    carte <- leaflet(options = leafletOptions(zoomControl = TRUE)) |>
      addProviderTiles(providers$CartoDB.Positron) |>
      setView(lng = lon_ref, lat = lat_ref, zoom = 14)

    ## Marqueur point de référence
    icone_ref <- if (point_ref$mode == "adresse") "📍" else "🎯"
    carte <- carte |>
      addMarkers(
        lng   = lon_ref, lat = lat_ref,
        popup = paste0("<strong>", icone_ref, " ", point_ref$label, "</strong>"),
        label = point_ref$label
      )

    if (nrow(df) > 0) {

      ## Palette de couleur par DISTANCE (dégradé bleu -> vert -> orange)
      pal <- colorNumeric(
        palette = c("#005A96", "#27ae60", "#e67e22"),
        domain  = c(0, max(df$dist, 0.001))
      )

      ## Séparer arrêt sélectionné vs autres
      if (point_ref$mode == "arret") {
        df_sel <- df |> filter(stop_id == code_sel)
        df_aut <- df |> filter(stop_id != code_sel)
      } else {
        df_sel <- df[0, ]
        df_aut <- df
      }

      ## Arrêt sélectionné : orange vif, plus grand
      if (nrow(df_sel) > 0) {
        icone_sel <- dplyr::case_when(
          df_sel$dom_type[1] == "tram"    ~ "🚋 Tram",
          df_sel$dom_type[1] == "navibus" ~ "⛴ Navibus",
          df_sel$dom_type[1] == "chrono"  ~ "🚌 Chronobus",
          TRUE                            ~ "🚌 Bus"
        )
        popup_sel <- paste0(
          "<div class='popup-header'>", df_sel$stop_name[1], "</div>",
          "<div class='popup-code'>", code_sel, " · ",
          round(df_sel$dist[1] * 1000), " m · ", icone_sel, "</div>",
          "<hr style='margin:5px 0'>", popup_tr(pass_sel)
        )
        carte <- carte |>
          addCircleMarkers(
            lng         = df_sel$stop_lon[1], lat = df_sel$stop_lat[1],
            radius      = 13,
            color       = "#e67e22", fillColor = "#e67e22",
            fillOpacity = 1, weight = 2.5, stroke = TRUE,
            popup       = popup_sel,
            label       = htmltools::HTML(
              paste0("<b>", df_sel$stop_name[1], "</b> (référence)")
            )
          )
      }

      ## Autres arrêts : couleur = distance via palette (pas de vecteur nommé)
      if (nrow(df_aut) > 0) {
        ## Icône dans le popup : case_when vectoriel sur dom_type
        icones_popup <- dplyr::case_when(
          df_aut$dom_type == "tram"    ~ "🚋 Tram",
          df_aut$dom_type == "navibus" ~ "⛴ Navibus",
          df_aut$dom_type == "chrono"  ~ "🚌 Chronobus",
          TRUE                         ~ "🚌 Bus"
        )
        ## Couleurs via pal() -> vecteur simple, sans noms -> pas de bug
        cols <- pal(df_aut$dist)

        carte <- carte |>
          addCircleMarkers(
            data        = df_aut,
            lng         = ~stop_lon, lat = ~stop_lat,
            radius      = 7,
            color       = cols, fillColor = cols,
            fillOpacity = 0.8, weight = 1.5, stroke = TRUE,
            popup       = ~paste0(
              "<div class='popup-header'>", stop_name, "</div>",
              "<div class='popup-code'>", stop_id, " · ",
              round(dist * 1000), " m · ", icones_popup, "</div>",
              "<hr style='margin:5px 0'>",
              "<em style='font-size:11px;color:#7f8c8d'>Lignes : ", lignes, "</em>"
            )
          
          )
      }

      carte <- carte |>
        addLegend(
          position  = "bottomright",
          pal       = pal,
          values    = df$dist,
          title     = "Distance (km)",
          opacity   = 0.85,
          labFormat = labelFormat(suffix = " km", digits = 1)
        )
    }
    carte
  })

  
  
  # ----------------------------------------------------------------------------
  # 7. GRAPHIQUE 1 - Fréquence horaire par type de jour
  # ----------------------------------------------------------------------------
  
  ## Réactif sur checkboxGroupInput : affiche Semaine / Samedi / Dimanche
  ## Colonnes CSV : Heure, Semaine, Samedi, Dimanche
  ## Données : intervalle moyen d'attente (min) depuis stop_times.txt GTFS avr.-juil. 2026

  ## Compteur réactif pour forcer le re-rendu avec animation à chaque changement
  freq_render_trigger <- reactiveVal(0)
  observeEvent(input$types_jour_sel, {
    freq_render_trigger(freq_render_trigger() + 1)
  }, ignoreNULL = FALSE)

  output$graph_freq_horaire_ui <- renderUI({
    types_sel <- input$types_jour_sel
    ## Rien sélectionné -> on n'affiche rien du tout
    if (is.null(types_sel) || length(types_sel) == 0) return(NULL)
    amChartsOutput("graph_freq_horaire", height = "420px")
  })

  output$graph_freq_horaire <- renderAmCharts({
    freq_render_trigger()  # dépendance explicite -> re-rendu + animation à chaque changement
    types_sel <- input$types_jour_sel
    if (is.null(types_sel) || length(types_sel) == 0) return(NULL)

    cols_sel <- c(Semaine = "#005A96", Samedi = "#27ae60", Dimanche = "#e67e22")

    amBarplot(
      x             = "Heure",
      y             = types_sel,
      data          = as.data.frame(base_freq_horaire),
      groups_color  = unname(cols_sel[types_sel]),
      labelRotation = 0,
      main          = "Intervalle moyen d'attente par heure - Réseau TAN Naolib",
      mainColor     = "#1a3a5c",
      mainSize      = 14,
      ylab          = "Intervalle moyen (min)",
      creditsPosition = "bottom-left"
    ) %>>%
      amOptions(
        export        = TRUE,
        startDuration = 0.8,
        startEffect   = "easeOutSine"
      )
  })
  
  
  
  #-----------------------------------------------------------------------------
  # 8. COMMENTAIRE RÉACTIF 2 - Intervalle moyen d'attente
  #-----------------------------------------------------------------------------
  
  output$com_freq_horaire <- renderUI({
    df        <- base_freq_horaire
    types_sel <- input$types_jour_sel
    if (is.null(types_sel) || length(types_sel) == 0) {
      return(div(class = "com-box com-warn",
                 HTML("Sélectionnez au moins un type de jour pour afficher le graphique.")))
    }

    ## Commentaire sur le premier type sélectionné
    type1      <- types_sel[1]
    vals       <- df[[type1]]
    vals_valid <- vals[!is.na(vals)]
    if (length(vals_valid) == 0) {
      return(div(class = "com-box com-warn", HTML("Données insuffisantes pour ce type de jour.")))
    }
    heure_min    <- df$Heure[which.min(vals)]   # intervalle le plus court = meilleure fréquence
    val_min      <- round(min(vals, na.rm = TRUE), 1)
    heure_max    <- df$Heure[which.max(vals)]   # intervalle le plus long = pire fréquence
    val_max      <- round(max(vals, na.rm = TRUE), 1)

    ## Genre grammatical : "un samedi", "un dimanche", "une semaine"
    article <- ifelse(tolower(type1) == "semaine", "une", "un")

    div(class = "com-box com-info", HTML(paste0(
      "Types affichés : <strong>", paste(types_sel, collapse = ", "), "</strong>.<br>",
      "Pour ", article, " <strong>", tolower(type1), "</strong> type, ",
      "l'attente est minimale à <strong>", heure_min, "</strong> ",
      "(<strong>", val_min, " min</strong> en moyenne, service le plus fréquent). ",
      "Elle est maximale à <strong>", heure_max, "</strong> ",
      "(<strong>", val_max, " min</strong>).",
      "<br><span style='font-size:11px;color:#7f8c8d'>",
      "Barre haute = attente longue (service rare). Barre basse = attente courte (service fréquent). ",
      "Cases vides = moins de 3 lignes actives sur le réseau à cette heure.",
      "</span>"
    )))
  })

  
  
  # ----------------------------------------------------------------------------
  # 9. GRAPHIQUE 2 - Hubs de correspondance
  #-----------------------------------------------------------------------------
  
  ## Réactif sur sliderInput top_n_hubs
  ## Barre horizontale (horiz=TRUE) pour mieux lire les noms d'arrêts

  output$graph_hubs <- renderAmCharts({
    n  <- input$top_n_hubs
    df <- base_top_correspondances |>
      head(n) |>
      arrange(Nb_lignes)

    amBarplot(
      x             = "Arret",
      y             = "Nb_lignes",
      data          = as.data.frame(df),
      groups_color  = c("#005A96"),
      horiz         = TRUE,
      main          = paste0("Top ", n, " hubs - Nombre de lignes par arrêt"),
      mainColor     = "#1a3a5c",
      mainSize      = 14,
      ylab          = "Nombre de lignes",
      creditsPosition = "bottom-left"
    ) %>>%
      amOptions(
        export        = TRUE,
        startDuration = 0.8,
        startEffect   = "easeOutSine"
      )
  })

  
  
  #-----------------------------------------------------------------------------
  # 10. COMMENTAIRE RÉACTIF 3 - Hubs
  #-----------------------------------------------------------------------------
  
  output$com_hubs <- renderUI({
    n    <- input$top_n_hubs
    df   <- base_top_correspondances |> head(n)
    top1 <- df$Arret[which.max(df$Nb_lignes)]
    nb1  <- max(df$Nb_lignes)
    moy  <- round(mean(df$Nb_lignes), 1)
    div(class = "com-box com-info", HTML(paste0(
      "Dans ce top <strong>", n, "</strong>, ",
      "<strong>", top1, "</strong> est le hub le plus connecté ",
      "avec <strong>", nb1, " lignes</strong> distinctes.<br>",
      "En moyenne, ces arrêts sont desservis par <strong>", moy,
      " lignes</strong> chacun.<br>",
      "Ces nœuds structurent les itinéraires de correspondance sur tout le réseau."
    )))
  })

  
  
  # ----------------------------------------------------------------------------
  # 11. TABLEAU DT - Prochains passages (Onglet 3)
  # ----------------------------------------------------------------------------
  
  output$titre_tableau <- renderUI({
    code <- input$arret_tableau
    nom  <- base_arrets$stop_name[base_arrets$stop_id == code]
    nom  <- if (length(nom) == 0) code else nom[1]
    tags$h4(style = "color:#1a3a5c; margin:0 0 12px;",
            paste0("Prochains passages - ", nom, " (", code, ")"))
  })

  passages_tab <- eventReactive(
    c(input$btn_actualiser, input$arret_tableau),
    {
      code <- input$arret_tableau
      tryCatch(get_temps_attente(code), error = function(e) NULL)
    },
    ignoreNULL = FALSE
  )

  output$tableau_passages <- DT::renderDataTable({
    df <- passages_tab()

    if (is.null(df) || nrow(df) == 0) {
      vide <- data.frame(Info = "Aucun passage disponible actuellement.",
                         stringsAsFactors = FALSE)
      return(DT::datatable(vide, options = list(dom = "t"), rownames = FALSE))
    }

    df_tab <- df |>
      mutate(
        Type = icone_mode(mode_transport),
        Precision = ifelse(temps_reel, "✓ Temps réel", "~ Estimé"),
        # Clé de tri numérique : "proche" = 0, "2mn" = 2, "10mn" = 10, etc.
        temps_sort = ifelse(
          temps == "proche", 0L,
          ifelse(
            grepl("^[0-9]+", temps),
            as.integer(regmatches(temps, regexpr("^[0-9]+", temps))),
            999L
          )
        )
      ) |>
      arrange(temps_sort) |>
      select(
        Ligne         = ligne,
        Type          = Type,
        Vers          = terminus,
        `Départ dans` = temps,
        Précision     = Precision
      )

    DT::datatable(
      data       = df_tab,
      extensions = "Buttons",
      rownames   = FALSE,
      options    = list(
        pageLength = 15,
        dom        = "Bfrtip",
        buttons    = list(
          "copy",
          list(extend = "csv",   text = "📥 CSV"),
          list(extend = "excel", text = "📊 Excel")
        ),
        language = list(
          search   = "Filtrer :",
          info     = "_START_–_END_ sur _TOTAL_ passages",
          paginate = list(previous = "‹", `next` = "›")
        ),
        columnDefs = list(
          list(className = "dt-center", targets = c(0, 1, 3, 4))
        )
      )
    ) |>
      formatStyle(
        "Ligne",
        color = "white", backgroundColor = "#1a3a5c",
        fontWeight = "bold", textAlign = "center"
      ) |>
      formatStyle("Départ dans", fontWeight = "bold", color = "#005A96") |>
      formatStyle(
        "Précision",
        backgroundColor = styleEqual(
          c("✓ Temps réel", "~ Estimé"),
          c("#eafaf1",       "#fef9ec")
        ),
        color = styleEqual(
          c("✓ Temps réel", "~ Estimé"),
          c("#1a5e35",       "#7d4c00")
        ),
        fontWeight = "bold"
      )
  })

})
