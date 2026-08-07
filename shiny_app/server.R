function(input, output, session) {

  # Server-side selectize: with ~1,700 sites, populating choices this way (vs.
  # baking them into the initial HTML) keeps the page's initial payload small.
  updateSelectizeInput(
    session, "site_search",
    choices = c("Choose a site..." = "", sort(unique(site_dat$masterid))),
    server = TRUE
  )

  # ---- Full dataset download --------------------------------------------------
  output$download_data <- downloadHandler(
    filename = function() paste0("smc_causal_assessment_data_", Sys.Date(), ".csv"),
    content = function(file) write_csv(site_dat, file)
  )

  # ---- Reactive data --------------------------------------------------------
  filtered_dat <- reactive({
    site_dat %>%
      filter(
        regional_board %in% input$regional_board_f,
        smc_lu %in% input$smc_lu_f,
        chan_class %in% input$chan_class_f,
        csci_pf %in% input$csci_f
      )
  })

  latest_dat <- reactive({
    filtered_dat() %>%
      group_by(masterid) %>%
      slice_max(sampledate, with_ties = FALSE) %>%
      ungroup()
  })

  multi_ids <- reactive({
    filtered_dat() %>%
      count(masterid) %>%
      filter(n > 1) %>%
      pull(masterid)
  })

  pal <- reactive({
    make_palette(input$layer_col, filtered_dat()[[input$layer_col]])
  })

  # ---- Base map (static: tiles, boundary overlays, layer control) ----------
  output$map <- renderLeaflet({
    leaflet(options = leafletOptions(preferCanvas = TRUE)) %>%
      addProviderTiles(providers$Esri.WorldTopoMap, group = "Topo") %>%
      addProviderTiles(providers$Esri.WorldImagery, group = "Satellite") %>%
      addPolygons(
        data = regional_boards, group = "Regional Boards",
        color = brand$blue, weight = 1.5, opacity = 0.8, fillOpacity = 0.03,
        label = ~rb_name
      ) %>%
      addPolygons(
        data = smc_sheds, group = "SMC Sheds",
        color = "#000000", weight = 1.2, opacity = 0.7, fillOpacity = 0.03,
        label = ~SMC_Name
      ) %>%
      addLayersControl(
        baseGroups = c("Topo", "Satellite"),
        overlayGroups = c("Regional Boards", "SMC Sheds"),
        options = layersControlOptions(collapsed = TRUE)
      ) %>%
      hideGroup("Regional Boards") %>%
      fitBounds(data_bounds$minLng, data_bounds$minLat, data_bounds$maxLng, data_bounds$maxLat) %>%
      addEasyButton(easyButton(
        icon = paste0(
          '<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 24 24" ',
          'width="22" height="22" fill="#333" style="display:block;margin:2px auto;">',
          '<path d="M12 3.2 2.5 11H5v9h5.5v-6h3v6H19v-9h2.5z"/></svg>'
        ),
        title = "Reset to default view", position = "topleft",
        onClick = JS("function(btn, map) { Shiny.setInputValue('reset_view', Math.random()); }")
      ))
  })

  observeEvent(input$reset_view, {
    leafletProxy("map") %>%
      fitBounds(data_bounds$minLng, data_bounds$minLat, data_bounds$maxLng, data_bounds$maxLat)
  })

  # ---- Marker layer: rebuilt whenever the layer/filters change ------------
  # One resting marker per site (its most recent remaining record). Multi-date
  # sites "explode" into their other dates on click — implemented ourselves
  # (see below) rather than via Leaflet.markercluster, which turned out to
  # silently drop same-site markers under the hood.
  observe({
    ld <- latest_dat()
    mids <- multi_ids()
    layer <- input$layer_col
    palette <- pal()

    exploded_site(NULL)

    proxy <- leafletProxy("map") %>%
      clearMarkers() %>%
      clearGroup("explode")

    if (nrow(ld) > 0) {
      proxy %>% addCircleMarkers(
        lng = ld$longitude, lat = ld$latitude,
        layerId = paste(ld$masterid, ld$sampledate, sep = "||"),
        radius = ifelse(ld$masterid %in% mids, 7, 5),
        stroke = TRUE, color = "#ffffff", weight = 1,
        fillColor = palette(ld[[layer]]), fillOpacity = 0.9,
        label = paste0(ld$masterid, " — ", format(ld$sampledate))
      )
    }
  })

  # ---- Explode: fan a multi-date site's other records out around it --------
  exploded_site <- reactiveVal(NULL)

  explode_site <- function(mid) {
    site_rows <- filtered_dat() %>% filter(masterid == mid) %>% arrange(desc(sampledate))
    others <- site_rows[-1, ]
    n <- nrow(others)
    if (n == 0) return(invisible())

    lng0 <- site_rows$longitude[1]
    lat0 <- site_rows$latitude[1]
    zoom <- if (is.null(input$map_zoom)) 12 else input$map_zoom
    meters_per_px <- 156543.03392 * cos(lat0 * pi / 180) / 2^zoom
    px_radius <- 42
    m_radius <- px_radius * meters_per_px
    deg_lat_r <- m_radius / 111320
    deg_lng_r <- m_radius / (111320 * cos(lat0 * pi / 180))

    angle <- 2 * pi * (seq_len(n) - 1) / n
    sat_lng <- lng0 + deg_lng_r * cos(angle)
    sat_lat <- lat0 + deg_lat_r * sin(angle)

    palette <- pal()
    layer <- input$layer_col

    leg_lng <- as.vector(rbind(rep(lng0, n), sat_lng, NA))
    leg_lat <- as.vector(rbind(rep(lat0, n), sat_lat, NA))

    proxy <- leafletProxy("map") %>%
      clearGroup("explode") %>%
      # Halo ring around the resting marker so it's obvious which site exploded
      addCircleMarkers(
        lng = lng0, lat = lat0, radius = 15,
        stroke = TRUE, color = brand$cinnamon, weight = 3, fill = FALSE,
        group = "explode"
      ) %>%
      addPolylines(
        lng = leg_lng, lat = leg_lat,
        color = brand$cinnamon, weight = 2, opacity = 0.9, group = "explode"
      )

    proxy %>% addCircleMarkers(
      lng = sat_lng, lat = sat_lat,
      layerId = paste(others$masterid, others$sampledate, sep = "||"),
      radius = 5, stroke = TRUE, color = brand$cinnamon, weight = 2,
      fillColor = palette(others[[layer]]), fillOpacity = 0.9,
      label = paste0(others$masterid, " — ", format(others$sampledate)),
      group = "explode"
    )
    exploded_site(mid)
  }

  collapse_explode <- function() {
    leafletProxy("map") %>% clearGroup("explode")
    exploded_site(NULL)
  }

  # ---- Custom legend (floating panel to the right of Site Explorer) --------
  output$legend_ui <- renderUI({
    layer <- input$layer_col
    label <- names(layer_choices)[layer_choices == layer]

    if (layer %in% continuous_layers) {
      rng <- range(filtered_dat()[[layer]], na.rm = TRUE)
      grad <- sprintf(
        "linear-gradient(to right, %s, %s, %s, %s)",
        brand$blue, brand$teal, brand$zest, brand$cinnamon
      )
      tagList(
        div(class = "section-title", label),
        div(style = paste0("height:14px;border-radius:3px;background:", grad, ";")),
        div(
          style = "display:flex;justify-content:space-between;font-size:1.2rem;margin-top:3px;color:#445;",
          span(sprintf("%.2f", rng[1])), span(sprintf("%.2f", rng[2]))
        )
      )
    } else {
      tagList(
        div(class = "section-title", label),
        lapply(stressor_levels, function(lv) {
          div(
            style = "display:flex;align-items:center;gap:6px;margin:3px 0;",
            div(style = paste0(
              "width:12px;height:12px;border-radius:50%;flex:none;background:",
              stressor_colors[[lv]], ";"
            )),
            span(style = "font-size:1.3rem;", lv)
          )
        })
      )
    }
  })

  # ---- Site selection & history table ---------------------------------------
  selected_site <- reactiveVal(NULL)

  # Only let the Site Explorer panel scroll once a site is selected (table
  # visible, map area shrunk) — never when nothing is selected.
  observe({
    session$sendCustomMessage("toggle-site-selected", !is.null(selected_site()))
  })

  observeEvent(input$map_marker_click, {
    # layerId is "masterid||sampledate" — split it back apart.
    id <- input$map_marker_click$id
    parts <- strsplit(id, "\\|\\|")[[1]]
    mid <- parts[1]
    clicked_date <- parts[2]
    selected_site(mid)

    if (!is.null(exploded_site()) && !identical(exploded_site(), mid)) {
      collapse_explode()
    }

    site_rows <- filtered_dat() %>% filter(masterid == mid)
    is_multi <- nrow(site_rows) > 1
    latest_date <- as.character(max(site_rows$sampledate))

    if (is_multi && clicked_date == latest_date) {
      if (identical(exploded_site(), mid)) {
        collapse_explode()
      } else {
        explode_site(mid)
      }
    }
  })

  # Jump the map to a searched site and select it
  observeEvent(input$site_search, {
    req(input$site_search)
    row <- site_dat %>% filter(masterid == input$site_search) %>% slice(1)
    leafletProxy("map") %>% setView(lng = row$longitude, lat = row$latitude, zoom = 17)
    selected_site(input$site_search)
  })

  # Clear the current selection and collapse any exploded site, so the user
  # can keep browsing the map without a site pinned in the table below
  observeEvent(input$clear_selection, {
    selected_site(NULL)
    collapse_explode()
    updateSelectizeInput(session, "site_search", selected = "")
  })

  site_history <- reactive({
    req(selected_site())
    site_dat %>%
      filter(masterid == selected_site()) %>%
      mutate(
        across(c(scape_q10, scape_q50, scape_q90), ~ round(., 2)),
        chan_class = chan_class_display[chan_class]
      ) %>%
      select(masterid, chan_class, sampledate, scape_q10, scape_q50, scape_q90, all_of(names(stressor_label))) %>%
      pivot_longer(cols = all_of(names(stressor_label)), names_to = "stressor_col", values_to = "Result") %>%
      mutate(Stressor = stressor_label[stressor_col]) %>%
      select(-stressor_col) %>%
      pivot_wider(names_from = Stressor, values_from = Result) %>%
      arrange(sampledate) %>%
      rename(
        `Master ID` = masterid, `Channel Class` = chan_class, `Sample Date` = sampledate,
        `SCAPE Q10` = scape_q10, `SCAPE Q50` = scape_q50, `SCAPE Q90` = scape_q90
      ) %>%
      select(
        `Master ID`, `Channel Class`, `Sample Date`,
        `SCAPE Q10`, `SCAPE Q50`, `SCAPE Q90`,
        all_of(unname(stressor_label))
      )
  })

  output$table_header <- renderUI({
    if (is.null(selected_site())) {
      return(div(class = "section-title", style = "text-align:center;", "Site sample history"))
    }
    n <- sum(site_dat$masterid == selected_site())
    div(
      class = "table-header-row",
      span(
        class = "section-title table-header-text",
        sprintf("Sample history — %s (%d date%s)", selected_site(), n, if (n == 1) "" else "s")
      ),
      actionButton(
        "clear_selection",
        tagList(span(class = "clear-x", "✕"), "Clear selection"),
        class = "clear-selection-btn"
      )
    )
  })

  output$site_table_ui <- renderUI({
    if (is.null(selected_site())) {
      div(class = "table-placeholder", "Click a site on the map to see its sample history.")
    } else {
      DTOutput("site_table")
    }
  })

  output$site_table <- renderDT({
    datatable(
      site_history(), rownames = FALSE,
      options = list(
        dom = "t", paging = FALSE, scrollX = TRUE,
        scrollY = "20vh", scrollCollapse = TRUE
      )
    )
  })

  # ---- Optional distribution chart ------------------------------------------
  output$dist_plot <- renderPlot({
    dat <- latest_dat()
    layer <- input$layer_col
    label <- names(layer_choices)[layer_choices == layer]

    if (layer %in% continuous_layers) {
      ggplot(dat, aes(x = .data[[layer]])) +
        geom_histogram(bins = 20, fill = brand$teal, color = "white", linewidth = 0.2) +
        scale_x_continuous(expand = expansion(mult = c(0.02, 0.05))) +
        labs(x = label, y = NULL) +
        theme_minimal(base_size = 13) +
        theme(
          axis.text.y = element_blank(),
          panel.grid.minor = element_blank(),
          plot.margin = margin(t = 5, r = 12, b = 5, l = 5)
        )
    } else {
      cat_dat <- dat %>%
        filter(!is.na(.data[[layer]])) %>%
        count(cat = factor(.data[[layer]], levels = stressor_levels))

      ggplot(cat_dat, aes(x = cat, y = n, fill = cat)) +
        geom_col() +
        scale_fill_manual(values = stressor_colors, guide = "none") +
        scale_x_discrete(labels = function(x) chart_axis_labels[x]) +
        labs(x = NULL, y = NULL, title = label) +
        theme_minimal(base_size = 13) +
        theme(
          plot.title = element_text(size = 13),
          axis.text.x = element_text(angle = 45, hjust = 1),
          panel.grid.minor = element_blank()
        )
    }
  }, bg = "transparent")
}
