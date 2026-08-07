fluidPage(
  title = "SMC Causal Assessment Site Selection",
  tags$head(
    tags$link(rel = "preconnect", href = "https://fonts.googleapis.com"),
    tags$link(rel = "preconnect", href = "https://fonts.gstatic.com", crossorigin = NA),
    tags$link(
      rel = "stylesheet",
      href = "https://fonts.googleapis.com/css2?family=Andika&family=Montagu+Slab:opsz,wght@16..144,400;16..144,600;16..144,700&display=swap"
    ),
    tags$link(rel = "stylesheet", type = "text/css", href = "styles.css"),
    tags$link(rel = "icon", href = "sccwrp-logo.png"),
    tags$script(HTML(
      "Shiny.addCustomMessageHandler('toggle-site-selected', function(selected) {
         var el = document.getElementById('controls');
         if (selected) { el.classList.add('site-selected'); }
         else { el.classList.remove('site-selected'); }
       });"
    ))
  ),

  div(
    class = "app-header full-bleed",
    img(src = "sccwrp-logo.png", alt = "SCCWRP logo"),
    h1(class = "app-title", "SMC Causal Assessment Site Selection"),
    downloadButton("download_data", "Download full dataset", class = "download-data-btn", icon = NULL)
  ),

  div(
    class = "map-wrapper full-bleed",
    leafletOutput("map", height = "100%"),
    absolutePanel(
      id = "controls", class = "control-card",
      top = 20, bottom = 20, left = 55, width = 300, fixed = FALSE, draggable = TRUE,

      h4(class = "card-title", "Site Explorer"),

      div(
        class = "field-group",
        div(class = "section-title", "Search by Master ID"),
        selectizeInput(
          "site_search", NULL,
          choices = NULL, selected = "",
          options = list(placeholder = "Type to search...", plugins = list("clear_button"))
        )
      ),

      div(
        class = "field-group",
        div(class = "section-title", "Symbolize sites by"),
        selectInput("layer_col", NULL, choices = layer_choices, selected = "scape_q10")
      ),

      div(
        class = "field-group",
        div(class = "section-title", "Regional board"),
        checkboxGroupInput(
          "regional_board_f", NULL,
          choices = regional_board_labels, selected = unname(regional_board_labels)
        )
      ),

      div(
        class = "field-group",
        div(class = "section-title", "Land use"),
        checkboxGroupInput(
          "smc_lu_f", NULL,
          choices = smc_lu_labels, selected = unname(smc_lu_labels)
        )
      ),

      div(
        class = "field-group",
        div(class = "section-title", "Channel class"),
        checkboxGroupInput(
          "chan_class_f", NULL,
          choices = chan_class_labels, selected = unname(chan_class_labels)
        )
      ),

      div(
        class = "field-group",
        div(class = "section-title", "CSCI"),
        checkboxGroupInput(
          "csci_f", NULL,
          choices = csci_choices, selected = csci_choices
        )
      ),

      div(
        class = "field-group",
        div(class = "section-title", "Distribution of selected layer"),
        plotOutput("dist_plot", height = 190)
      )
    ),
    absolutePanel(
      id = "legend", class = "control-card",
      bottom = 20, left = 370, width = 250, fixed = FALSE,

      uiOutput("legend_ui")
    )
  ),

  div(
    class = "table-panel full-bleed",
    uiOutput("table_header"),
    uiOutput("site_table_ui")
  )
)
