library(shiny)
library(leaflet)
library(DT)
library(sf)
library(dplyr)
library(tidyr)
library(readr)
library(ggplot2)

# ---- Brand colors --------------------------------------------------------
brand <- list(
  blue      = "#003E65",  # Astronaut Blue (primary)
  teal      = "#127381",  # Surfie Green
  cinnamon  = "#D36415",  # Hot Cinnamon
  zest      = "#E68825",  # Zest
  olive     = "#34400C"   # Waiouru
)

# ---- Load site data -------------------------------------------------------
site_dat <- read_csv("data/temp_rsca_df3.csv", show_col_types = FALSE) %>%
  mutate(
    sampledate = as.Date(sampledate),
    chan_class = ifelse(is.na(chan_class), "Unknown", chan_class),
    regional_board = as.character(regional_board)
  ) %>%
  # Whitelist the 5 known stressor-result strings; anything else becomes NA
  mutate(across(
    c(starts_with("Std_"), starts_with("Mod_")),
    ~ case_when(
      . == "Passing CSCI" ~ "Passing CSCI",
      . == "Unlikely Cause" ~ "Unlikely Cause",
      . == "Likely Cause" ~ "Likely Cause",
      . == "Indeterminate Cause" ~ "Indeterminate Cause",
      . == "Cannot be Evaluated" ~ "Cannot be Evaluated",
      TRUE ~ NA_character_
    )
  ))

data_bounds <- site_dat %>%
  summarise(
    minLng = min(longitude, na.rm = TRUE), maxLng = max(longitude, na.rm = TRUE),
    minLat = min(latitude, na.rm = TRUE), maxLat = max(latitude, na.rm = TRUE)
  )

# ---- Boundary overlays -----------------------------------------------------
regional_boards <- st_read("www/regional_boards.geojson", quiet = TRUE)
smc_sheds <- st_read("www/smc_sheds.geojson", quiet = TRUE)

# ---- Filter choices ---------------------------------------------------------
regional_board_labels <- c(
  "4 – Los Angeles" = "4",
  "8 – Santa Ana"   = "8",
  "9 – San Diego"   = "9"
)
smc_lu_choices <- sort(unique(site_dat$smc_lu))
smc_lu_labels <- setNames(smc_lu_choices, ifelse(smc_lu_choices == "SMC_out", "Not Determined", smc_lu_choices))

csci_choices <- sort(unique(site_dat$csci_pf))

chan_class_display <- c(
  HB      = "Hard Bottom",
  NAT     = "Natural (unmodified)",
  SB0     = "Soft Bottom 0",
  SB1     = "Soft Bottom 1",
  SB2     = "Soft Bottom 2",
  Unknown = "Unknown"
)
chan_class_choices <- sort(unique(site_dat$chan_class))
chan_class_labels <- setNames(chan_class_choices, chan_class_display[chan_class_choices])

# ---- Layer (symbology) choices --------------------------------------------
layer_choices <- c(
  "SCAPE Q10"                 = "scape_q10",
  "SCAPE Q50"                 = "scape_q50",
  "SCAPE Q90"                 = "scape_q90",
  "Standard – Conductivity"    = "Std_conductivity",
  "Standard – Eutrophication"  = "Std_eutrophication",
  "Standard – Habitat"        = "Std_habitat",
  "Standard – Temperature"     = "Std_temperature",
  "Modified – Conductivity"    = "Mod_conductivity",
  "Modified – Eutrophication"  = "Mod_eutrophication",
  "Modified – Habitat"        = "Mod_habitat",
  "Modified – Temperature"     = "Mod_temperature"
)
continuous_layers <- c("scape_q10", "scape_q50", "scape_q90")

stressor_levels <- c("Passing CSCI", "Unlikely Cause", "Indeterminate Cause", "Likely Cause", "Cannot be Evaluated")
stressor_colors <- c(
  `Passing CSCI` = "#2E8B57",         # clear green (distinct from CBE's olive)
  `Unlikely Cause` = "#4A90D9",       # lighter, more saturated blue
  `Indeterminate Cause` = "#F2B705",  # shifted toward yellow (away from Likely's orange)
  `Likely Cause` = brand$cinnamon,    # Hot Cinnamon — deep orange "pop"/warning color
  `Cannot be Evaluated` = brand$olive # muted olive = neutral/no data
)

# Shortened labels for the distribution chart's category axis (legend/table keep full wording)
chart_axis_labels <- c(
  `Passing CSCI` = "Passing",
  `Unlikely Cause` = "Unlikely",
  `Indeterminate Cause` = "Indeterminate",
  `Likely Cause` = "Likely",
  `Cannot be Evaluated` = "Cannot\nbe\nevaluated"
)

# Returns a leaflet palette function appropriate for the chosen layer column
make_palette <- function(layer, values) {
  if (layer %in% continuous_layers) {
    colorNumeric(
      palette = c(brand$blue, brand$teal, brand$zest, brand$cinnamon),
      domain = values, na.color = "#BBBBBB"
    )
  } else {
    colorFactor(
      palette = unname(stressor_colors[stressor_levels]),
      levels = stressor_levels, na.color = "#BBBBBB"
    )
  }
}

# Human-readable stressor labels for the site-history table
stressor_label <- c(
  Std_conductivity   = "Salinization (Standard)",
  Mod_conductivity   = "Salinization (Modified)",
  Std_eutrophication = "Eutrophication (Standard)",
  Mod_eutrophication = "Eutrophication (Modified)",
  Std_habitat        = "Habitat (Standard)",
  Mod_habitat        = "Habitat (Modified)",
  Std_temperature    = "Temperature (Standard)",
  Mod_temperature    = "Temperature (Modified)"
)
