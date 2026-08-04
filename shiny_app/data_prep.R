# One-time setup script: fetches/derives static assets used by the app.
# Re-run only if the logo, regional board boundaries, or SMC Sheds boundaries need refreshing.
library(sf)
library(dplyr)

dir.create("www", showWarnings = FALSE)

# --- SCCWRP logo ---
download.file(
  "https://www.arcgis.com/sharing/rest/content/items/f998fed24ecc4c65a3f6d1f5e611e657/resources/sccwrp-logo.png?v=1785868757076",
  "www/sccwrp-logo.png", mode = "wb"
)

# --- Regional Water Quality Control Board boundaries (CA Water Boards public service) ---
rb_url <- "https://gispublic.waterboards.ca.gov/portalserver/rest/services/GAMA/Reference_Boundaries/MapServer/4/query?where=1=1&outFields=*&f=geojson"
rb <- st_read(rb_url, quiet = TRUE) %>%
  st_make_valid() %>%
  select(rb, rb_name) %>%
  st_transform(3310) %>%                                  # CA Albers (meters) for simplifying
  st_simplify(dTolerance = 200, preserveTopology = TRUE) %>%
  st_transform(4326)
st_write(rb, "www/regional_boards.geojson", delete_dsn = TRUE, quiet = TRUE)

# --- SMC Sheds boundaries (authoritative source) ---
smc_sheds <- st_read(
  "S:/SMCBasefiles/Boundaries/SMCSheds/SMCSheds2026/SMC_Sheds_Merge.shp", quiet = TRUE
) %>%
  select(SMC_Name, abbv) %>%
  st_transform(3310) %>%                                  # CA Albers (meters) for simplifying
  st_simplify(dTolerance = 100, preserveTopology = TRUE) %>%
  st_transform(4326) %>%
  st_make_valid()
st_write(smc_sheds, "www/smc_sheds.geojson", delete_dsn = TRUE, quiet = TRUE)

cat("Done. Files written to www/:\n")
print(list.files("www"))
