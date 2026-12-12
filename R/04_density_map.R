# ------------------ Density Map of Public Transport Victims --------------------- #

# Where do victims on public transport concentrate at the spike hours of class days?
# A density map drawn on a real street map (plotly densitymapbox, no token needed).
#
# Output: fig/04_transit/where/5_density_map_interactive.html
# For the article: open the HTML in the browser and click the camera icon
# ("Download plot as png"). The PNG comes out at 1400 x 1100 px, scale 2.

source("R/04_setup.R")

# Who goes on the map: "Under 18" or "All ages"
WHO <- "Under 18"

# Default location in front of the precinct 115 station house, not a real place
# (docs/data_quality.txt, section 10)
DEFAULT_LAT <- 40.75657
DEFAULT_LON <- -73.87593


# --------- Data ---------- #

# Victims at the spike hours of class days, with a person of known age
# and real coordinates (no NA, no 0,0 placeholder, no default point)
victims <- nypd_tr |>
  filter(hour_group == "Spike hours",
         classes == "Classes",
         vic_age_group %in% names(pal_age),
         !is.na(latitude), !is.na(longitude), latitude != 0,
         !(round(latitude, 5) == DEFAULT_LAT & round(longitude, 5) == DEFAULT_LON))

if (WHO == "Under 18") {
  victims <- victims |> filter(vic_age_group == "<18")
}

cat("Victims on the map:", format(nrow(victims), big.mark = ","), "\n")


# --------- Map ---------- #

# One hue, from transparent (no victims) to ORANGE_TEXT (most victims),
# visible from low densities so isolated victims still show.
# list(), not c(): c() would turn the stops into text and the map refuses them
density_scale <- list(list(0,    "rgba(232, 121, 47, 0)"),
                      list(0.05, "rgba(232, 121, 47, 0.35)"),
                      list(0.4,  ORANGE),
                      list(1,    ORANGE_TEXT))

base_style <- list(
  version = 8,
  sources = list(esri = list(
    type = "raster", tileSize = 256,
    tiles = list("https://server.arcgisonline.com/ArcGIS/rest/services/Canvas/World_Light_Gray_Base/MapServer/tile/{z}/{y}/{x}"),
    attribution = "Tiles &copy; Esri, HERE, Garmin, &copy; OpenStreetMap contributors"
  )),
  layers = list(list(id = "esri", type = "raster", source = "esri"))
)

density_map <- plot_ly(victims,
                       type = "densitymapbox",
                       lat = ~latitude, lon = ~longitude,
                       radius = 12,
                       # each victim weighs 1/6, so a spot turns dark from about 6 victims
                       # (with weight 1, every single victim was already dark)
                       z = rep(1, nrow(victims)), zmin = 0, zmax = 6,
                       colorscale = density_scale,
                       showscale = FALSE,
                       hoverinfo = "skip") |>
  layout(
    title = list(text = paste0("Victims on Public Transport at Spike Hours, Class Days",
                               "<br><sup>(", WHO, ", 2020-2025, n = ",
                               scales::comma(nrow(victims)),
                               " victims, darker means more victims)</sup>"),
                 x = 0.02),
    # Street map: Esri's light grey tiles, which need no API key and also load
    # when the HTML is opened from a file (CARTO now asks for a key and
    # OpenStreetMap blocks pages opened from a file).
    # The tiles go inside the map style, so the density is always drawn on top.
    mapbox = list(style = base_style,
                  center = list(lat = 40.70, lon = -73.97),
                  zoom = 10),
    margin = list(t = 70, l = 10, r = 10)
  ) |>
  # Size of the PNG from the camera icon, large enough for the article
  config(toImageButtonOptions = list(format = "png", filename = "5_density_map",
                                     width = 1100, height = 1100, scale = 2))

density_map

save_html(density_map, FIG_WHERE, "5_density_map", caption = CAP_NYPD_CAL)
