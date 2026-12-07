library(sf)
library(maptiles)
library(terra)
library(tidyterra)
library(ggplot2)
library(dplyr)
library(readr)
library(fs)

# -------------------------------------------------------
# 1. Read OS Maps API key
# -------------------------------------------------------

library(osdatahub)


os_api_key <- readr::read_lines(
  fs::path(lp_path, "Services", "os_maps_api_key"),
  n_max = 1L
)

# -------------------------------------------------------
# 2. Define OS Maps tile provider
# -------------------------------------------------------

map_style <- "Light_3857"

osmaps <- list(
  src = paste0("OS_", map_style),
  q = paste0(
    "https://api.os.uk/maps/raster/v1/zxy/",
    map_style,
    "/{z}/{x}/{y}.png?key={apikey}"
  ),
  sub = "",
  cit = "Contains OS data © Crown copyright and database rights."
)

# -------------------------------------------------------
# 3. Create bounding box
# -------------------------------------------------------

service_bbox <- sf::st_bbox(
  c(
    xmin = min_long,
    ymin = min_lat,
    xmax = max_long,
    ymax = max_lat
  ),
  crs = sf::st_crs(4326)
)

service_area <- sf::st_as_sfc(service_bbox)

# -------------------------------------------------------
# 4. Download OS basemap (no persistent cache)
# -------------------------------------------------------

service_map_background <- maptiles::get_tiles(
  x = service_area,
  provider = osmaps,
  #zoom = 12,
  crop = TRUE,
  apikey = os_api_key,
  #cachedir = NULL,
  verbose = FALSE
)

# Confirm raster type
class(service_map_background)

# -------------------------------------------------------
# 5. Create map
# -------------------------------------------------------

service_map <- ggplot() +
  
  # OS basemap
  tidyterra::geom_spatraster_rgb(
    data = service_map_background
  ) +
  
  # All HSCP locality polygons
  geom_sf(
    data = shp_hscp,
    mapping = aes(
      fill = hscp_local,
      linewidth = border_thickness
    ),
    colour = "white",
    alpha = 0.4,
    inherit.aes = FALSE
  ) +
  
  scale_linewidth(
    range = c(0.2, 1),
    guide = "none"
  ) +
  
  labs(fill = "Locality") +
  
  # White outline for selected locality
  geom_sf(
    data = shp_hscp |>
      dplyr::filter(hscp_locality == LOCALITY),
    fill = NA,
    colour = "white",
    linewidth = 1.5,
    alpha = 0.3,
    inherit.aes = FALSE
  ) +
  
  # Purple outline for selected locality
  geom_sf(
    data = shp_hscp |>
      dplyr::filter(hscp_locality == LOCALITY),
    fill = NA,
    colour = "#3F085C",
    linewidth = 0.8,
    inherit.aes = FALSE
  ) +
  
  # Match coordinate system to OS basemap
  coord_sf(
    crs = sf::st_crs(3857),
    expand = FALSE
  )

# -------------------------------------------------------
# 6. Display map
# -------------------------------------------------------

service_map
