# ─────────────────────────────────────────────────────────────────────────────
# map_water.R
#
# Water layer (fjord, lakes, rivers) drawn on top of the subdistrict maps for
# orientation. Sourced after figure_notes.R in analysis.R and study_area_map.R.
#
# Source: Nasjonalt grunnkart for arealanalyse, land cover level 1
# 'hav' (sea) and 'ferskvann' (fresh water).
#
# The subdistrict boundaries reach further out into the fjord than the
# Grunnkart, which stops at the municipal border. Those parts of the
# subdistricts (about 30 ha, at Bygdøy, Bekkelaget, Bispevika and Ullern) are
# added to the water, so that no subdistrict colour shows outside the
# coastline. They are found as the parts of the subdistricts, within 600 m of
# their outer edge and of the sea, that no Grunnkart polygon covers.
#
# The layer is built once and cached in data/processed/water_oslo_v2.rds;
# delete or rename that file to rebuild it (takes about a minute).
#
# The Grunnkart is not open data (Norge digitalt licence), so neither the
# GeoPackage nor the cached layer is included in the public repository.
# Without them, the maps are drawn without the water layer.
#
# Usage: add water_layer() directly after the geom_sf() that fills the
# subdistricts, so the water covers the fjord part of the subdistrict polygons
# but stays below labels and other layers added later.
# ─────────────────────────────────────────────────────────────────────────────

WATER_GPKG  <- "data/raw/Basisdata_0301_Oslo_25832_GrunnkartArealanalyse_GPKG.gpkg"
WATER_CACHE <- "data/processed/water_oslo_v2.rds"
WATER_FILL  <- "#cfe3ee"
WATER_LINE  <- "#9cbfd3"

if (file.exists(WATER_CACHE)) {
  WATER_SF <- readRDS(WATER_CACHE)
} else if (!file.exists(WATER_GPKG)) {
  message("Grunnkart GeoPackage not found, maps are drawn without the water layer")
  WATER_SF <- NULL
} else {
  message("Building water layer for maps (first run only) ...")

  # 1. Sea and fresh water from the Grunnkart (not simplified, so that the
  #    outlines match the coastline of the subdistricts exactly)
  water <- sf::st_read(
    WATER_GPKG,
    query = "SELECT * FROM grunnkartflate
             WHERE arealdekkeniva1 IN ('hav', 'ferskvann')",
    quiet = TRUE
  ) |>
    sf::st_zm(drop = TRUE) |>             # file stores XYZM polygons
    sf::st_make_valid()

  # 2. Parts of the subdistricts in the fjord outside the Grunnkart
  subdistricts_utm <- sf::st_read("data/raw/delbydelsgrenser.geojson", quiet = TRUE) |>
    sf::st_zm(drop = TRUE) |>
    sf::st_transform(25832) |>
    sf::st_make_valid()

  sea_union <- sf::st_union(water[water$arealdekkeniva1 == "hav", ])
  sub_union <- sf::st_union(subdistricts_utm)

  band <- sf::st_buffer(sf::st_boundary(sub_union), 600) |>
    sf::st_intersection(sub_union) |>
    sf::st_intersection(sf::st_buffer(sea_union, 600))

  covered <- sf::st_read(WATER_GPKG, layer = "grunnkartflate",
                         wkt_filter = sf::st_as_text(band), quiet = TRUE) |>
    sf::st_zm(drop = TRUE) |>
    sf::st_make_valid() |>
    sf::st_union()

  outside <- sf::st_difference(band, covered) |>
    sf::st_collection_extract("POLYGON") |>
    sf::st_cast("POLYGON")
  outside <- outside[as.numeric(sf::st_area(outside)) > 500 &
                       lengths(sf::st_intersects(outside,
                                                 sf::st_buffer(sea_union, 5))) > 0]

  # 3. Combine and dissolve (so only the coastline gets an outline, not the
  #    internal borders between Grunnkart polygons), then transform to the
  #    CRS of the maps
  WATER_SF <- sf::st_sf(geometry = sf::st_union(c(sf::st_geometry(water), outside))) |>
    sf::st_simplify(dTolerance = 1) |>     # removes only sub-metre detail
    sf::st_transform(4326)
  WATER_SF <- WATER_SF[!sf::st_is_empty(WATER_SF), ]
  saveRDS(WATER_SF, WATER_CACHE)
}

water_layer <- function(fill = WATER_FILL, colour = WATER_LINE, linewidth = 0.1) {
  if (is.null(WATER_SF)) return(NULL)
  ggplot2::geom_sf(data = WATER_SF, fill = fill, colour = colour,
                   linewidth = linewidth, inherit.aes = FALSE,
                   show.legend = FALSE)
}
