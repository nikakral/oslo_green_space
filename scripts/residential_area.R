# ─────────────────────────────────────────────
# RESIDENTIAL AREA PER SUBDISTRICT
# Source: Nasjonalt grunnkart for arealanalyse (NIBIO, SSB, Kartverket,
# Miljødirektoratet), Oslo extract, EUREF89 UTM 32N (EPSG:25832).
# Residential land = arealbruklandhovedklasse 'Boligbebyggelse'
# (includes mixed residential/commercial, 'BoligNaering').
# Output: data/processed/residential_area.csv
#   district_code, area_km2 (whole subdistrict, land and water),
#   residential_km2, residential_share
# Run from the project root (master_thesis/).
# ─────────────────────────────────────────────

library(sf)
library(tidyverse)

GPKG <- "data/raw/Basisdata_0301_Oslo_25832_GrunnkartArealanalyse_GPKG.gpkg"

# Read only the residential polygons (SQL filter keeps memory use low)
residential <- st_read(
  GPKG,
  query = "SELECT * FROM grunnkartflate
           WHERE arealbruklandhovedklasse = 'Boligbebyggelse'",
  quiet = TRUE
) %>%
  st_zm(drop = TRUE) %>%          # the file stores 3D polygons with measures (XYZM)
  st_make_valid()

cat("Residential polygons:", nrow(residential), "\n")
print(table(residential$arealbruklandunderklasse))

# Subdistrict boundaries, transformed to the same CRS as the grunnkart
boundaries <- st_read("data/raw/delbydelsgrenser.geojson", quiet = TRUE) %>%
  st_zm(drop = TRUE) %>%
  select(district_code = delbydel_nr, district_name = delbydel) %>%
  st_transform(25832) %>%
  st_make_valid()

stopifnot(st_crs(residential) == st_crs(boundaries))

# Residential area within each (unbuffered) subdistrict
residential_by_district <- st_intersection(   # warning "attribute variables are assumed spatially constant" is expected and harmless
  boundaries,
  st_union(residential)          # dissolve first, so overlaps are not counted twice
) %>%
  mutate(residential_km2 = as.numeric(st_area(.)) / 1e6) %>%
  st_drop_geometry() %>%
  group_by(district_code) %>%
  summarise(residential_km2 = sum(residential_km2), .groups = "drop")

residential_area <- boundaries %>%
  mutate(area_km2 = as.numeric(st_area(.)) / 1e6) %>%
  st_drop_geometry() %>%
  left_join(residential_by_district, by = "district_code") %>%
  mutate(
    residential_km2   = replace_na(residential_km2, 0),
    residential_share = residential_km2 / area_km2,
    district_code     = as.numeric(district_code)
  ) %>%
  arrange(district_code)

print(as_tibble(residential_area), n = 100)

write_csv(residential_area, "data/processed/residential_area.csv")
cat("Saved to data/processed/residential_area.csv\n")

# Quick visual check
ggplot() +
  geom_sf(data = boundaries, fill = "grey95", colour = "grey60", linewidth = 0.2) +
  geom_sf(data = residential, fill = "darkorange", colour = NA) +
  labs(title = "Residential land (Boligbebyggelse), Grunnkart for arealanalyse") +
  theme_void()
ggsave("outputs/diagnostics/residential_area_map.png", width = 8, height = 10, dpi = 200)
