library(sf)
library(tidyverse)

# Load and drop Z dimension
boundaries <- st_read("data/raw/delbydelsgrenser.geojson") %>%
  st_zm(drop = TRUE)

# Check structure
cat("Number of features:", nrow(boundaries), "\n")
cat("\nColumn names:\n")
print(names(boundaries))

cat("\nFirst few rows:\n")
print(head(boundaries))

# Quick plot to verify
plot(st_geometry(boundaries), main = "Oslo sub-districts")

# Quick map to verify boundaries look correct
ggplot(boundaries) +
  geom_sf(fill = "lightgreen", colour = "white", linewidth = 0.3) +
  labs(title = "Oslo sub-districts (delbydeler)",
       subtitle = paste(nrow(boundaries), "sub-districts")) +
  theme_minimal()

ggsave("outputs/oslo_subdistricts_map.png", width = 8, height = 10, dpi = 300)
cat("Map saved to outputs/oslo_subdistricts_map.png\n")

# Convert to shapefile for GEE upload
st_write(boundaries, "data/raw/oslo_delbydeler.shp", 
         delete_dsn = TRUE,
         layer_options = "ENCODING=UTF-8")