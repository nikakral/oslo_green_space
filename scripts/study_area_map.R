# ─────────────────────────────────────────────
# study_area_map.R
#
# Reference map of Oslo's subdistricts for the methods chapter:
# each subdistrict is labelled with its code (the same codes as in the
# per-subdistrict table), coloured by city zone, with an inset of the
# dense inner city and a code–name key grouped by zone.
#
# Output: outputs/maps/study_area_subdistricts.png
# Run from the master_thesis folder: Rscript scripts/study_area_map.R
# ─────────────────────────────────────────────

library(tidyverse)
library(sf)
library(patchwork)

START_YEAR <- 2008

# Same zone definition as in the analysis scripts
ZONE_EN <- c(
  "Indre by øst"  = "Inner city east",
  "Indre by vest" = "Inner city west",
  "Ytre by vest"  = "Outer city west",
  "Ytre by øst"   = "Outer city east",
  "Ytre by sør"   = "Outer city south"
)
zone_bilingual <- paste0(unname(ZONE_EN), " (", names(ZONE_EN), ")")

ZONE_MAP <- tribble(
  ~bydel_nr, ~zone,
  1,  "Indre by øst",
  2,  "Indre by øst",
  3,  "Indre by øst",
  4,  "Indre by vest",
  5,  "Indre by vest",
  6,  "Ytre by vest",
  7,  "Ytre by vest",
  8,  "Ytre by vest",
  9,  "Ytre by øst",
  10, "Ytre by øst",
  11, "Ytre by øst",
  12, "Ytre by øst",
  13, "Ytre by sør",
  14, "Ytre by sør",
  15, "Ytre by sør"
) %>%
  mutate(zone = zone_bilingual[match(zone, names(ZONE_EN))])

ZONE_LEVELS <- c(zone_bilingual, "Sentrum")

# Light zone colours (same hues as the zone figures, lighter for a base map)
ZONE_FILL <- setNames(
  c("#f4a3a0", "#f9c4a8", "#a9bfdc", "#cdb8dd", "#a8d5a2", "#bdbdbd"),
  ZONE_LEVELS
)

# Figure saving (no titles, cropped margins, figure index)
SHOW_TITLES     <- FALSE
SHOW_MAP_AXES   <- FALSE
TRIM_WHITESPACE <- TRUE
FIG_SCRIPT      <- "study_area_map.R"
FIG_SENSOR      <- "not applicable"
FIG_INDEX_PATH  <- "outputs/figure_index_study_area.csv"
source("scripts/figure_notes.R")
source("scripts/map_water.R")

# ── Data ─────────────────────────────────────────────────────────────────────
subdistricts <- st_read("data/raw/delbydelsgrenser.geojson", quiet = TRUE) %>%
  st_zm(drop = TRUE) %>%
  transmute(district_code = as.numeric(delbydel_nr),
            district_name = delbydel) %>%
  mutate(
    code_str = as.character(district_code),
    bydel_nr = if_else(nchar(code_str) == 4,
                       as.integer(substr(code_str, 1, 2)),
                       as.integer(substr(code_str, 1, 1)))
  ) %>%
  left_join(ZONE_MAP, by = "bydel_nr") %>%
  mutate(
    marka = district_code %in% c(1701, 1702),
    zone  = case_when(marka ~ NA_character_,
                      district_code == 1601 ~ "Sentrum",
                      TRUE ~ zone),
    zone  = factor(zone, levels = ZONE_LEVELS)
  )

# Label positions: a point guaranteed to lie inside each polygon
label_pts <- subdistricts %>%
  filter(!marka) %>%
  st_transform(25833) %>%                 # metres, for a correct interior point
  st_point_on_surface() %>%
  st_transform(4326) %>%
  mutate(x = st_coordinates(.)[, 1], y = st_coordinates(.)[, 2]) %>%
  st_drop_geometry()

# Inner city window for the inset (bydel 1–5 and Sentrum)
inset_box <- c(xmin = 10.69, xmax = 10.80, ymin = 59.900, ymax = 59.945)
in_inset  <- with(label_pts, x > inset_box["xmin"] & x < inset_box["xmax"] &
                             y > inset_box["ymin"] & y < inset_box["ymax"])
# In the inset, skip labels so close to the frame that they would be cut off
edge <- c(x = 0.004, y = 0.0015)
in_inset_core <- with(label_pts, x > inset_box["xmin"] + edge["x"] & x < inset_box["xmax"] - edge["x"] &
                                 y > inset_box["ymin"] + edge["y"] & y < inset_box["ymax"] - edge["y"])


# ── Scale bar ────────────────────────────────────────────────────────────────
# Drawn in lon/lat. Tick positions in km are converted to degrees of longitude
# at the latitude of the bar (exact there, within 1 % across the map).
scale_bar <- function(x0, y0, ticks, lat = y0, height = 0.0012, text_size = 2.3) {
  deg_per_km <- 1 / (111.32 * cos(lat * pi / 180))
  xs <- x0 + ticks * deg_per_km
  n  <- length(ticks) - 1
  pad_x <- (xs[length(xs)] - xs[1]) * 0.06
  list(
    annotate("rect", xmin = xs[1] - pad_x, xmax = xs[length(xs)] + pad_x * 2.2,
             ymin = y0 - height * 1.2, ymax = y0 + height * 4.2,
             fill = "white", colour = NA, alpha = 0.85),
    annotate("rect", xmin = xs[-length(xs)], xmax = xs[-1],
             ymin = y0, ymax = y0 + height,
             fill = rep(c("grey20", "white"), length.out = n),
             colour = "grey20", linewidth = 0.25),
    annotate("text", x = xs, y = y0 + height + height * 0.9,
             label = c(ticks[-length(ticks)], paste(ticks[length(ticks)], "km")),
             size = text_size, colour = "grey15", vjust = 0)
  )
}

# ── Main map ─────────────────────────────────────────────────────────────────
base_map <- function(xlim, ylim, labels, label_size) {
  ggplot() +
    geom_sf(data = subdistricts %>% filter(marka),
            fill = "grey92", colour = "white", linewidth = 0.3) +
    geom_sf(data = subdistricts %>% filter(!marka),
            aes(fill = zone), colour = "white", linewidth = 0.3) +
    water_layer() +
    geom_text(data = labels, aes(x = x, y = y, label = district_code),
              size = label_size, colour = "grey15") +
    scale_fill_manual(values = ZONE_FILL, name = NULL, drop = FALSE) +
    coord_sf(xlim = xlim, ylim = ylim, expand = FALSE) +
    theme_void() +
    theme(legend.position = "none")
}

map_main <- base_map(xlim = c(10.62, 10.95), ylim = c(59.80, 60.01),
                     labels = label_pts[!in_inset_core, ], label_size = 2.1) +
  annotate("rect", xmin = inset_box["xmin"], xmax = inset_box["xmax"],
           ymin = inset_box["ymin"], ymax = inset_box["ymax"],
           fill = NA, colour = "grey20", linewidth = 0.4) +
  scale_bar(x0 = 10.872, y0 = 59.8035, ticks = c(0, 1, 2, 4), height = 0.0018)

map_inset <- base_map(xlim = inset_box[c("xmin", "xmax")],
                      ylim = inset_box[c("ymin", "ymax")],
                      labels = label_pts[in_inset_core, ], label_size = 2.3) +
  theme(panel.border = element_rect(fill = NA, colour = "grey20", linewidth = 0.6),
        plot.background = element_rect(fill = "white", colour = NA)) +
  scale_bar(x0 = 10.6975, y0 = 59.9017, ticks = c(0, 0.5, 1), height = 0.0004, text_size = 2.0)

# ── Code–name key, grouped by zone ───────────────────────────────────────────
key <- label_pts %>%
  mutate(zone = factor(zone, levels = ZONE_LEVELS)) %>%
  arrange(zone, district_code)

key_lines <- key %>%
  group_by(zone) %>%
  group_modify(~ bind_rows(
    tibble(text = as.character(.y$zone), type = "head"),
    tibble(text = paste0(.x$district_code, "  ", .x$district_name), type = "item")
  )) %>%
  ungroup() %>%
  mutate(zone = as.character(zone))

n_cols  <- 4
per_col <- ceiling(nrow(key_lines) / n_cols)
# Avoid starting a column with an item whose heading is at the bottom of the previous one
key_lines <- key_lines %>%
  mutate(row = row_number(),
         col = (row - 1) %/% per_col,
         y   = -((row - 1) %% per_col))

map_key <- ggplot(key_lines) +
  geom_tile(data = filter(key_lines, type == "head"),
            aes(x = col + 0.42, y = y, fill = zone),
            width = 0.86, height = 0.9, show.legend = FALSE) +
  geom_text(aes(x = col + 0.02, y = y, label = text,
                fontface = if_else(type == "head", "bold", "plain")),
            hjust = 0, size = 2.3, colour = "grey10") +
  scale_fill_manual(values = ZONE_FILL) +
  scale_x_continuous(limits = c(-0.05, n_cols), expand = c(0, 0)) +
  scale_y_continuous(expand = expansion(add = 0.6)) +
  theme_void()

# ── Combine and save ─────────────────────────────────────────────────────────
maps <- map_main +
  inset_element(map_inset, left = 0.00, bottom = 0.00, right = 0.42, top = 0.36,
                align_to = "panel")

study_area <- maps / map_key + plot_layout(heights = c(1.55, 1))

ggsave("outputs/maps/study_area_subdistricts.png", study_area,
       width = 8.3, height = 11.7, dpi = 300)
cat("Saved to outputs/maps/study_area_subdistricts.png\n")
