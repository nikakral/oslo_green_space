library(tidyverse)
library(sf)
library(patchwork)
library(biscale)
library(cowplot)
library(trend)
library(DT)
library(ggrepel)

# ─────────────────────────────────────────────

START_YEAR <- 2008
# DISTRICTS TO EXCLUDE
# Nordmarka (1701) and Østmarka (1702) — uninhabited forest areas
# No residents, no socioeconomic data
# To include them again, set EXCLUDE_DISTRICTS <- c()
# ─────────────────────────────────────────────

EXCLUDE_DISTRICTS <- c(1701, 1702)

# ── Five-zone city division ──────────────────────────────────────────────────
# Source: Oslo kommune geografiske inndelinger
# https://www.oslo.kommune.no/statistikk/geografiske-inndelinger/#indre-og-ytre-by
ZONE_EN <- c(
  "Indre by øst"  = "Inner city east",
  "Indre by vest" = "Inner city west",
  "Ytre by vest"  = "Outer city west",
  "Ytre by øst"   = "Outer city east",
  "Ytre by sør"   = "Outer city south"
)
ZONE_LABELS <- unname(ZONE_EN)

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
  mutate(zone = unname(ZONE_EN[zone]))

# Names of the three approaches — used in all figures and tables
APPROACH_1 <- "Approach 1: spatial aggregation first"
APPROACH_2 <- "Approach 2: temporal aggregation first"
APPROACH_3 <- "Approach 3: NDVI threshold 0.3"
# Two-line versions for small panels
APPROACH_1_SHORT <- "Approach 1\nspatial aggregation first"
APPROACH_2_SHORT <- "Approach 2\ntemporal aggregation first"
APPROACH_3_SHORT <- "Approach 3\nNDVI threshold 0.3"

# Zone colours (used in zone time series and per capita scatter)
zone_colors <- c(
  "Inner city east"  = "#d73027",
  "Inner city west"  = "#f46d43",
  "Outer city west"  = "#4575b4",
  "Outer city east"  = "#8073ac",
  "Outer city south" = "#1a9641"
)

# Diverging fill for trend maps: loss (brown) – no change – gain (green)
# Save size of the single maps shown side by side at half text width in the
# thesis. Smaller than the old 8 x 10 in so legend text stays readable in print.
MAP_W <- 4
MAP_H <- 5

# Legend below the map, horizontal, one-line title. All single maps then have
# the same width and the same legend height, so panels shown side by side in
# the thesis come out the same size.
print_map_legend <- function(title) {
  list(
    guides(fill = guide_colourbar(title = title, title.position = "top",
                                  title.hjust = 0.5,
                                  barwidth = unit(4.5, "cm"),
                                  barheight = unit(0.3, "cm"))),
    theme(legend.position = "bottom", legend.direction = "horizontal",
          legend.title = element_text(size = 10),
          legend.text = element_text(size = 8.5),
          legend.margin = margin(0, 0, 0, 0))
  )
}

scale_fill_trend <- function(limits = NULL, ...) {
  scale_fill_gradient2(low = "#8c510a", mid = "#f7f7f7", high = "#01665e",
                       midpoint = 0, limits = limits,
                       oob = scales::squish, na.value = "lightgrey", ...)
}

# Socioeconomic predictor maps use a separate palette so they are not read as green space
# Sequential: light grey -> dark blue; diverging: decline (orange) – 0 – growth (blue)
SOCIO_HIGH <- "#2c3e70"
scale_fill_socio_trend <- function(limits = NULL, ...) {
  scale_fill_gradient2(low = "#b35806", mid = "#f7f7f7", high = SOCIO_HIGH,
                       midpoint = 0, limits = limits,
                       oob = scales::squish, na.value = "lightgrey", ...)
}

# ── Figure saving: no titles in saved figures + figure index ─────────────────
# Titles stay in the code below; ggsave() (from figure_notes.R) removes them
# when saving and records each figure in FIG_INDEX_PATH.
SHOW_TITLES    <- FALSE   # TRUE = save figures with titles
SHOW_MAP_AXES  <- FALSE   # TRUE = keep coordinates and grid lines on maps
TRIM_WHITESPACE <- TRUE   # crop empty white margins from saved PNGs (needs the png package)
FIG_SCRIPT     <- "analysis.R"
FIG_SENSOR     <- "Landsat 5/7/8/9 (Landsat 5/7 harmonised to OLI)"
FIG_INDEX_PATH <- "outputs/figure_index.csv"
source("scripts/figure_notes.R")
source("scripts/map_water.R")

# ─────────────────────────────────────────────
# LOAD DATA
# ─────────────────────────────────────────────

boundaries <- st_read("data/raw/delbydelsgrenser.geojson") %>%
  st_zm(drop = TRUE) %>%
  select(district_code = delbydel_nr, district_name = delbydel, bydel, geometry)

# Zone-level green area (1 km buffer around dissolved zone boundaries, from GEE)
green_area_zones <- tryCatch(
  read_csv("data/raw/gee_exports/landsat_green_area_zones_0_3.csv") %>%
    mutate(zone = unname(ZONE_EN[zone])),
  error = function(e) { message("Zone CSV not yet available — skipping zone analysis"); NULL }
)

ndvi_landsat <- read_csv("data/processed/ndvi_subdistrict.csv") %>%
  dplyr::filter(!district_code %in% EXCLUDE_DISTRICTS)

income <- read_csv("data/processed/income.csv") %>%
  dplyr::filter(!district_code %in% EXCLUDE_DISTRICTS)

population <- read_csv("data/processed/population.csv") %>%
  dplyr::filter(!district_code %in% EXCLUDE_DISTRICTS)

pixel_trend <- read_csv("data/processed/ndvi_pixel_trend.csv") %>%
  dplyr::filter(!district_code %in% EXCLUDE_DISTRICTS)

# Residential area per subdistrict, from scripts/residential_area.R
boundaries_area <- read_csv("data/processed/residential_area.csv") %>%
  select(district_code, area_km2, residential_km2)


# ─────────────────────────────────────────────
# MERGE INTO ANALYSIS DATASET
# ─────────────────────────────────────────────

analysis <- ndvi_landsat %>%
  filter(year <= 2024) %>%
  left_join(income %>% select(district_code, year, income_nok),
            by = c("district_code", "year")) %>%
  left_join(population %>% select(district_code, year, population),
            by = c("district_code", "year"))

analysis_clean <- analysis %>%
  dplyr::filter(!is.na(ndvi)) %>%
  dplyr::filter(!is.na(income_nok))


# ─────────────────────────────────────────────
# TREND FUNCTIONS
# Sen's slope + Mann-Kendall test
# Non-parametric, robust to outliers and non-normal distributions
# Following Venter et al. (2020)
# ─────────────────────────────────────────────

calc_slope <- function(y, x = NULL) {
  if (sum(!is.na(y)) < 3) return(NA)
  sens.slope(y[!is.na(y)])$estimates
}

calc_slope_pval <- function(y, x = NULL) {
  if (sum(!is.na(y)) < 3) return(NA)
  mk.test(y[!is.na(y)])$p.value
}


# ─────────────────────────────────────────────
# CALCULATE TRENDS (R Sen's slope)
# Median used as baseline — robust to outliers
# and skewness in both NDVI and income data
# ─────────────────────────────────────────────

ndvi_trend <- analysis_clean %>%
  group_by(district_code, district_name) %>%
  summarise(
    ndvi_slope = calc_slope(ndvi),
    ndvi_pval = calc_slope_pval(ndvi),
    ndvi_median = median(ndvi, na.rm = TRUE),
    n_years = n(),
    .groups = "drop"
  )

pop_trend <- population %>%
  dplyr::filter(year >= 2008 & year <= 2024) %>%
  group_by(district_code, district_name) %>%
  summarise(
    pop_slope = calc_slope(population),
    pop_median = median(population, na.rm = TRUE),
    .groups = "drop"
  )

income_trend <- analysis_clean %>%
  group_by(district_code, district_name) %>%
  summarise(
    income_slope = calc_slope(income_nok),
    income_median = median(income_nok, na.rm = TRUE),
    .groups = "drop"
  )

income_baseline <- analysis_clean %>%
  dplyr::filter(year == START_YEAR) %>%
  select(district_code, income_baseline = income_nok)

# Population at the end of the period, for population density. Residential
# area (Grunnkart for arealanalyse) describes land use around 2025, so the
# population is taken from the same time rather than the median over the period
DENSITY_YEAR <- 2024
pop_density_year <- population %>%
  dplyr::filter(year == DENSITY_YEAR) %>%
  select(district_code, pop_density_year = population)

trends <- ndvi_trend %>%
  left_join(pop_trend %>% select(district_code, pop_slope, pop_median),
            by = "district_code") %>%
  left_join(income_trend %>% select(district_code, income_slope, income_median),
            by = "district_code") %>%
  left_join(income_baseline, by = "district_code") %>%
  left_join(pop_density_year, by = "district_code") %>%
  left_join(boundaries_area, by = "district_code") %>%
  mutate(
    ndvi_slope_relative = ndvi_slope / ndvi_median,
    pop_density = pop_density_year / residential_km2,
    # Relative trends (% per year): population slope relative to the median
    # population over the period, income slope relative to income in START_YEAR
    pop_slope_rel = 100 * pop_slope / pop_median,
    income_slope_rel = 100 * income_slope / income_baseline
  )

map_trends <- boundaries %>%
  mutate(district_code = as.numeric(district_code)) %>%
  left_join(trends, by = "district_code")

trends_pixel <- pixel_trend %>%
  select(district_code, ndvi_slope, ndvi_median_pixel) %>%
  rename(ndvi_slope_pixel = ndvi_slope) %>%
  left_join(trends %>% select(district_code, district_name,
                              pop_slope_rel, income_slope_rel, pop_density),
            by = "district_code") %>%
  mutate(
    ndvi_slope_pixel_relative = ndvi_slope_pixel / ndvi_median_pixel
  )


# ─────────────────────────────────────────────
# SHARED COLOUR SCALE FOR ALL NDVI TREND MAPS
# Uses range across both district-level and
# pixel-level slopes for direct comparability
# ─────────────────────────────────────────────

ndvi_slope_min <- min(c(trends$ndvi_slope, trends_pixel$ndvi_slope_pixel),
                      na.rm = TRUE)
ndvi_slope_max <- max(c(trends$ndvi_slope, trends_pixel$ndvi_slope_pixel),
                      na.rm = TRUE)

map_trends_pixel <- boundaries %>%
  mutate(district_code = as.numeric(district_code)) %>%
  left_join(pixel_trend %>%
              select(district_code, ndvi_slope) %>%
              rename(pixel_slope = ndvi_slope),
            by = "district_code")


# ─────────────────────────────────────────────
# NDVI TREND MAP (R Sen's slope)
# ─────────────────────────────────────────────

map_ndvi <- ggplot(map_trends) +
  geom_sf(aes(fill = ndvi_slope), colour = "white", linewidth = 0.3) +
  water_layer() +
  scale_fill_trend(limits = c(ndvi_slope_min, ndvi_slope_max),
                      name = "NDVI Sen's\nslope\n(per year)") +
  coord_sf(xlim = c(10.62, 10.95), ylim = c(59.80, 60.01)) +
  labs(title = "Change in green space availability in Oslo",
       subtitle = "Approach 1, spatial aggregation first: Landsat NDVI Sen's slope per sub-district 2008-2024") +
  theme_minimal()

ggsave("outputs/maps/trends/a1_trend_abs_map.png", map_ndvi + print_map_legend("NDVI trend (NDVI units per year)"),
       width = MAP_W, height = MAP_H, dpi = 300)
cat("Saved to outputs/maps/trends/a1_trend_abs_map.png\n")


# ─────────────────────────────────────────────
# PIXEL TREND MAP
# ─────────────────────────────────────────────

map_pixel <- ggplot(map_trends_pixel) +
  geom_sf(aes(fill = pixel_slope), colour = "white", linewidth = 0.3) +
  water_layer() +
  scale_fill_trend(limits = c(ndvi_slope_min, ndvi_slope_max),
                      name = "NDVI Sen's\nslope\n(per year)") +
  coord_sf(xlim = c(10.62, 10.95), ylim = c(59.80, 60.01)) +
  labs(title = "Change in green space availability in Oslo",
       subtitle = "Approach 2, temporal aggregation first: Landsat NDVI Sen's slope per sub-district 2008-2024") +
  theme_minimal()

ggsave("outputs/maps/trends/a2_trend_abs_map.png", map_pixel + print_map_legend("NDVI trend (NDVI units per year)"),
       width = MAP_W, height = MAP_H, dpi = 300)
cat("Saved to outputs/maps/trends/a2_trend_abs_map.png\n")


# ─────────────────────────────────────────────
# POPULATION TREND MAP
# ─────────────────────────────────────────────

# Colour scales of the trend maps are capped at the 95th percentile (rounded up),
# so a few extreme subdistricts (e.g. Bispevika) do not wash out the rest;
# values above the cap get the darkest colour and the top label shows "≥"
cap_upper  <- function(x) ceiling(quantile(x, 0.95, na.rm = TRUE))
cap_labels <- function(cap) function(b) ifelse(abs(b - cap) < 1e-9, paste0("\u2265", b), as.character(b))

pop_cap <- cap_upper(trends$pop_slope_rel)
pop_low <- floor(min(trends$pop_slope_rel, na.rm = TRUE))

map_pop <- ggplot(map_trends) +
  geom_sf(aes(fill = pop_slope_rel), colour = "white", linewidth = 0.3) +
  water_layer() +
  scale_fill_socio_trend(limits = c(pop_low, pop_cap),
                         breaks = seq(pop_low, pop_cap, 1),
                         labels = cap_labels(pop_cap),
                         name = "Population growth\n(% per year)") +
  coord_sf(xlim = c(10.62, 10.95), ylim = c(59.80, 60.01)) +
  labs(title = "Population growth in Oslo",
       subtitle = "Sen's slope relative to the median, per sub-district 2008-2024") +
  theme_minimal()

ggsave("outputs/maps/socioeconomic/pop_trend_map.png", map_pop + print_map_legend("Population growth (% per year)"),
       width = MAP_W, height = MAP_H, dpi = 300)
cat("Saved to outputs/maps/socioeconomic/pop_trend_map.png\n")

inc_cap <- cap_upper(trends$income_slope_rel)
inc_low <- floor(min(trends$income_slope_rel, na.rm = TRUE))

map_income_trend <- ggplot(map_trends) +
  geom_sf(aes(fill = income_slope_rel), colour = "white", linewidth = 0.3) +
  water_layer() +
  scale_fill_gradient(low = "#f7f7f7", high = SOCIO_HIGH,
                      limits = c(inc_low, inc_cap),
                      breaks = seq(inc_low, inc_cap, 1),
                      labels = cap_labels(inc_cap),
                      oob = scales::squish,
                      na.value = "lightgrey",
                      name = "Income growth\n(% per year)") +
  coord_sf(xlim = c(10.62, 10.95), ylim = c(59.80, 60.01)) +
  labs(title = "Income growth in Oslo",
       subtitle = "Sen's slope relative to the median, per sub-district 2008-2024") +
  theme_minimal()

ggsave("outputs/maps/socioeconomic/income_trend_map.png", map_income_trend + print_map_legend("Income growth (% per year)"),
       width = MAP_W, height = MAP_H, dpi = 300)
cat("Saved to outputs/maps/socioeconomic/income_trend_map.png\n")


# ─────────────────────────────────────────────
# INCOME BASELINE MAP
# Average income per person at START_YEAR (income baseline)
# ─────────────────────────────────────────────

map_income_baseline <- ggplot(map_trends) +
  geom_sf(aes(fill = income_baseline / 1000), colour = "white", linewidth = 0.3) +
  water_layer() +
  scale_fill_gradient(low = "#f7f7f7", high = SOCIO_HIGH,
                      na.value = "lightgrey",
                      name = "Average income\n(1000 NOK)") +
  coord_sf(xlim = c(10.62, 10.95), ylim = c(59.80, 60.01)) +
  labs(title = paste0("Baseline income in Oslo (", START_YEAR, ")"),
       subtitle = paste0("Average gross income per person (17+), ", START_YEAR)) +
  theme_minimal()

ggsave("outputs/maps/socioeconomic/income_baseline_map.png", map_income_baseline + print_map_legend("Average income 2008 (1000 NOK)"),
       width = MAP_W, height = MAP_H, dpi = 300)
cat("Saved to outputs/maps/socioeconomic/income_baseline_map.png\n")


# ─────────────────────────────────────────────
# POPULATION DENSITY MAP
# Median population over the study period / sub-district area
# ─────────────────────────────────────────────

map_pop_density <- ggplot(map_trends) +
  geom_sf(aes(fill = pop_density), colour = "white", linewidth = 0.3) +
  water_layer() +
  scale_fill_gradient(low = "#f7f7f7", high = SOCIO_HIGH,
                      na.value = "lightgrey",
                      name = "Population\ndensity\n(people/km\u00b2)") +
  coord_sf(xlim = c(10.62, 10.95), ylim = c(59.80, 60.01)) +
  labs(title = "Population density in Oslo",
       subtitle = paste0("Median population ", START_YEAR,
                         "-2024 per km\u00b2, per sub-district")) +
  theme_minimal()

ggsave("outputs/maps/socioeconomic/pop_density_map.png", map_pop_density + print_map_legend("Population density (people per km\u00b2)"),
       width = MAP_W, height = MAP_H, dpi = 300)
cat("Saved to outputs/maps/socioeconomic/pop_density_map.png\n")

# ─────────────────────────────────────────────
# GREEN AREA ANALYSIS - ABSOLUTE TRENDS
# Area of green space per district per year
# based on NDVI thresholds 0.2, 0.3, 0.4, 0.5, 0.6 
# ─────────────────────────────────────────────

green_area_0_2 <- read_csv("data/processed/green_area_0_2.csv") %>%
  dplyr::filter(!district_code %in% EXCLUDE_DISTRICTS)

green_area_0_3 <- read_csv("data/processed/green_area_0_3.csv") %>%
  dplyr::filter(!district_code %in% EXCLUDE_DISTRICTS)

green_area_0_4 <- read_csv("data/processed/green_area_0_4.csv") %>%
  dplyr::filter(!district_code %in% EXCLUDE_DISTRICTS)

green_area_0_5 <- read_csv("data/processed/green_area_0_5.csv") %>%
  dplyr::filter(!district_code %in% EXCLUDE_DISTRICTS)

green_area_0_6 <- read_csv("data/processed/green_area_0_6.csv") %>%
  dplyr::filter(!district_code %in% EXCLUDE_DISTRICTS)


# ─────────────────────────────────────────────
# GREEN AREA TRENDS — SEN'S SLOPE PER DISTRICT
# ─────────────────────────────────────────────

calc_green_trend <- function(data) {
  data %>%
    group_by(district_code) %>%
    summarise(
      green_slope = calc_slope(green_area_ha),
      green_pval = calc_slope_pval(green_area_ha),
      green_median = median(green_area_ha, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(green_slope_relative = green_slope / green_median) %>%
    left_join(trends %>% select(district_code, district_name,
                                pop_slope_rel, income_slope_rel, pop_density, income_baseline),
              by = "district_code")
}

green_trends_0_2 <- calc_green_trend(green_area_0_2)
green_trends_0_3 <- calc_green_trend(green_area_0_3)
green_trends_0_4 <- calc_green_trend(green_area_0_4)
green_trends_0_5 <- calc_green_trend(green_area_0_5)
green_trends_0_6 <- calc_green_trend(green_area_0_6)

# ─────────────────────────────────────────────
# GREEN AREA TREND MAP — threshold 0.3
# The colour scale covers the trends at all five thresholds

map_green_0_3 <- boundaries %>%
  mutate(district_code = as.numeric(district_code)) %>%
  left_join(green_trends_0_3, by = "district_code")


green_slope_min <- min(c(green_trends_0_2$green_slope,
                          green_trends_0_3$green_slope,
                          green_trends_0_4$green_slope,
                          green_trends_0_5$green_slope,
                          green_trends_0_6$green_slope), na.rm = TRUE)
green_slope_max <- max(c(green_trends_0_2$green_slope,
                          green_trends_0_3$green_slope,
                          green_trends_0_4$green_slope,
                          green_trends_0_5$green_slope,
                          green_trends_0_6$green_slope), na.rm = TRUE)

make_green_map <- function(data, threshold_label) {
  ggplot(data) +
    geom_sf(aes(fill = green_slope), colour = "white", linewidth = 0.3) +
    water_layer() +
        scale_fill_trend(limits = c(green_slope_min, green_slope_max),
                     name = "Green area\nSen's slope\n(ha/year)") +
    coord_sf(xlim = c(10.62, 10.95), ylim = c(59.80, 60.01)) +
    labs(title = paste("Green area trend \u2014 NDVI \u2265", threshold_label),
         subtitle = "Sen's slope of green area per sub-district 2008-2024") +
    theme_minimal()
}

map_g03 <- make_green_map(map_green_0_3, "0.3")

ggsave("outputs/maps/trends/a3_trend_abs_map_0_3.png", map_g03 + print_map_legend("Green area trend (ha per year)"),
       width = MAP_W, height = MAP_H, dpi = 300)
cat("Saved to outputs/maps/trends/a3_trend_abs_map_0_3.png\n")

# ─────────────────────────────────────────────
# RELATIVE NDVI TREND MAPS (district + pixel)
# Sen's slope / median NDVI, % per year
# Shared scale with relative green area map (threshold 0.3)
# ─────────────────────────────────────────────

map_trends_pixel_rel <- boundaries %>%
  mutate(district_code = as.numeric(district_code)) %>%
  left_join(trends_pixel %>% select(district_code, ndvi_slope_pixel_relative),
            by = "district_code")

rel_min <- min(c(trends$ndvi_slope_relative,
                 trends_pixel$ndvi_slope_pixel_relative,
                 green_trends_0_3$green_slope_relative), na.rm = TRUE) * 100
rel_max <- max(c(trends$ndvi_slope_relative,
                 trends_pixel$ndvi_slope_pixel_relative,
                 green_trends_0_3$green_slope_relative), na.rm = TRUE) * 100

map_ndvi_rel <- ggplot(map_trends) +
  geom_sf(aes(fill = ndvi_slope_relative * 100), colour = "white", linewidth = 0.3) +
  water_layer() +
  scale_fill_trend(limits = c(rel_min, rel_max),
                   name = "Relative NDVI\nSen's slope\n(% per year)") +
  coord_sf(xlim = c(10.62, 10.95), ylim = c(59.80, 60.01)) +
  labs(title = "Relative change in green space availability in Oslo",
       subtitle = "Approach 1, spatial aggregation first: Landsat NDVI Sen's slope / median NDVI per sub-district 2008-2024") +
  theme_minimal()

ggsave("outputs/maps/trends/a1_trend_rel_map.png", map_ndvi_rel + print_map_legend("Relative NDVI trend (% per year)"),
       width = MAP_W, height = MAP_H, dpi = 300)
cat("Saved to outputs/maps/trends/a1_trend_rel_map.png\n")

map_pixel_rel <- ggplot(map_trends_pixel_rel) +
  geom_sf(aes(fill = ndvi_slope_pixel_relative * 100), colour = "white", linewidth = 0.3) +
  water_layer() +
  scale_fill_trend(limits = c(rel_min, rel_max),
                   name = "Relative NDVI\nSen's slope\n(% per year)") +
  coord_sf(xlim = c(10.62, 10.95), ylim = c(59.80, 60.01)) +
  labs(title = "Relative change in green space availability in Oslo",
       subtitle = "Approach 2, temporal aggregation first: Landsat NDVI Sen's slope / median NDVI per sub-district 2008-2024") +
  theme_minimal()

ggsave("outputs/maps/trends/a2_trend_rel_map.png", map_pixel_rel + print_map_legend("Relative NDVI trend (% per year)"),
       width = MAP_W, height = MAP_H, dpi = 300)
cat("Saved to outputs/maps/trends/a2_trend_rel_map.png\n")


# ─────────────────────────────────────────────
# RELATIVE GREEN AREA TREND MAPS
# ─────────────────────────────────────────────

make_green_map_rel <- function(data, threshold_label, limits = NULL) {
  ggplot(data) +
    geom_sf(aes(fill = green_slope_relative * 100), colour = "white", linewidth = 0.3) +
    water_layer() +
    scale_fill_trend(limits = limits,
                     name = "Relative green area\nSen's slope\n(% per year)") +
    coord_sf(xlim = c(10.62, 10.95), ylim = c(59.80, 60.01)) +
    labs(title = paste("Relative green area trend \u2014 NDVI \u2265",
                       threshold_label),
         subtitle = "Sen's slope / median green area per sub-district 2008-2024") +
    theme_minimal()
}

map_g03_rel <- make_green_map_rel(map_green_0_3, "0.3", limits = c(rel_min, rel_max))
ggsave("outputs/maps/trends/a3_trend_rel_map_0_3.png", map_g03_rel + print_map_legend("Relative green area trend (% per year)"),
       width = MAP_W, height = MAP_H, dpi = 300)

# Green area trends per threshold (how the trends themselves depend on the threshold)
threshold_trend_summary <- imap_dfr(
  list("0.2" = green_trends_0_2, "0.3" = green_trends_0_3, "0.4" = green_trends_0_4,
       "0.5" = green_trends_0_5, "0.6" = green_trends_0_6),
  function(d, thr) tibble(
    threshold          = as.numeric(thr),
    n                  = sum(!is.na(d$green_slope)),
    median_green_ha    = median(d$green_median, na.rm = TRUE),
    n_decreasing       = sum(d$green_slope < 0, na.rm = TRUE),
    n_increasing       = sum(d$green_slope > 0, na.rm = TRUE),
    n_significant      = sum(d$green_pval < 0.05, na.rm = TRUE),
    median_slope_ha    = median(d$green_slope, na.rm = TRUE),
    median_rel_pct     = median(d$green_slope_relative, na.rm = TRUE) * 100
  )
)
write_csv(threshold_trend_summary, "data/processed/threshold_trend_summary.csv")
cat("Saved to data/processed/threshold_trend_summary.csv\n")


if (!is.null(green_area_zones)) {
# ─────────────────────────────────────────────
# GREEN AREA PER CAPITA — FIVE-ZONE ANALYSIS
# NDVI threshold 0.3, 1 km buffer around dissolved zone boundaries
# Source: landsat_green_area_zones_0_3.csv (GEE export, green_area_zones_gee.py)
# ─────────────────────────────────────────────

# Aggregate population to zone level
pop_zone <- population %>%
  mutate(
    code_str = as.character(district_code),
    bydel_nr = if_else(
      nchar(code_str) == 4,
      as.integer(substr(code_str, 1, 2)),  # e.g. 1001 → 10
      as.integer(substr(code_str, 1, 1))   # e.g. 102  → 1
    )
  ) %>%
  left_join(ZONE_MAP, by = "bydel_nr") %>%
  filter(!is.na(zone)) %>%
  group_by(zone, year) %>%
  summarise(population = sum(population, na.rm = TRUE), .groups = "drop")

# Join green area (from GEE zone export) with population
green_per_capita_zone <- green_area_zones %>%
  filter(year <= 2024) %>%
  left_join(pop_zone, by = c("zone", "year")) %>%
  mutate(green_m2_per_capita = (green_area_ha * 10000) / population)

# Green area at start and end from each zone's Sen's slope line, robust to single
# noisy years (consistent with the trend results and the subdistrict figures);
# population is the registered population in the actual years
zone_sen <- green_per_capita_zone %>%
  dplyr::filter(year >= START_YEAR) %>%
  arrange(zone, year) %>%
  group_by(zone) %>%
  summarise(b         = calc_slope(green_area_ha),
            a         = median(green_area_ha - b * year, na.rm = TRUE),
            end_year  = max(year),
            pop_start = population[year == START_YEAR],
            pop_end   = population[year == max(year)],
            .groups = "drop") %>%
  mutate(green_start = a + b * START_YEAR,
         green_end   = a + b * end_year,
         pc_start    = green_start * 10000 / pop_start,
         pc_end      = green_end * 10000 / pop_end)

# ── Zone decomposition table: green area vs population vs per capita trend ──
# Sen's slope as % of zone median per year; MK test on per capita series

zone_rel_slope <- function(x) {
  x <- x[!is.na(x)]
  sens.slope(x)$estimates / median(x) * 100
}

zone_decomp_table <- green_per_capita_zone %>%
  arrange(zone, year) %>%
  group_by(zone) %>%
  summarise(
    green_area_pct_yr = zone_rel_slope(green_area_ha),
    population_pct_yr = zone_rel_slope(population),
    per_capita_pct_yr = zone_rel_slope(green_m2_per_capita),
    per_capita_pval   = mk.test(green_m2_per_capita[!is.na(green_m2_per_capita)])$p.value,
    .groups = "drop"
  ) %>%
  left_join(zone_sen %>% select(zone, m2_per_capita_start = pc_start,
                                m2_per_capita_end = pc_end),
            by = "zone") %>%
  mutate(
    sig = case_when(per_capita_pval < 0.001 ~ "***",
                    per_capita_pval < 0.01  ~ "**",
                    per_capita_pval < 0.05  ~ "*",
                    TRUE ~ ""),
    across(ends_with("_pct_yr"), ~ round(., 2)),
    across(starts_with("m2_"), ~ round(., 0)),
    per_capita_pval = signif(per_capita_pval, 3)
  ) %>%
  arrange(per_capita_pct_yr)

print(zone_decomp_table)

write_csv(zone_decomp_table, "data/processed/zone_decomposition_table.csv")
cat("Saved to data/processed/zone_decomposition_table.csv\n")

# LaTeX table: zones in the usual order, proper minus signs, stars aligned,
# grouped headers so the table fits the text width, centred
zone_num <- function(x, digits = 2) sub("^-", "$-$", formatC(x, format = "f", digits = digits))
zone_decomp_latex <- zone_decomp_table %>%
  mutate(zone = factor(zone, levels = ZONE_LABELS)) %>%
  arrange(zone) %>%
  transmute(
    Zone = as.character(zone),
    ga  = zone_num(green_area_pct_yr),
    pop = zone_num(population_pct_yr),
    pc  = paste0(zone_num(per_capita_pct_yr),
                 ifelse(sig == "", "\\phantom{$^{***}$}",
                        paste0("$^{", sig, "}$\\phantom{$^{", strrep("*", 3 - nchar(sig)), "}$}"))),
    start = gsub(",", "\\,", formatC(m2_per_capita_start, format = "d", big.mark = ","), fixed = TRUE),
    end   = gsub(",", "\\,", formatC(m2_per_capita_end, format = "d", big.mark = ","), fixed = TRUE)
  ) %>%
  knitr::kable(format = "latex", booktabs = TRUE, escape = FALSE, linesep = "",
               align = c("l", rep("r", 5)),
               col.names = c("Zone", "Green area", "Population", "Green area per person",
                             as.character(START_YEAR), "2024"),
               caption.short = paste0("Green area, population and green area per person by city zone, ", START_YEAR, "--2024"),
               caption = paste0("Trends in green area, population and green area per person by city zone, ",
                                START_YEAR, "--2024. Trends are Sen's slopes as a percentage of the zone median, in percent per year. ",
                                "Green area is the area with NDVI of at least 0.3 within each zone and a 1 km buffer around it. ",
                                "Green area per person in ", START_YEAR, " and 2024 is calculated from the fitted Sen's slope line of green area and the registered population in these years. ",
                                "Significance of the trend in green area per person (Mann--Kendall) $^{*}$\\,$p<0.05$, $^{**}$\\,$p<0.01$, $^{***}$\\,$p<0.001$."),
               label = "zone_decomposition") %>%
  kableExtra::add_header_above(c(" " = 1, "Trend (\\% per year)" = 3,
                                 "Green area per person (m$^{2}$)" = 2), escape = FALSE) %>%
  kableExtra::kable_styling(latex_options = "hold_position", font_size = 10)
zone_decomp_latex <- sub("\\begin{tabular}", "\\makebox[\\textwidth][c]{%\n\\begin{tabular}",
                         zone_decomp_latex, fixed = TRUE)
zone_decomp_latex <- sub("\\end{tabular}", "\\end{tabular}}", zone_decomp_latex, fixed = TRUE)

dir.create("outputs/tables", recursive = TRUE, showWarnings = FALSE)
writeLines(zone_decomp_latex, "outputs/tables/zone_decomposition_table.tex")
cat("Saved to outputs/tables/zone_decomposition_table.tex\n")


end_year <- max(green_per_capita_zone$year)

# ── Decomposition: green area vs population vs per capita change ─────────────
zone_decomp <- zone_sen %>%
  transmute(
    zone,
    `Green area`            = (green_end / green_start - 1) * 100,
    `Population`            = (pop_end / pop_start - 1) * 100,
    `Green area per person` = (pc_end / pc_start - 1) * 100
  ) %>%
  pivot_longer(-zone, names_to = "measure", values_to = "change_pct") %>%
  mutate(measure = factor(measure, levels = c("Green area", "Population",
                                              "Green area per person")))

p_zone_decomp <- ggplot(zone_decomp,
                        aes(x = change_pct, y = zone, fill = measure)) +
  geom_col(position = position_dodge(width = 0.75), width = 0.7) +
  geom_vline(xintercept = 0, colour = "grey40") +
  scale_fill_manual(values = c("Green area" = "#01665e",
                               "Population" = "grey60",
                               "Green area per person" = "#8c510a"),
                    name = NULL) +
  labs(title = "Why green space per person declines",
       subtitle = paste0("Change ", START_YEAR, "\u2013", end_year,
                         " by city zone. NDVI \u2265 0.3, 1 km buffer."),
       x = "Change (%)", y = NULL) +
  theme_minimal(base_size = 11) +
  theme(legend.position = "bottom", panel.grid.minor = element_blank())

ggsave("outputs/zones/per_capita_decomposition.png", p_zone_decomp,
       width = 8, height = 5, dpi = 300, bg = "white")
cat("Saved to outputs/zones/per_capita_decomposition.png\n")

# ── Subdistrict level: green area per capita at start and end, and its components ──
# Green area at start and end is taken from each subdistrict's Sen's slope line
# (robust to single noisy years, consistent with the trend results); population
# is the registered population in the actual years.
# Green area is within the 1 km buffer, population within the subdistrict itself,
# so the values are higher than the green space residents have inside their subdistrict.
pc_end_year <- 2024

pc_sen <- green_area_0_3 %>%
  mutate(district_code = as.numeric(district_code)) %>%
  dplyr::filter(year >= START_YEAR, year <= pc_end_year) %>%
  inner_join(green_trends_0_3 %>%
               transmute(district_code = as.numeric(district_code), b = green_slope),
             by = "district_code") %>%
  group_by(district_code, district_name) %>%
  summarise(a = median(green_area_ha - b * year), b = first(b), .groups = "drop") %>%
  mutate(green_start = a + b * START_YEAR,
         green_end   = a + b * pc_end_year)

pc_pop <- population %>%
  mutate(district_code = as.numeric(district_code)) %>%
  dplyr::filter(year %in% c(START_YEAR, pc_end_year)) %>%
  mutate(period = ifelse(year == START_YEAR, "pop_start", "pop_end")) %>%
  select(district_code, period, population) %>%
  pivot_wider(names_from = period, values_from = population)

pc_sub <- pc_sen %>%
  inner_join(pc_pop, by = "district_code") %>%
  mutate(pc_start   = green_start * 1e4 / pop_start,
         pc_end     = green_end * 1e4 / pop_end,
         green_ratio = green_end / green_start,
         pop_ratio   = pop_end / pop_start,
         pc_ratio    = pc_end / pc_start,
         bydel_nr    = district_code %/% 100) %>%
  left_join(ZONE_MAP, by = "bydel_nr") %>%
  mutate(zone = factor(coalesce(zone, "Sentrum (no zone)"),
                       levels = c(ZONE_LABELS, "Sentrum (no zone)")),
         name_ord = reorder(district_name, pc_end))

write_csv(pc_sub %>% select(district_code, district_name, zone, green_start, green_end,
                            pop_start, pop_end, pc_start, pc_end, green_ratio, pop_ratio, pc_ratio),
          "data/processed/per_capita_subdistricts.csv")
cat("Per capita decreasing in", sum(pc_sub$pc_ratio < 1), "of", nrow(pc_sub), "subdistricts\n")

# Change in green area, population and green area per capita per subdistrict,
# grouped by zone. Population axis cut at +150 %; larger values are marked
# with their value.
pc_cap <- 150
pc_change <- pc_sub %>%
  transmute(name_ord, zone,
            `Green area`            = (green_ratio - 1) * 100,
            `Population`            = (pop_ratio - 1) * 100,
            `Green area per person` = (pc_ratio - 1) * 100) %>%
  pivot_longer(c(`Green area`, `Population`, `Green area per person`),
               names_to = "measure", values_to = "change") %>%
  mutate(measure  = factor(measure, levels = c("Green area", "Population",
                                               "Green area per person")),
         capped   = measure == "Population" & change > pc_cap,
         change_p = ifelse(capped, pc_cap, change))

p_pc_change <- ggplot(pc_change, aes(y = name_ord)) +
  geom_vline(xintercept = 0, colour = "grey40", linewidth = 0.3) +
  geom_col(aes(x = change_p, fill = measure), width = 0.7, orientation = "y") +
  geom_text(data = dplyr::filter(pc_change, capped),
            aes(x = change_p, label = sprintf("%+.0f%% →", change)),
            hjust = 1.05, size = 1.9, colour = "white", fontface = "bold") +
  scale_fill_manual(values = c("Green area" = "#01665e", "Population" = "grey60",
                               "Green area per person" = "#8c510a"), guide = "none") +
  scale_x_continuous(labels = function(x) ifelse(x == 0, "0%", sprintf("%+.0f%%", x)),
                     expand = expansion(mult = c(0.05, 0.08))) +
  facet_grid(zone ~ measure, scales = "free", space = "free_y",
             labeller = labeller(zone = function(z) sub(" (no zone)", "", z, fixed = TRUE))) +
  labs(x = paste0("Change ", START_YEAR, "–", pc_end_year), y = NULL) +
  theme_minimal(base_size = 7) +
  theme(strip.text.y = element_text(angle = 0, hjust = 0, face = "bold", size = 7),
        strip.text.x = element_text(face = "bold", size = 7.5),
        strip.clip = "off",
        axis.text.y = element_text(size = 5.5),
        axis.text.x = element_text(size = 6),
        panel.grid.minor = element_blank(),
        panel.grid.major.y = element_blank(),
        panel.spacing.y = unit(3, "pt"),
        panel.spacing.x = unit(8, "pt"))

ggsave("outputs/per_capita/per_capita_change_subdistricts.png", p_pc_change,
       width = 6.3, height = 9.3, dpi = 300, bg = "white")
cat("Saved to outputs/per_capita/per_capita_change_subdistricts.png\n")

} # end zone analysis


# ─────────────────────────────────────────────
# COMPREHENSIVE CORRELATION SUMMARY TABLE
# Green space trend vs socio-economic variables
# Rows: all green space measures
# Columns: population trend, income trend, population density, income baseline
# ─────────────────────────────────────────────

get_cor <- function(x, y, method = "pearson") {
  test <- cor.test(x, y, method = method, exact = FALSE)
  tibble(r = unname(test$estimate), pval = test$p.value)
}

# "-0.260 (p=0.010)*": always three decimals, so the numbers line up in tables
fmt_cor <- function(r, p) {
  paste0(sprintf("%.3f", r), " (",
         ifelse(p < 0.001, "p<0.001", sprintf("p=%.3f", p)), ")",
         ifelse(p < 0.05, "*", ""))
}

# All measures joined to predictors by district_code
# to ensure correct row alignment
pred_base <- trends %>%
  select(district_code, pop_slope_rel, income_slope_rel, pop_density, income_baseline)

measures_data <- list(
  list(label = paste0(APPROACH_1, ", absolute"),
       data = trends %>% select(district_code, y = ndvi_slope) %>%
         left_join(pred_base, by = "district_code")),
  list(label = paste0(APPROACH_1, ", relative"),
       data = trends %>% select(district_code, y = ndvi_slope_relative) %>%
         left_join(pred_base, by = "district_code")),
  list(label = paste0(APPROACH_2, ", absolute"),
       data = trends_pixel %>% select(district_code, y = ndvi_slope_pixel) %>%
         left_join(pred_base, by = "district_code")),
  list(label = paste0(APPROACH_2, ", relative"),
       data = trends_pixel %>% select(district_code, y = ndvi_slope_pixel_relative) %>%
         left_join(pred_base, by = "district_code")),
  list(label = "Approach 3: NDVI threshold 0.3, absolute",
       data = green_trends_0_3 %>% select(district_code, y = green_slope) %>%
         left_join(pred_base, by = "district_code")),
  list(label = "Approach 3: NDVI threshold 0.3, relative",
       data = green_trends_0_3 %>% select(district_code, y = green_slope_relative) %>%
         left_join(pred_base, by = "district_code"))
)

predictors_labels <- c("Population trend", "Income trend", "Population density", "Income baseline")
predictors_cols <- c("pop_slope_rel", "income_slope_rel", "pop_density", "income_baseline")

cor_table <- function(method) {
  map_dfr(measures_data, function(m) {
    map_dfr(seq_along(predictors_labels), function(i) {
      cor_result <- get_cor(m$data[[predictors_cols[i]]], m$data$y, method)
      tibble(
        measure = m$label,
        predictor = predictors_labels[i],
        result = fmt_cor(cor_result$r, cor_result$pval)
      )
    })
  }) %>%
    pivot_wider(names_from = predictor, values_from = result)
}

# Pearson (main) and Spearman rank correlation (robustness check: density and
# population trend are skewed, a few extreme subdistricts can drive Pearson r)
cor_summary_0_3          <- cor_table("pearson")
cor_summary_spearman_0_3 <- cor_table("spearman")
write_csv(cor_summary_0_3,          "data/processed/correlation_summary_0_3.csv")
write_csv(cor_summary_spearman_0_3, "data/processed/correlation_summary_spearman_0_3.csv")

# ── Correlations within the inner and the outer city, threshold 0.3 ──
# Relative trends of approaches 1 and 3. Sentrum has no zone and is left out.
within_measures <- list(
  list(approach = "Approach 1",
       data = trends %>% select(district_code, y = ndvi_slope_relative)),
  list(approach = "Approach 3",
       data = green_trends_0_3 %>% select(district_code, y = green_slope_relative))
)
within_vars <- c(pop_density = "Population density", pop_slope_rel = "Population growth",
                 income_baseline = "Income level", income_slope_rel = "Income growth")

cor_within <- map_dfr(within_measures, function(m) {
  d <- m$data %>%
    left_join(pred_base, by = "district_code") %>%
    mutate(bydel_nr = as.numeric(district_code) %/% 100) %>%
    left_join(ZONE_MAP, by = "bydel_nr") %>%
    dplyr::filter(!is.na(zone)) %>%
    mutate(part = ifelse(str_starts(zone, "Inner"), "Inner city", "Outer city"))
  map_dfr(c("Inner city", "Outer city"), function(pt) {
    dp <- d %>% dplyr::filter(part == pt)
    map_dfr(names(within_vars), function(v) {
      pe <- get_cor(dp[[v]], dp$y, "pearson")
      sp <- get_cor(dp[[v]], dp$y, "spearman")
      tibble(part = pt, approach = m$approach, variable = within_vars[[v]],
             r = pe$r, r_p = pe$pval, rho = sp$r, rho_p = sp$pval,
             n = sum(!is.na(dp[[v]]) & !is.na(dp$y)))
    })
  })
})
write_csv(cor_within, "data/processed/correlation_within_0_3.csv")
cat("Saved to data/processed/correlation_within_0_3.csv\n")


# ─────────────────────────────────────────────
# TREND VS GREENNESS LEVEL
# Is the trend related to how green a sub-district already is?
# Approaches 1-2: trend vs median NDVI; approach 3: trend vs median green area.
# Absolute and relative trend, Pearson r and Spearman rho.
# ─────────────────────────────────────────────

level_cor <- function(approach, trend_type, level_label, level, trend) {
  pe <- cor.test(level, trend, method = "pearson")
  sp <- suppressWarnings(cor.test(level, trend, method = "spearman", exact = FALSE))
  n_obs <- sum(complete.cases(level, trend))
  tibble(
    approach   = approach,
    trend      = trend_type,
    level      = level_label,
    n          = n_obs,
    pearson_r  = round(unname(pe$estimate), 3),
    pearson_p  = signif(pe$p.value, 3),
    spearman_rho = round(unname(sp$estimate), 3),
    spearman_p = signif(sp$p.value, 3)
  )
}

trend_level_cor <- bind_rows(
  level_cor(APPROACH_1, "absolute", "median NDVI",
            trends$ndvi_median, trends$ndvi_slope),
  level_cor(APPROACH_1, "relative", "median NDVI",
            trends$ndvi_median, trends$ndvi_slope_relative),
  level_cor(APPROACH_2, "absolute", "median NDVI",
            trends_pixel$ndvi_median_pixel, trends_pixel$ndvi_slope_pixel),
  level_cor(APPROACH_2, "relative", "median NDVI",
            trends_pixel$ndvi_median_pixel, trends_pixel$ndvi_slope_pixel_relative),
  level_cor(APPROACH_3, "absolute", "median green area (ha)",
            green_trends_0_3$green_median, green_trends_0_3$green_slope),
  level_cor(APPROACH_3, "relative", "median green area (ha)",
            green_trends_0_3$green_median, green_trends_0_3$green_slope_relative)
)

write_csv(trend_level_cor, "data/processed/trend_vs_level_correlation.csv")
cat("Saved to data/processed/trend_vs_level_correlation.csv\n")


# ─────────────────────────────────────────────
# AGREEMENT BETWEEN APPROACHES
# Correlation of the trend estimates across sub-districts
# ─────────────────────────────────────────────

agree_data <- trends %>%
  select(district_code, a1_abs = ndvi_slope, a1_rel = ndvi_slope_relative) %>%
  left_join(trends_pixel %>%
              select(district_code, a2_abs = ndvi_slope_pixel,
                     a2_rel = ndvi_slope_pixel_relative),
            by = "district_code") %>%
  left_join(green_trends_0_3 %>%
              select(district_code, a3_abs = green_slope,
                     a3_rel = green_slope_relative),
            by = "district_code")

agree_cor <- function(x_lab, y_lab, trend_type, x, y) {
  pe <- cor.test(x, y, method = "pearson")
  sp <- suppressWarnings(cor.test(x, y, method = "spearman", exact = FALSE))
  n_obs <- sum(complete.cases(x, y))
  tibble(approach_x = x_lab, approach_y = y_lab, trend = trend_type, n = n_obs,
         pearson_r = round(unname(pe$estimate), 3), pearson_p = signif(pe$p.value, 3),
         spearman_rho = round(unname(sp$estimate), 3), spearman_p = signif(sp$p.value, 3))
}

approach_agreement <- bind_rows(
  agree_cor(APPROACH_1, APPROACH_2, "absolute", agree_data$a1_abs, agree_data$a2_abs),
  agree_cor(APPROACH_1, APPROACH_2, "relative", agree_data$a1_rel, agree_data$a2_rel),
  agree_cor(APPROACH_1, APPROACH_3, "absolute", agree_data$a1_abs, agree_data$a3_abs),
  agree_cor(APPROACH_1, APPROACH_3, "relative", agree_data$a1_rel, agree_data$a3_rel),
  agree_cor(APPROACH_2, APPROACH_3, "absolute", agree_data$a2_abs, agree_data$a3_abs),
  agree_cor(APPROACH_2, APPROACH_3, "relative", agree_data$a2_rel, agree_data$a3_rel)
)
write_csv(approach_agreement, "data/processed/approach_agreement.csv")
cat("Saved to data/processed/approach_agreement.csv\n")


# ─────────────────────────────────────────────
# PER-SUBDISTRICT TABLE
# Trends of all three approaches + levels and predictors, one row per sub-district
# Relative trends in % per year
# ─────────────────────────────────────────────

subdistrict_table <- trends %>%
  transmute(
    district_code, district_name,
    a1_slope = ndvi_slope, a1_p = ndvi_pval, a1_rel_pct = ndvi_slope_relative * 100,
    ndvi_median,
    pop_density, income_baseline, pop_slope, income_slope,
    pop_slope_rel, income_slope_rel
  ) %>%
  left_join(trends_pixel %>%
              transmute(district_code, a2_slope = ndvi_slope_pixel,
                        a2_rel_pct = ndvi_slope_pixel_relative * 100),
            by = "district_code") %>%
  left_join(green_trends_0_3 %>%
              transmute(district_code, a3_slope_ha = green_slope, a3_p = green_pval,
                        a3_rel_pct = green_slope_relative * 100,
                        green_median_ha = green_median),
            by = "district_code") %>%
  mutate(
    code_str = as.character(district_code),
    bydel_nr = if_else(nchar(code_str) == 4,
                       as.integer(substr(code_str, 1, 2)),
                       as.integer(substr(code_str, 1, 1)))
  ) %>%
  left_join(ZONE_MAP, by = "bydel_nr") %>%
  select(district_code, district_name, bydel_nr, zone,
         a1_slope, a1_p, a1_rel_pct, a2_slope, a2_rel_pct,
         a3_slope_ha, a3_p, a3_rel_pct,
         ndvi_median, green_median_ha,
         pop_density, income_baseline, pop_slope, income_slope,
         pop_slope_rel, income_slope_rel) %>%
  arrange(district_code)

write_csv(subdistrict_table, "data/processed/subdistrict_trends_table.csv")
cat("Saved to data/processed/subdistrict_trends_table.csv\n")

# LaTeX version for the appendix (longtable, 97 rows)
# Helpers: fixed decimals without "-0.0000", and a significance star that keeps
# columns aligned (invisible star where p >= 0.05)
fmt  <- function(x, d) sub("^-", "$-$", sub("^-(0\\.0+)$", "\\1", sprintf(paste0("%.", d, "f"), x)))
star <- function(p) ifelse(!is.na(p) & p < 0.05, "$^{*}$", "\\phantom{$^{*}$}")

# Zones as group rows instead of a column
zone_bilingual <- paste0(unname(ZONE_EN), " (", names(ZONE_EN), ")")
zone_levels <- c(zone_bilingual, "Sentrum (not assigned to a zone)")

subdistrict_latex_data <- subdistrict_table %>%
  mutate(zone_lab = factor(ifelse(is.na(zone), zone_levels[6],
                                  zone_bilingual[match(zone, ZONE_EN)]),
                           levels = zone_levels)) %>%
  arrange(zone_lab, district_code)

idx <- table(subdistrict_latex_data$zone_lab)   # rows per zone, in table order

subdistrict_latex <- subdistrict_latex_data %>%
  transmute(
    Code = district_code,
    Subdistrict = district_name,
    `A1 abs.`          = paste0(fmt(a1_slope, 4), star(a1_p)),
    `A1 rel. (\\%/yr)` = fmt(a1_rel_pct, 2),
    `A2 abs.`          = fmt(a2_slope, 4),
    `A2 rel. (\\%/yr)` = fmt(a2_rel_pct, 2),
    `A3 abs. (ha)`     = paste0(fmt(a3_slope_ha, 2), star(a3_p)),
    `A3 rel. (\\%/yr)` = fmt(a3_rel_pct, 2)
  ) %>%
  knitr::kable(format = "latex", booktabs = TRUE, longtable = TRUE, escape = FALSE,
               linesep = "",
               align = c("l", "l", rep("r", 6)),
               caption.short = paste0("Trends in green space per subdistrict, ", START_YEAR, "--2024"),
               caption = paste0(
                 "Trends in green space per subdistrict, ", START_YEAR, "--2024 (Sen's slope). ",
                 "A1, A2 and A3 refer to approaches 1, 2 and 3. ",
                 "The absolute trend (abs.) is the change per year in NDVI units (A1, A2) or in hectares of green area (A3, NDVI $\\geq$ 0.3). ",
                 "The relative trend (rel.) is the absolute trend as a percentage of the subdistrict's level, per year. ",
                 "The level is the median of the annual subdistrict NDVI values (A1), the median pixel NDVI (A2, using the median of the pixel slopes) and the median annual green area (A3). ",
                 "$^{*}$ $p < 0.05$ (Mann--Kendall test). Approach 2 has no significance test."),
               label = "subdistrict_trends") %>%
  kableExtra::pack_rows(index = idx) %>%
  kableExtra::kable_styling(latex_options = "repeat_header", font_size = 8)

dir.create("outputs/tables", recursive = TRUE, showWarnings = FALSE)
writeLines(subdistrict_latex, "outputs/tables/subdistrict_trends_table.tex")
cat("Saved to outputs/tables/subdistrict_trends_table.tex\n")

# ── Green area per person by subdistrict (appendix, longtable, 97 rows) ──
# Same grouping and order as the subdistrict trends table. Values behind the
# per person figure for subdistricts, start and end from the Sen's slope line.
pct_chg <- function(ratio) sub("^-", "$-$", sub("^-0$", "0", sprintf("%.0f", (ratio - 1) * 100)))
m2_fmt  <- function(x) gsub(",", "\\,", formatC(round(x), format = "d", big.mark = ","), fixed = TRUE)

pc_sub_latex_data <- pc_sub %>%
  mutate(zone_chr = as.character(zone),
         zone_lab = factor(ifelse(zone_chr == "Sentrum (no zone)", zone_levels[6],
                                  zone_bilingual[match(zone_chr, ZONE_EN)]),
                           levels = zone_levels)) %>%
  arrange(zone_lab, district_code)

idx_pc <- table(pc_sub_latex_data$zone_lab)

pc_sub_latex <- pc_sub_latex_data %>%
  transmute(
    Code = district_code,
    Subdistrict = district_name,
    ga  = pct_chg(green_ratio),
    pop = pct_chg(pop_ratio),
    pc_start_m2 = m2_fmt(pc_start),
    pc_end_m2   = m2_fmt(pc_end),
    pc  = pct_chg(pc_ratio)
  ) %>%
  knitr::kable(format = "latex", booktabs = TRUE, longtable = TRUE, escape = FALSE,
               linesep = "",
               align = c("l", "l", rep("r", 5)),
               col.names = c("Code", "Subdistrict", "Green area", "Population",
                             paste0(START_YEAR, " (m$^{2}$)"), "2024 (m$^{2}$)", "Change (\\%)"),
               caption.short = paste0("Green area, population and green area per person by subdistrict, ", START_YEAR, "--2024"),
               caption = paste0(
                 "Change in green area and population, and green area per person, by subdistrict, ", START_YEAR, "--2024. ",
                 "Green area is the area with NDVI of at least 0.3 within each subdistrict and a 1 km buffer around it, ",
                 "with the values for ", START_YEAR, " and 2024 read from the fitted Sen's slope line. ",
                 "Population is the registered population of the subdistrict itself in ", START_YEAR, " and 2024. ",
                 "As the buffers of neighbouring subdistricts overlap, the values per person are suited to comparing subdistricts ",
                 "rather than to measuring the green space available to each resident (Section~\\ref{sec:per_capita}). ",
                 "The same changes are shown in Figure~\\ref{fig:pc_change_subdistricts}."),
               label = "pc_subdistricts") %>%
  kableExtra::add_header_above(c(" " = 2, "Change (\\%)" = 2,
                                 "Green area per person" = 3), escape = FALSE) %>%
  kableExtra::pack_rows(index = idx_pc) %>%
  kableExtra::kable_styling(latex_options = "repeat_header", font_size = 8)

writeLines(pc_sub_latex, "outputs/tables/per_capita_subdistricts_table.tex")
cat("Saved to outputs/tables/per_capita_subdistricts_table.tex\n")


# ─────────────────────────────────────────────
# SCATTER PLOTS — relative green space trends vs population and income
# ─────────────────────────────────────────────

# Prepare data for each green space measure
scatter_ndvi_district <- trends %>%
  select(district_code, district_name,
         green_space = ndvi_slope_relative,
         pop_slope_rel, income_slope_rel, pop_density, income_baseline)

scatter_ndvi_pixel <- trends_pixel %>%
  left_join(trends %>% select(district_code, income_baseline),
            by = "district_code") %>%
  select(district_code, district_name,
         green_space = ndvi_slope_pixel_relative,
         pop_slope_rel, income_slope_rel, pop_density, income_baseline)

scatter_green_0_3 <- green_trends_0_3 %>%
  select(district_code, district_name,
         green_space = green_slope_relative,
         pop_slope_rel, income_slope_rel, pop_density, income_baseline)

# ─────────────────────────────────────────────
# POPULATION SCATTER FIGURE (main text)
# Rows: approaches 1-3 (relative trend, % per year)
# Columns: population density | population trend
# Saved at print size (text width) so the text stays readable in the thesis
# ─────────────────────────────────────────────

pop_zone_colors <- c(zone_colors, "Sentrum (no zone)" = "grey55")

pop_scatter_panel <- function(data, x_col, x_label, col_title, row_title,
                              top_row, bottom_row, n_labels = 3) {
  d <- data %>%
    mutate(x = .data[[x_col]], y = green_space * 100,
           bydel_nr = as.numeric(district_code) %/% 100) %>%
    left_join(ZONE_MAP, by = "bydel_nr") %>%
    mutate(zone = factor(coalesce(zone, "Sentrum (no zone)"),
                         levels = names(pop_zone_colors))) %>%
    dplyr::filter(!is.na(x), !is.na(y))

  pe <- cor.test(d$x, d$y, method = "pearson")
  sp <- suppressWarnings(cor.test(d$x, d$y, method = "spearman", exact = FALSE))
  fmt_p_txt <- function(p) ifelse(p < 0.001, "p < 0.001", sprintf("p = %.3f", p))
  stats <- sprintf("r = %.2f (%s), ρ = %.2f (%s)",
                   unname(pe$estimate), fmt_p_txt(pe$p.value),
                   unname(sp$estimate), fmt_p_txt(sp$p.value))

  # Named: the n strongest declines, the n strongest increases and the n highest
  # predictor values
  lab_idx <- unique(c(order(d$y)[1:n_labels], order(-d$y)[1:n_labels],
                      order(-d$x)[1:n_labels]))
  d$label <- NA_character_
  d$label[lab_idx] <- d$district_name[lab_idx]

  ggplot(d, aes(x = x, y = y)) +
    geom_hline(yintercept = 0, linetype = "dashed", colour = "grey50", linewidth = 0.3) +
    geom_smooth(method = "lm", se = TRUE, colour = "grey15", fill = "grey85",
                linewidth = 0.5, formula = y ~ x) +
    geom_point(aes(colour = zone), alpha = 0.85, size = 1.2) +
    geom_text_repel(aes(label = label), size = 2.3, colour = "grey20",
                    min.segment.length = 0, segment.size = 0.2,
                    box.padding = 0.25, max.overlaps = Inf, na.rm = TRUE,
                    seed = 1) +
    scale_x_continuous(labels = scales::label_comma()) +
    scale_colour_manual(values = pop_zone_colors, name = NULL, drop = FALSE) +
    labs(title = if (top_row) col_title else NULL,
         subtitle = stats,
         x = if (bottom_row) x_label else NULL,
         y = paste0(row_title, "\nRelative trend (% per year)")) +
    theme_minimal(base_size = 8) +
    theme(plot.title = element_text(size = 9, face = "bold", hjust = 0.5),
          plot.subtitle = element_text(size = 7, colour = "grey25"),
          axis.title = element_text(size = 7.5),
          axis.text = element_text(size = 6.5),
          panel.grid.minor = element_blank())
}

pop_rows <- list(
  list(data = scatter_ndvi_district, title = APPROACH_1_SHORT),
  list(data = scatter_ndvi_pixel,    title = APPROACH_2_SHORT),
  list(data = scatter_green_0_3,     title = APPROACH_3_SHORT)
)

# Builds a two-column scatter figure (left and right predictor) for a set of
# approaches (rows) and saves it at text width
save_scatter_pair <- function(rows, left, right, out, height) {
  n <- length(rows)
  panels <- list()
  for (i in seq_along(rows)) {
    panels <- c(panels, list(
      pop_scatter_panel(rows[[i]]$data, left$col, left$axis, left$title,
                        rows[[i]]$title, top_row = i == 1, bottom_row = i == n),
      pop_scatter_panel(rows[[i]]$data, right$col, right$axis, right$title,
                        rows[[i]]$title, top_row = i == 1, bottom_row = i == n)
    ))
  }
  fig <- wrap_plots(panels, ncol = 2) +
    plot_layout(guides = "collect") &
    theme(legend.position = "bottom", legend.text = element_text(size = 7.5)) &
    guides(colour = guide_legend(nrow = 2, override.aes = list(size = 2)))
  ggsave(out, fig, width = 6.3, height = height, dpi = 300)
  cat("Saved to", out, "\n")
}

sc_density <- list(col = "pop_density", axis = "Population density (people/km²)",
                   title = "Population density")
sc_pop     <- list(col = "pop_slope_rel", axis = "Population growth (% per year)",
                   title = "Population growth")
sc_income  <- list(col = "income_baseline",
                   axis = paste0("Average income ", START_YEAR, " (NOK)"),
                   title = paste("Income in", START_YEAR))
sc_inc_gr  <- list(col = "income_slope_rel", axis = "Income growth (% per year)",
                   title = "Income growth")

# Main text: approaches 1 and 3
save_scatter_pair(pop_rows[c(1, 3)], sc_density, sc_pop,
                  "outputs/scatter/relative/scatter_rel_population_main.png", 6.2)
save_scatter_pair(pop_rows[c(1, 3)], sc_income, sc_inc_gr,
                  "outputs/scatter/relative/scatter_rel_income_main.png", 6.2)

# Appendix: approaches 1-3
save_scatter_pair(pop_rows, sc_density, sc_pop,
                  "outputs/scatter/relative/scatter_rel_population.png", 8.8)
save_scatter_pair(pop_rows, sc_income, sc_inc_gr,
                  "outputs/scatter/relative/scatter_rel_income.png", 8.8)


# ─────────────────────────────────────────────
# BIVARIATE MAPS AT PRINT SIZE (thesis figures)
# Main text: population density and income in START_YEAR, approaches 1 and 3
# Appendix: population and income variables, approaches 1-3
# Classes: above / below the median of each variable (2 × 2)
# Marka (no data) in light grey
# ─────────────────────────────────────────────

BI_PAL <- biscale::bi_pal(pal = "DkViolet", dim = 2, preview = FALSE)

bi_print_map <- function(data, x_col, title) {
  d <- data %>%
    transmute(district_code = as.numeric(district_code),
              bi_x = .data[[x_col]], bi_y = green_space) %>%
    dplyr::filter(!is.na(bi_x), !is.na(bi_y)) %>%
    mutate(bi_class = paste0(ifelse(bi_x > median(bi_x), 2, 1), "-",
                             ifelse(bi_y > median(bi_y), 2, 1)))

  map_data <- boundaries %>%
    mutate(district_code = as.numeric(district_code)) %>%
    left_join(d, by = "district_code")

  ggplot(map_data) +
    geom_sf(aes(fill = bi_class), colour = "white", linewidth = 0.15) +
    water_layer() +
    scale_fill_manual(values = BI_PAL, na.value = "grey92", guide = "none") +
    coord_sf(xlim = c(10.62, 10.95), ylim = c(59.80, 60.01), expand = FALSE) +
    labs(title = title) +
    theme_void(base_size = 8) +
    theme(plot.title = element_text(size = 8.5, face = "bold", hjust = 0.5,
                                    margin = margin(b = 3)))
}

bi_print_legend <- function(x_label) {
  leg <- expand.grid(x = 1:2, y = 1:2) %>%
    mutate(bi_class = paste0(x, "-", y))
  ggplot(leg, aes(x = x, y = y, fill = bi_class)) +
    geom_tile(colour = "white", linewidth = 0.8) +
    scale_fill_manual(values = BI_PAL, guide = "none") +
    scale_x_continuous(breaks = 1:2, labels = c("Below\nmedian", "Above\nmedian"),
                       expand = c(0, 0)) +
    scale_y_continuous(breaks = 1:2, labels = c("Below\nmedian", "Above\nmedian"),
                       expand = c(0, 0)) +
    labs(x = x_label, y = "Relative green\nspace trend") +
    coord_fixed() +
    theme_minimal(base_size = 7) +
    theme(panel.grid = element_blank(),
          axis.title = element_text(size = 7),
          axis.text = element_text(size = 6.5, colour = "grey20"))
}

bi_print_rows <- list(
  list(data = scatter_ndvi_district, title = APPROACH_1_SHORT),
  list(data = scatter_ndvi_pixel,    title = APPROACH_2_SHORT),
  list(data = scatter_green_0_3,     title = APPROACH_3_SHORT)
)

bi_print_predictors <- list(
  list(col = "pop_density",     label = "Population density", file = "pop_density"),
  list(col = "pop_slope_rel",       label = "Population growth",   file = "pop_slope"),
  list(col = "income_baseline", label = paste("Income in", START_YEAR), file = "income_baseline"),
  list(col = "income_slope_rel",    label = "Income growth",       file = "income_slope")
)

# Main text: population density and income in START_YEAR (rows),
# approaches 1 and 3 (columns), one legend per row
bi_main_label <- function(label) {
  ggplot() +
    annotate("text", x = 0, y = 0, label = label, angle = 90,
             size = 2.9, fontface = "bold") +
    theme_void()
}

bi_main_vars <- list(
  list(col = "pop_density",     label = "Population density"),
  list(col = "income_baseline", label = paste("Income in", START_YEAR))
)

bi_main_panels <- list()
for (k in seq_along(bi_main_vars)) {
  v <- bi_main_vars[[k]]
  bi_main_panels <- c(bi_main_panels, list(
    bi_main_label(v$label),
    bi_print_map(bi_print_rows[[1]]$data, v$col,
                 if (k == 1) bi_print_rows[[1]]$title else NULL),
    bi_print_map(bi_print_rows[[3]]$data, v$col,
                 if (k == 1) bi_print_rows[[3]]$title else NULL),
    bi_print_legend(v$label)
  ))
}

bi_main <- wrap_plots(bi_main_panels, ncol = 4, widths = c(0.1, 1, 1, 0.45))
ggsave("outputs/maps/socioeconomic/bivariate_main_density_income.png", bi_main,
       width = 6.3, height = 7.4, dpi = 300)
cat("Saved to outputs/maps/socioeconomic/bivariate_main_density_income.png\n")

# Appendix, all predictors in one figure: rows = predictors, columns = approaches
bi_row_label <- function(label) {
  ggplot() +
    annotate("text", x = 0, y = 0, label = label, angle = 90,
             size = 3, fontface = "bold") +
    theme_void()
}

# Two appendix figures, population variables and income variables, so the maps
# stay readable at text width. Rows = variables, columns = approaches 1-3
save_bi_appendix <- function(preds, legend_label, out) {
  panels <- list()
  for (k in seq_along(preds)) {
    pred <- preds[[k]]
    panels <- c(panels, list(bi_row_label(pred$label)),
                lapply(bi_print_rows, function(r)
                  bi_print_map(r$data, pred$col, if (k == 1) r$title else NULL)))
  }
  grid <- wrap_plots(panels, ncol = 4, widths = c(0.12, 1, 1, 1))
  fig <- grid /
    (plot_spacer() | bi_print_legend(legend_label) | plot_spacer()) +
    plot_layout(heights = c(2, 0.42))
  ggsave(out, fig, width = 6.3, height = 5.6, dpi = 300)
  cat("Saved to", out, "\n")
}

save_bi_appendix(bi_print_predictors[1:2], "Population variable (row)",
                 "outputs/maps/socioeconomic/bivariate_appendix_population.png")
save_bi_appendix(bi_print_predictors[3:4], "Income variable (row)",
                 "outputs/maps/socioeconomic/bivariate_appendix_income.png")

