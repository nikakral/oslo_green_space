# ─────────────────────────────────────────────────────────────────────────────
# Sensitivity test: start year of the green space trends (Landsat, same method)
#
# Recalculates the trends of approach 1 (median NDVI) and approach 3 (green
# area, NDVI >= 0.3) with the same Landsat data and method as analysis.R, but
# for 2013-2024 instead of 2008-2024, and correlates them with the
# socio-economic variables.
#
# Approach 2 is not included, as its pixel-level trends are calculated in GEE
# over the full period.
#
# Two versions of the socio-economic variables are used:
#   "main"   = as in analysis.R (income in 2008, growth 2008-2024)
#   "period" = matched to the trend period (income in 2013, growth 2013-2024)
# Population density is the 2024 population per km2 residential land in both.
#
# For comparison, the full-period (2008) correlations are also calculated;
# they should reproduce Table 3 for approaches 1 and 3.
#
# Output: outputs/sensitivity/landsat_start_year_correlations.csv
# Does not change any other script or output.
# ─────────────────────────────────────────────────────────────────────────────

library(tidyverse)
library(trend)

EXCLUDE_DISTRICTS <- c(1701, 1702)
END_YEAR <- 2024
DENSITY_YEAR <- 2024

ZONE_MAP <- tribble(
  ~bydel_nr, ~zone,
  1, "Inner city east", 2, "Inner city east", 3, "Inner city east",
  4, "Inner city west", 5, "Inner city west",
  6, "Outer city west", 7, "Outer city west", 8, "Outer city west",
  9, "Outer city east", 10, "Outer city east", 11, "Outer city east",
  12, "Outer city east",
  13, "Outer city south", 14, "Outer city south", 15, "Outer city south"
)

calc_slope <- function(y) {
  y <- y[!is.na(y)]
  if (length(y) < 3) return(NA_real_)
  unname(sens.slope(y)$estimates)
}

# ── Data (same files as analysis.R) ─────────────────────────────────────────
ndvi <- read_csv("data/processed/ndvi_subdistrict.csv", show_col_types = FALSE) %>%
  filter(!district_code %in% EXCLUDE_DISTRICTS)
green <- read_csv("data/processed/green_area_0_3.csv", show_col_types = FALSE) %>%
  filter(!district_code %in% EXCLUDE_DISTRICTS)
income <- read_csv("data/processed/income.csv", show_col_types = FALSE) %>%
  filter(!district_code %in% EXCLUDE_DISTRICTS)
population <- read_csv("data/processed/population.csv", show_col_types = FALSE) %>%
  filter(!district_code %in% EXCLUDE_DISTRICTS)
residential <- read_csv("data/processed/residential_area.csv", show_col_types = FALSE) %>%
  select(district_code, residential_km2)

# Subdistricts used in the main analysis (those with income data)
districts <- income %>% filter(!is.na(income_nok)) %>% distinct(district_code)

# ── Green space trends for a given start year ───────────────────────────────
green_trends <- function(start) {
  a1 <- ndvi %>%
    filter(year >= start, year <= END_YEAR, !is.na(ndvi)) %>%
    semi_join(districts, by = "district_code") %>%
    group_by(district_code) %>%
    arrange(year, .by_group = TRUE) %>%
    summarise(slope = calc_slope(ndvi), level = median(ndvi), .groups = "drop") %>%
    mutate(approach = "Approach 1")
  a3 <- green %>%
    filter(year >= start, year <= END_YEAR, !is.na(green_area_ha)) %>%
    semi_join(districts, by = "district_code") %>%
    group_by(district_code) %>%
    arrange(year, .by_group = TRUE) %>%
    summarise(slope = calc_slope(green_area_ha), level = median(green_area_ha),
              .groups = "drop") %>%
    mutate(approach = "Approach 3 (NDVI >= 0.3)")
  bind_rows(a1, a3) %>%
    mutate(relative = 100 * slope / level) %>%
    select(district_code, approach, absolute = slope, relative) %>%
    pivot_longer(c(absolute, relative), names_to = "trend_type", values_to = "trend")
}

# ── Socio-economic variables for a given base year ──────────────────────────
socio <- function(base) {
  pop_g <- population %>%
    filter(year >= base, year <= END_YEAR) %>%
    group_by(district_code) %>% arrange(year, .by_group = TRUE) %>%
    summarise(pop_slope = calc_slope(population),
              pop_median = median(population, na.rm = TRUE), .groups = "drop")
  inc_g <- income %>%
    filter(year >= base, year <= END_YEAR) %>%
    group_by(district_code) %>% arrange(year, .by_group = TRUE) %>%
    summarise(income_slope = calc_slope(income_nok),
              income_base = income_nok[year == base][1], .groups = "drop")
  dens <- population %>% filter(year == DENSITY_YEAR) %>%
    select(district_code, pop_end = population) %>%
    left_join(residential, by = "district_code")
  pop_g %>%
    left_join(inc_g, by = "district_code") %>%
    left_join(dens, by = "district_code") %>%
    transmute(
      district_code,
      `Population density` = pop_end / residential_km2,
      `Population growth`  = 100 * pop_slope / pop_median,
      `Income level`       = income_base,
      `Income growth`      = 100 * income_slope / income_base
    ) %>%
    pivot_longer(-district_code, names_to = "variable", values_to = "value")
}

# ── Correlations ────────────────────────────────────────────────────────────
cor_one <- function(x, y, method) {
  ok <- !is.na(x) & !is.na(y)
  if (sum(ok) < 5) return(tibble(coef = NA_real_, p = NA_real_, n = sum(ok)))
  ct <- suppressWarnings(cor.test(x[ok], y[ok], method = method))
  tibble(coef = unname(ct$estimate), p = ct$p.value, n = sum(ok))
}

run <- function(start, socio_base, label) {
  green_trends(start) %>%
    inner_join(socio(socio_base), by = "district_code", relationship = "many-to-many") %>%
    mutate(bydel_nr = district_code %/% 100) %>%
    left_join(ZONE_MAP, by = "bydel_nr") %>%
    mutate(part = case_when(str_starts(zone, "Inner") ~ "Inner city",
                            str_starts(zone, "Outer") ~ "Outer city",
                            TRUE ~ NA_character_)) %>%
    { bind_rows(mutate(., part = "City-wide"), filter(., !is.na(part))) } %>%
    group_by(run = label, part, approach, trend_type, variable) %>%
    summarise(
      pearson  = list(cor_one(trend, value, "pearson")),
      spearman = list(cor_one(trend, value, "spearman")),
      .groups = "drop"
    ) %>%
    unnest_wider(pearson, names_sep = "_") %>%
    unnest_wider(spearman, names_sep = "_") %>%
    select(run, part, approach, trend_type, variable,
           r = pearson_coef, r_p = pearson_p,
           rho = spearman_coef, rho_p = spearman_p, n = pearson_n)
}

results <- bind_rows(
  run(2008, 2008, "Full period 2008-2024 (check against Table 3)"),
  run(2013, 2008, "Trends from 2013, socio-economic variables as main analysis"),
  run(2013, 2013, "Trends from 2013, socio-economic variables from 2013")
) %>%
  mutate(across(c(r, rho), ~ round(.x, 3)),
         across(c(r_p, rho_p), ~ signif(.x, 3)))

dir.create("outputs/sensitivity", showWarnings = FALSE, recursive = TRUE)
write_csv(results, "outputs/sensitivity/landsat_start_year_correlations.csv")

# ── Short printed summary: relative trends ──────────────────────────────────
summary_tbl <- results %>%
  filter(trend_type == "relative") %>%
  mutate(cell = sprintf("%.2f%s", r, ifelse(r_p < 0.05, "*", ""))) %>%
  select(run, part, approach, variable, cell) %>%
  pivot_wider(names_from = variable, values_from = cell)

options(width = 200)
cat("\nPearson r for the relative green space trends (* p < 0.05)\n\n")
print(summary_tbl, n = Inf)
cat("\nFull table saved to outputs/sensitivity/landsat_start_year_correlations.csv\n")


# ═════════════════════════════════════════════════════════════════════════════
# ADDITIONS: per capita by zone, trend versus level, transformation areas
# Each part is calculated for 2008-2024 and 2013-2024 with the same method.
# ═════════════════════════════════════════════════════════════════════════════

calc_mk_p <- function(y) {
  y <- y[!is.na(y)]
  if (length(y) < 3) return(NA_real_)
  mk.test(y)$p.value
}

ZONE_NO <- c("Inner city east" = "Indre by øst", "Inner city west" = "Indre by vest",
             "Outer city west" = "Ytre by vest", "Outer city east" = "Ytre by øst",
             "Outer city south" = "Ytre by sør")

# ── 1. Green area per capita by zone ────────────────────────────────────────
# As in analysis.R: green area (NDVI >= 0.3) within a 1 km buffer around each
# zone, divided by the summed population of the zone's subdistricts; the trend
# is Sen's slope of the annual values relative to their median.
green_zones <- read_csv("data/raw/gee_exports/landsat_green_area_zones_0_3.csv",
                        show_col_types = FALSE)

pop_zones <- population %>%
  mutate(bydel_nr = district_code %/% 100) %>%
  inner_join(ZONE_MAP, by = "bydel_nr") %>%
  mutate(zone = unname(ZONE_NO[zone])) %>%
  group_by(zone, year) %>%
  summarise(population = sum(population, na.rm = TRUE), .groups = "drop")

per_capita_zone <- function(start) {
  green_zones %>%
    inner_join(pop_zones, by = c("zone", "year")) %>%
    filter(year >= start, year <= END_YEAR) %>%
    mutate(m2_per_person = green_area_ha * 1e4 / population) %>%
    arrange(zone, year) %>%
    group_by(zone) %>%
    summarise(
      period = paste0(start, "-", END_YEAR),
      slope_m2_per_year = calc_slope(m2_per_person),
      trend_pct_per_year = 100 * slope_m2_per_year / median(m2_per_person),
      mk_p = calc_mk_p(m2_per_person),
      .groups = "drop"
    )
}

per_capita <- bind_rows(per_capita_zone(2008), per_capita_zone(2013)) %>%
  mutate(zone = names(ZONE_NO)[match(zone, ZONE_NO)],
         across(c(slope_m2_per_year, trend_pct_per_year), ~ round(.x, 2)),
         mk_p = signif(mk_p, 3))
write_csv(per_capita, "outputs/sensitivity/landsat_start_year_per_capita_zones.csv")

cat("\nGreen area per capita by zone (% per year, Mann-Kendall p)\n\n")
print(per_capita, n = Inf)

# ── 2. Trend versus level (first justice criterion) ─────────────────────────
# Correlation between each subdistrict's green space trend and its median
# level over the same period (as Table A.2). A positive correlation means that
# the least green subdistricts had the most negative trends.
trend_vs_level <- function(start) {
  lev <- bind_rows(
    ndvi %>% filter(year >= start, year <= END_YEAR, !is.na(ndvi)) %>%
      semi_join(districts, by = "district_code") %>%
      group_by(district_code) %>% summarise(level = median(ndvi), .groups = "drop") %>%
      mutate(approach = "Approach 1"),
    green %>% filter(year >= start, year <= END_YEAR, !is.na(green_area_ha)) %>%
      semi_join(districts, by = "district_code") %>%
      group_by(district_code) %>% summarise(level = median(green_area_ha), .groups = "drop") %>%
      mutate(approach = "Approach 3 (NDVI >= 0.3)")
  )
  green_trends(start) %>%
    inner_join(lev, by = c("district_code", "approach")) %>%
    group_by(approach, trend_type) %>%
    summarise(
      pearson  = list(cor_one(trend, level, "pearson")),
      spearman = list(cor_one(trend, level, "spearman")),
      .groups = "drop"
    ) %>%
    unnest_wider(pearson, names_sep = "_") %>%
    unnest_wider(spearman, names_sep = "_") %>%
    transmute(period = paste0(start, "-", END_YEAR), approach, trend_type,
              r = round(pearson_coef, 3), r_p = signif(pearson_p, 3),
              rho = round(spearman_coef, 3), rho_p = signif(spearman_p, 3),
              n = pearson_n)
}

tvl <- bind_rows(trend_vs_level(2008), trend_vs_level(2013))
write_csv(tvl, "outputs/sensitivity/landsat_start_year_trend_vs_level.csv")

cat("\nCorrelation between green space trend and median level\n\n")
print(tvl, n = Inf)

# ── 3. Transformation areas ─────────────────────────────────────────────────
TRANSFORMATION <- c(108, 109, 110, 208, 209, 304)  # Kværnerbyen, Bispevika, Ensjø, Løren, Hasle, Sandaker

names_lookup <- ndvi %>% distinct(district_code, district_name)

transformation <- bind_rows(
  green_trends(2008) %>% mutate(period = "2008-2024"),
  green_trends(2013) %>% mutate(period = "2013-2024")
) %>%
  filter(district_code %in% TRANSFORMATION, trend_type == "relative") %>%
  left_join(names_lookup, by = "district_code") %>%
  mutate(approach = if_else(approach == "Approach 1", "NDVI_rel", "green_area_rel"),
         trend = round(trend, 2)) %>%
  select(district_code, district_name, period, approach, trend) %>%
  pivot_wider(names_from = c(approach, period), values_from = trend)

income_growth_tbl <- bind_rows(
  socio(2008) %>% mutate(period = "2008-2024"),
  socio(2013) %>% mutate(period = "2013-2024")
) %>%
  filter(variable == "Income growth", district_code %in% TRANSFORMATION) %>%
  mutate(value = round(value, 2)) %>%
  select(district_code, period, value) %>%
  pivot_wider(names_from = period, values_from = value, names_prefix = "income_growth_")

transformation <- transformation %>% left_join(income_growth_tbl, by = "district_code")
write_csv(transformation, "outputs/sensitivity/landsat_start_year_transformation_areas.csv")

cat("\nRelative trends (% per year) in transformation areas\n\n")
print(transformation, width = Inf)

cat("\nAll tables saved to outputs/sensitivity/\n")
