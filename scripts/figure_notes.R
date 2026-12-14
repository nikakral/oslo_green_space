# ─────────────────────────────────────────────────────────────────────────────
# figure_notes.R
#
# Sourced at the top of analysis.R and study_area_map.R.
#
# 1. Replaces ggsave() so that figures are saved WITHOUT their main title and
#    subtitle (titles go in the LaTeX captions instead). The titles stay in the
#    plotting code. Kept in the saved figure:
#      - panel titles in multi-panel (patchwork) figures
#      - subtitles that report statistics (r = ..., p ...)
#      - captions
#    Set SHOW_TITLES <- TRUE before sourcing to save figures with titles.
#    Maps (coord_sf) are also saved without coordinate labels, ticks and grid
#    lines; set SHOW_MAP_AXES <- TRUE to keep them.
#    Saved PNGs are cropped to their content (empty white border removed,
#    small padding kept). Needs the 'png' package; set TRIM_WHITESPACE <- FALSE
#    to switch off.
#
# 2. Writes a figure index (CSV) with one row per saved figure: the removed
#    title/subtitle, panel titles, axis and legend labels, plus a hand-written
#    description of how the figure is calculated and where it is used.
#
# Before sourcing, each script sets:
#   FIG_SCRIPT      script name
#   FIG_SENSOR      sensor description used in the descriptions
#   FIG_INDEX_PATH  where the index CSV is written
#   START_YEAR      first year of the study period
# ─────────────────────────────────────────────────────────────────────────────

if (!exists("SHOW_TITLES")) SHOW_TITLES <- FALSE
if (!exists("SHOW_MAP_AXES")) SHOW_MAP_AXES <- FALSE
if (!exists("TRIM_WHITESPACE")) TRIM_WHITESPACE <- TRUE

FIG_PERIOD <- paste0(START_YEAR, "–2024")

# ── Building blocks for descriptions ─────────────────────────────────────────
.ndvi_base <- paste(
  "{SENSOR} summer (June–August) median NDVI composites, {PERIOD};",
  "cloud, shadow, saturated and water pixels and areas >1 km from populated",
  "250 m grid cells masked; summarised within a 1 km buffer around each sub-district."
)
.a1 <- "Approach 1 (spatial aggregation first): Sen's slope of each sub-district's annual median NDVI."
.a2 <- "Approach 2 (temporal aggregation first): median of per-pixel Sen's slopes within each sub-district."
.a3 <- function(thr) paste0(
  "Approach 3 (NDVI threshold ", thr, "): area (ha) of pixels with NDVI ≥ ", thr,
  " per sub-district and year; Sen's slope of the annual green area series."
)
.rel <- "Relative trend = slope divided by the sub-district's median value over the period."
.pop <- "Population: SSB annual population per sub-district."
.inc <- paste("Income: average gross income per person aged 17+ (wages, business income, pensions and capital income),",
              "current NOK (Oslo kommune statistikkbank, table INN001; source SSB).")
.dens <- "Population density = median population over the period / sub-district area (km², unbuffered)."
.zone <- paste(
  "Zones: Inner city east (Indre by øst; bydel 1–3), Inner city west (Indre by vest; 4–5),",
  "Outer city west (Ytre by vest; 6–8), Outer city east (Ytre by øst; 9–12),",
  "Outer city south (Ytre by sør; 13–15); Sentrum (16) not assigned.",
  "Zone green area = pixels with NDVI ≥ 0.3 within a 1 km buffer around the dissolved zone",
  "(GEE zone export); zone population = sum of sub-district populations."
)
.class <- paste(
  "Two-year comparison ({START} vs 2024) from green_space_classification.csv",
  "(green_space_classification_gee.py): a pixel is green if NDVI is above the",
  "script's THRESHOLD in that year. Single-year composites, so noisier than the trend measures."
)
.scat <- paste(
  "Pearson r and p per panel, OLS fit line with 95% band; labelled sub-districts",
  "are in the top or bottom 15% on both axes."
)
.bivar <- paste(
  "Bivariate classes (biscale, 2×2): each variable split at its median, giving",
  "four combinations of high/low green space trend and high/low variable."
)
.ned <- paste(
  "Land conversion to artificial surfaces (nedbygging), 2017–2024, Steinnes et al. (2025)",
  "dataset; user's accuracy 82%, producer's accuracy 38% (many conversions missed)."
)

# ── Descriptions per figure ──────────────────────────────────────────────────
# Key = path relative to the outputs folder (outputs/ or outputs/2013/).
# use = suggested placement in the thesis.
FIGURE_NOTES <- list(
  # Study area
  "maps/study_area_subdistricts.png" = list(
    paste("Reference map of the 97 subdistricts analysed, labelled with their codes (as in the per-subdistrict table)",
          "and coloured by city zone; the inset shows the inner city. Marka (1701, 1702) in light grey is excluded;",
          "Sentrum (1601) is not assigned to a zone. Boundaries: Oslo municipality, 2017 subdistrict division."),
    "4.1 main text"),
  # Overview and levels
  "maps/socioeconomic/a1_ndvi_median_map.png" = list(
    paste("Median NDVI per sub-district over the period (a level, not a trend).", .ndvi_base, "Unitless NDVI."),
    "5.2 main text"),
  "maps/socioeconomic/income_median_map.png" = list(
    paste("Median over the period of annual average gross income per person, NOK.", .inc),
    "appendix"),
  "maps/socioeconomic/income_baseline_map.png" = list(
    paste("Average gross income per person in {START}, 1000 NOK (the income baseline variable).", .inc),
    "5.4 or appendix"),
  "maps/socioeconomic/pop_density_map.png" = list(
    paste("Population density, people per km².", .dens, .pop),
    "5.4 or appendix"),
  "maps/snapshots/a1_ndvi_snapshots_2008_2024.png" = list(
    paste("Median NDVI per sub-district in the first and last year, shared colour scale.", .ndvi_base),
    "5.2 main text"),
  "maps/snapshots/a1_ndvi_snapshots_2013_2024.png" = list(
    paste("Median NDVI per sub-district in the first and last year, shared colour scale.", .ndvi_base),
    "5.5 / appendix"),

  # NDVI trend maps
  "maps/trends/a1_trend_abs_map.png" = list(
    paste(.a1, .ndvi_base, "Absolute trend, NDVI units per year. Diverging scale, neutral at 0; same limits as the pixel map."),
    "5.2 main text"),
  "maps/trends/a2_trend_abs_map.png" = list(
    paste(.a2, .ndvi_base, "Absolute trend, NDVI units per year. Same limits as the district map."),
    "5.2 main text"),
  "maps/trends/a1_a2_trend_abs_maps.png" = list(
    paste("Approach 1 and approach 2 absolute NDVI trends side by side on a shared scale.", .ndvi_base),
    "5.5"),
  "maps/trends/a1_trend_rel_map.png" = list(
    paste(.a1, .rel, "Shown as % per year.", .ndvi_base,
          "Shared colour scale with ndvi_pixel_rel_trend_map and green_area_rel_trend_map_0_3."),
    "5.2 main text"),
  "maps/trends/a2_trend_rel_map.png" = list(
    paste(.a2, "Relative trend = pixel-slope median divided by the median pixel NDVI. Shown as % per year.", .ndvi_base,
          "Shared colour scale with ndvi_rel_trend_map and green_area_rel_trend_map_0_3."),
    "5.2 main text"),
  "diagnostics/a1_a2_trend_comparison_scatter.png" = list(
    paste("Scatter of approach 1 slope (x) against approach 2 slope (y) per sub-district, NDVI per year.",
          "Shows how much the order of aggregation changes the trend estimate."),
    "5.5"),
  "diagnostics/a1_top_losers_timeseries.png" = list(
    paste("Annual median NDVI for the 10 sub-districts with the most negative approach 1 slope; free y-axis per panel.", .ndvi_base),
    "5.2 or appendix"),

  # Green area (approach 3)
  "maps/trends/a3_trend_abs_maps_thresholds.png" = list(
    paste("Absolute green area trend (ha/year) at all five thresholds (0.2–0.6).", .a3("each threshold"), .ndvi_base),
    "5.5"),
  "maps/trends/a3_trend_rel_maps_thresholds.png" = list(
    paste("Relative green area trend at all five thresholds.", .a3("each threshold"), .rel, .ndvi_base),
    "5.5"),

  # Socioeconomic trend maps
  "maps/socioeconomic/pop_trend_map.png" = list(
    paste("Sen's slope of annual population per sub-district relative to the median population over the period, % per year. Orange = decline, blue = growth, neutral at 0. Colour scale capped at the 95th percentile (rounded up); higher values in the darkest colour.", .pop),
    "appendix"),
  "maps/socioeconomic/income_trend_map.png" = list(
    paste("Sen's slope of annual average gross income per person relative to income in {START}, % per year. Colour scale capped at the 95th percentile (rounded up); higher values in the darkest colour.", .inc),
    "appendix"),

  # Income gradient over time
  "diagnostics/a1_income_correlation_over_time.png" = list(
    paste("For each year, Pearson r across sub-districts between average income and median NDVI (approach 1 annual values).",
          "Shows whether the income gradient in greenness changes over time.", .inc),
    "5.4 main text"),
  "diagnostics/a1_a3_income_correlation_over_time.png" = list(
    paste("For each year, Pearson r across sub-districts between average income and (a) median NDVI and (b) green area at NDVI ≥ 0.3 (ha).",
          "Green area in ha depends on sub-district size.", .inc),
    "5.4 or appendix"),

  # Income baseline (vulnerability framing)
  "scatter/relative/a1_scatter_baseline_income.png" = list(
    paste("Approach 1 relative NDVI trend vs income in {START} (vulnerability framing).", .rel, "Pearson r and p in subtitle, OLS fit."),
    "appendix (superseded by scatter_income_baseline)"),
  "scatter/relative/a2_scatter_baseline_income.png" = list(
    paste("Approach 2 relative NDVI trend vs income in {START} (vulnerability framing). Pearson r and p in subtitle, OLS fit."),
    "appendix (superseded by scatter_income_baseline)"),
  "scatter/relative/a3_scatter_baseline_income.png" = list(
    paste("Approach 3 relative trend vs income in {START} (vulnerability framing).", .rel, "Pearson r and p in subtitle, OLS fit."),
    "appendix (superseded by scatter_income_baseline)"),

  # Older combined scatters
  "scatter/absolute/a1_scatter_abs_predictors.png" = list(
    paste(.a1, "Absolute NDVI trend vs population trend, income trend and population density; OLS fits."),
    "appendix (superseded by scatter_*_absolute)"),
  "scatter/absolute/a2_scatter_abs_predictors.png" = list(
    paste(.a2, "Absolute NDVI trend vs population trend, income trend and population density; OLS fits."),
    "appendix (superseded by scatter_*_absolute)"),
  "scatter/relative/scatter_rel_grid.png" = list(
    paste("3×3 grid: relative trends (approaches 1, 2 and 3) vs population trend, income trend and density.", .scat,
          "Does not include income baseline."),
    "appendix (superseded by per-variable scatters)"),

  # Per-predictor scatters, relative
  "scatter/relative/scatter_rel_pop_slope.png" = list(
    paste("Relative trends of approaches 1, 2 and 3 (NDVI threshold 0.3), fraction per year, vs population trend (% per year).", .scat, .pop),
    "5.4 main text"),
  "scatter/relative/scatter_rel_income_slope.png" = list(
    paste("Relative trends of approaches 1, 2 and 3 (NDVI threshold 0.3), fraction per year, vs income trend (% per year).", .scat, .inc),
    "5.4 main text"),
  "scatter/relative/scatter_rel_population.png" = list(
    paste("Relative green space trends (% per year) of approaches 1, 2 and 3 (rows; NDVI threshold 0.3 for approach 3)",
          "vs population density (left, people/km²) and population trend (right, % per year), {PERIOD}.",
          "Black line: linear fit with 95 % confidence band. Panel subtitles: Pearson r and Spearman rho with p-values.",
          "Points coloured by city zone. Named: the three subdistricts with the strongest decline, the three with the strongest increase",
          "and the three with the highest value of the variable in each panel. Saved at text width (6.3 × 8.8 in).", .dens),
    "5.4 main text"),
  "scatter/relative/scatter_rel_income.png" = list(
    paste("Relative green space trends (% per year) of approaches 1, 2 and 3 (rows; NDVI threshold 0.3 for approach 3)",
          "vs average income in {START} (left, NOK) and income trend (right, % per year), {PERIOD}, coloured by city zone.",
          "Black line: linear fit with 95 % confidence band. Panel subtitles: Pearson r and Spearman rho with p-values.",
          "Named: the three subdistricts with the lowest and the three with the highest relative trend, and the three with the highest",
          "value of the variable in each panel. Saved at text width (6.3 × 8.8 in).", .inc),
    "appendix"),
  "scatter/relative/scatter_rel_pop_density.png" = list(
    paste("Relative trends of approaches 1, 2 and 3 (NDVI threshold 0.3), fraction per year, vs population density (people/km²).", .scat, .dens),
    "5.4 main text"),
  "scatter/relative/scatter_rel_income_baseline.png" = list(
    paste("Relative trends of approaches 1, 2 and 3 (NDVI threshold 0.3), fraction per year, vs average income in {START} (NOK).", .scat, .inc),
    "5.4 main text"),

  # Per-predictor scatters, absolute
  "scatter/absolute/scatter_abs_pop_slope.png" = list(
    paste("Absolute trends (NDVI/year for approaches 1 and 2; ha/year for approach 3, NDVI threshold 0.3) vs population trend.", .scat,
          "Green area in ha depends on sub-district size."),
    "appendix"),
  "scatter/absolute/scatter_abs_income_slope.png" = list(
    paste("Absolute trends (NDVI/year for approaches 1 and 2; ha/year for approach 3, NDVI threshold 0.3) vs income trend.", .scat),
    "appendix"),
  "scatter/absolute/scatter_abs_pop_density.png" = list(
    paste("Absolute trends (NDVI/year for approaches 1 and 2; ha/year for approach 3, NDVI threshold 0.3) vs population density.", .scat),
    "appendix"),
  "scatter/absolute/scatter_abs_income_baseline.png" = list(
    paste("Absolute trends (NDVI/year for approaches 1 and 2; ha/year for approach 3, NDVI threshold 0.3) vs average income in {START}.", .scat),
    "appendix"),

  # Correlation overview
  "diagnostics/correlation_heatmap.png" = list(
    paste("Pearson r between relative trends (approaches 1, 2 and 3) and population trend, income trend and density;",
          "shaded where p < 0.05. Same numbers as the correlation summary table; does not include income baseline."),
    "appendix or drop (duplicates table)"),
  "maps/socioeconomic/spatial_overview.png" = list(
    paste("Six maps: top row relative trends (approaches 1, 2 and 3; fraction per year, each on its own scale);",
          "bottom row population trend (% per year), income trend (% per year) and population density (people/km²).",
          "Does not include income baseline."),
    "5.4 main text"),

  # Two-year classification
  "maps/trends/a3_loss_rate_map.png" = list(
    paste("Loss rate = area green in {START} but not in 2024, as a fraction of {START} green area.", .class),
    "appendix"),
  "maps/trends/a3_gain_rate_map.png" = list(
    paste("Gain rate = area not green in {START} but green in 2024, as a fraction of {START} green area.", .class),
    "appendix"),
  "maps/trends/a3_net_change_map.png" = list(
    paste("Net change = (gain − loss) as a fraction of {START} green area; diverging scale neutral at 0.", .class),
    "appendix"),
  "maps/trends/a3_classification_maps.png" = list(
    paste("Loss rate, gain rate and net change maps combined.", .class),
    "5.2 main text"),
  "scatter/relative/a3_loss_rate_scatter.png" = list(
    paste("Loss rate (fraction of {START} green area) vs income (median over the period of annual average income) and vs population density; OLS fits.", .class),
    "appendix"),
  "scatter/relative/a3_per_capita_change_scatter.png" = list(
    paste("Change in green area per capita between {START} and 2024, in % ((green_end / pop_2024) / (green_start / pop_{START}) − 1),",
          "vs income (median over the period of annual average income, 1000 NOK); points coloured by zone; the six largest losses labelled.", .class),
    "5.3 main text"),

  # Per capita
  "diagnostics/a3_per_capita_timeseries_thresholds.png" = list(
    paste("Median across sub-districts of green area per capita (ha per person) per year, for thresholds 0.2–0.6;",
          "dashed OLS lines for visual guidance only. Green area includes the 1 km buffer; population is for the sub-district itself."),
    "5.3 main text"),
  "maps/trends/a3_per_capita_trend_map.png" = list(
    paste("Sen's slope of green area per capita (NDVI ≥ 0.3), ha per person per year; colour scale capped at ±0.005.",
          "Green area includes the 1 km buffer; population is for the sub-district itself."),
    "5.3 main text"),
  "diagnostics/a3_per_capita_indexed.png" = list(
    paste("Median across sub-districts of green area per capita (NDVI ≥ 0.3), indexed to the first year = 1.0; dashed OLS line for guidance."),
    "5.3 main text"),

  # Zones
  "zones/per_capita_indexed.png" = list(
    paste("Green area per capita by zone (m² per person), indexed to {START} = 100.", .zone),
    "5.3 main text"),
  "zones/per_capita_absolute.png" = list(
    paste("Green area per capita by zone, m² per person, per year.", .zone),
    "appendix"),
  "zones/per_capita_start_end.png" = list(
    paste("Green area per capita by zone in {START} and 2024, m² per person; green area from each zone's Sen's slope line,",
          "population as registered in those years.", .zone),
    "5.3 main text"),
  "per_capita/per_capita_start_end_subdistricts.png" = list(
    paste("Green area per person (m², log scale) per subdistrict in {START} and 2024, grouped by city zone and sorted by the 2024 value.",
          "Green area (NDVI >= 0.3) at start and end taken from each subdistrict's Sen's slope line; population is the registered",
          "population in those years. Green area includes the 1 km buffer, population only the subdistrict itself. Saved at 6.3 × 9.3 in."),
    "5.3 main text or appendix"),
  "per_capita/per_capita_change_subdistricts.png" = list(
    paste("Change {START}–2024 per subdistrict in green area (NDVI >= 0.3, from the Sen's slope line), population and green area",
          "per capita, in %, grouped by city zone in the same order as per_capita_start_end_subdistricts.png.",
          "Population axis cut at +150 %; larger values marked with their value. Saved at 6.3 × 9.3 in."),
    "5.3 main text or appendix"),
  "zones/per_capita_decomposition.png" = list(
    paste("Per zone: % change {START}–2024 in green area (from each zone's Sen's slope line), population and green area per capita.",
          "Shows that the per capita decline comes from population growth.", .zone),
    "5.3 main text"),
  "zones/per_capita_trend_map.png" = list(
    paste("Sen's slope of zone green area per capita as % of the zone mean per year; stars = Mann-Kendall significance.", .zone),
    "5.3 main text"),

  # Bivariate maps
  "maps/socioeconomic/bivariate_main_pop_density.png" = list(
    paste("Bivariate maps of relative green space trend vs population density for approach 1 (left) and approach 3 (right, NDVI threshold 0.3), {PERIOD}.",
          "2 × 2 classes, each variable split at its median. Light grey: Marka (excluded). Saved at text width (6.3 × 3.9 in).", .dens),
    "5.4 main text"),
  "maps/socioeconomic/bivariate_appendix_all.png" = list(
    paste("Bivariate maps of relative green space trend vs the four variables (rows: population density, population trend,",
          "average income in {START}, income trend) for approaches 1, 2 and 3 (columns; NDVI threshold 0.3 for approach 3), {PERIOD}.",
          "2 × 2 classes, each variable split at its median; one shared legend. Light grey: Marka (excluded). Saved at 6.3 × 8.8 in."),
    "appendix"),
  "maps/socioeconomic/bivariate_appendix_pop_density.png" = list(
    paste("Bivariate maps of relative green space trend vs population density for approaches 1, 2 and 3 (NDVI threshold 0.3 for approach 3), {PERIOD}.",
          "2 × 2 classes, each variable split at its median. Light grey: Marka (excluded). Saved at text width (6.3 × 3.1 in)."),
    "appendix"),
  "maps/socioeconomic/bivariate_appendix_pop_slope.png" = list(
    paste("Bivariate maps of relative green space trend vs population trend for approaches 1, 2 and 3 (NDVI threshold 0.3 for approach 3), {PERIOD}.",
          "2 × 2 classes, each variable split at its median. Light grey: Marka (excluded). Saved at text width (6.3 × 3.1 in)."),
    "appendix"),
  "maps/socioeconomic/bivariate_appendix_income_baseline.png" = list(
    paste("Bivariate maps of relative green space trend vs average income in {START} for approaches 1, 2 and 3 (NDVI threshold 0.3 for approach 3), {PERIOD}.",
          "2 × 2 classes, each variable split at its median. Light grey: Marka (excluded). Saved at text width (6.3 × 3.1 in)."),
    "appendix"),
  "maps/socioeconomic/bivariate_appendix_income_slope.png" = list(
    paste("Bivariate maps of relative green space trend vs income trend for approaches 1, 2 and 3 (NDVI threshold 0.3 for approach 3), {PERIOD}.",
          "2 × 2 classes, each variable split at its median. Light grey: Marka (excluded). Saved at text width (6.3 × 3.1 in)."),
    "appendix"),
  "maps/socioeconomic/bivariate_grid.png" = list(
    paste("3×3 grid of bivariate maps: relative trends (approaches 1, 2 and 3) vs population trend, income trend and density.", .bivar),
    "5.4 or appendix"),
  "maps/socioeconomic/bivariate_pop_slope.png" = list(
    paste("Bivariate maps of the three relative green space trends vs population trend.", .bivar), "appendix"),
  "maps/socioeconomic/bivariate_income_slope.png" = list(
    paste("Bivariate maps of the three relative green space trends vs income trend.", .bivar), "appendix"),
  "maps/socioeconomic/bivariate_pop_density.png" = list(
    paste("Bivariate maps of the three relative green space trends vs population density.", .bivar), "appendix"),
  "maps/socioeconomic/a1_abs_vs_rel_bivariate.png" = list(
    paste("Approach 1: absolute vs relative NDVI trend in bivariate classes; bottom-left = low on both.", .bivar,
          "Panel title kept in the figure."), "appendix"),
  "maps/socioeconomic/a2_abs_vs_rel_bivariate.png" = list(
    paste("Approach 2: absolute vs relative NDVI trend in bivariate classes; bottom-left = low on both.", .bivar,
          "Panel title kept in the figure."), "appendix"),
  "maps/socioeconomic/a3_abs_vs_rel_bivariate.png" = list(
    paste("Approach 3: absolute vs relative trend in bivariate classes; bottom-left = low on both.", .bivar,
          "Panel title kept in the figure."), "appendix"),
  "maps/socioeconomic/a1_a2_a3_abs_vs_rel_bivariate.png" = list(
    paste("Absolute vs relative trend classes for all three measures side by side.", .bivar), "appendix"),

  # Nedbygging
  "nedbygging/maps/nedbygging_pct_area_map.png" = list(
    paste("Cumulative converted area 2017–2024 as % of sub-district area.", .ned), "5.2 supporting evidence"),
  "nedbygging/maps/nedbygging_per_capita_map.png" = list(
    paste("Cumulative converted area 2017–2024 per resident (m² per person, latest-year population).", .ned), "5.2 or appendix"),
  "nedbygging/nedbygging_zone_timeseries.png" = list(
    paste("Annual converted area by city zone, ha per year.", .ned, .zone), "5.2 or appendix"),
  "nedbygging/scatter/nedbygging_scatter.png" = list(
    paste("Converted area (% of sub-district area) vs average income (latest year) and vs population density; Pearson r and p in panel subtitles.", .ned),
    "5.4 or appendix"),
  "nedbygging/scatter/nedbygging_income_gradient.png" = list(
    paste("Converted area (% of sub-district area) per sub-district, ordered by average income (latest year) and coloured by zone.", .ned),
    "5.4 or appendix")
)

# Threshold-specific green area maps (0.2–0.6)
for (.thr in c("0.2", "0.3", "0.4", "0.5", "0.6")) {
  .tag <- sub(".", "_", .thr, fixed = TRUE)
  .use <- if (.thr == "0.3") "5.2 main text" else "appendix"
  FIGURE_NOTES[[paste0("maps/trends/a3_trend_abs_map_", .tag, ".png")]] <- list(
    paste(.a3(.thr), "Absolute trend, ha per year; shared colour limits across all thresholds.", .ndvi_base), .use)
  FIGURE_NOTES[[paste0("maps/trends/a3_trend_rel_map_", .tag, ".png")]] <- list(
    paste(.a3(.thr), .rel, "Shown as % per year.",
          if (.thr == "0.3") "Shared colour scale with the relative NDVI maps." else "Own colour range.",
          .ndvi_base), .use)
}

# ── Label extraction helpers ─────────────────────────────────────────────────
.fig_txt <- function(x) {
  if (is.null(x) || inherits(x, "waiver")) return(NA_character_)
  x <- tryCatch(paste(as.character(x), collapse = " "), error = function(e) NA_character_)
  if (identical(x, "") || identical(x, "NULL")) NA_character_ else gsub("\n", " ", x)
}

.fig_labs <- function(p) {
  l <- tryCatch(ggplot2::get_labs(p), error = function(e) NULL)
  if (is.null(l)) l <- tryCatch(p$labels, error = function(e) list())
  l
}

.fig_legends <- function(p) {
  out <- character(0)
  for (a in c("fill", "colour")) {
    sc <- tryCatch(p$scales$get_scales(a), error = function(e) NULL)
    nm <- if (!is.null(sc)) sc$name else NULL
    if (is.null(nm) || inherits(nm, "waiver")) nm <- .fig_labs(p)[[a]]
    nm <- .fig_txt(nm)
    if (!is.na(nm)) out <- c(out, nm)
  }
  if (length(out)) paste(unique(out), collapse = "; ") else NA_character_
}

.fig_join <- function(x) {
  x <- unique(x[!is.na(x)])
  if (length(x)) paste(x, collapse = "; ") else NA_character_
}

.fig_has_stats <- function(s) !is.na(s) && grepl("(^|[^a-z])r = |p ?[<=] ?0|p < 0", s)

# ── Index ────────────────────────────────────────────────────────────────────
.fig_index <- tibble::tibble()

.fig_record <- function(filename, plot) {
  key <- sub("^outputs/(2013/)?", "", filename)
  is_pw <- inherits(plot, "patchwork")
  panels <- if (is_pw) c(plot$patches$plots, list(plot)) else list(plot)

  if (is_pw) {
    ann <- plot$patches$annotation
    title <- .fig_txt(ann$title)
    subtitle <- .fig_txt(ann$subtitle)
    panel_titles <- .fig_join(vapply(panels, function(pp) .fig_txt(.fig_labs(pp)$title), ""))
  } else {
    title <- .fig_txt(.fig_labs(plot)$title)
    subtitle <- .fig_txt(.fig_labs(plot)$subtitle)
    panel_titles <- NA_character_
  }

  note <- FIGURE_NOTES[[key]]
  desc <- if (is.null(note)) "TODO: add a description in scripts/figure_notes.R" else note[[1]]
  use  <- if (is.null(note)) "TODO" else note[[2]]
  desc <- gsub("{SENSOR}", FIG_SENSOR, desc, fixed = TRUE)
  desc <- gsub("{PERIOD}", FIG_PERIOD, desc, fixed = TRUE)
  desc <- gsub("{START}", START_YEAR, desc, fixed = TRUE)

  x_axis <- .fig_join(vapply(panels, function(pp) .fig_txt(.fig_labs(pp)$x), ""))
  y_axis <- .fig_join(vapply(panels, function(pp) .fig_txt(.fig_labs(pp)$y), ""))
  legend <- .fig_join(vapply(panels, .fig_legends, ""))

  row <- tibble::tibble(
    file        = filename,
    title       = title,
    subtitle    = subtitle,
    panels      = panel_titles,
    x_axis      = x_axis,
    y_axis      = y_axis,
    legend      = legend,
    description = desc,
    use         = use,
    script      = FIG_SCRIPT,
    period      = FIG_PERIOD,
    saved       = format(Sys.time(), "%Y-%m-%d %H:%M")
  )

  if (nrow(.fig_index) > 0) .fig_index <<- dplyr::filter(.fig_index, file != filename)
  .fig_index <<- dplyr::bind_rows(.fig_index, row)
  dir.create(dirname(FIG_INDEX_PATH), recursive = TRUE, showWarnings = FALSE)
  readr::write_csv(.fig_index, FIG_INDEX_PATH)
}

.fig_strip_titles <- function(plot) {
  if (inherits(plot, "patchwork")) {
    plot + patchwork::plot_annotation(
      theme = ggplot2::theme(plot.title = ggplot2::element_blank(),
                             plot.subtitle = ggplot2::element_blank()))
  } else if (inherits(plot, "ggplot")) {
    sub <- .fig_txt(.fig_labs(plot)$subtitle)
    if (.fig_has_stats(sub)) plot + ggplot2::labs(title = NULL)
    else plot + ggplot2::labs(title = NULL, subtitle = NULL)
  } else {
    plot
  }
}

# Remove coordinate labels, ticks and graticule from map panels (coord_sf).
# Works on single plots and on every panel of patchwork figures.
.fig_strip_map_axes <- function(plot) {
  if (inherits(plot, "patchwork")) {
    plot$patches$plots <- lapply(plot$patches$plots, .fig_strip_map_axes)
  }
  if (inherits(plot, "ggplot") && inherits(plot$coordinates, "CoordSf")) {
    plot <- plot + ggplot2::theme(axis.text  = ggplot2::element_blank(),
                                  axis.ticks = ggplot2::element_blank(),
                                  axis.title = ggplot2::element_blank(),
                                  panel.grid = ggplot2::element_blank())
  }
  plot
}

# Crop the uniform background border of a saved PNG, keeping `pad` pixels.
.fig_trim_png <- function(path, pad = 30, tol = 0.02) {
  if (!grepl("\\.png$", path, ignore.case = TRUE)) return(invisible(FALSE))
  if (!requireNamespace("png", quietly = TRUE)) {
    if (!isTRUE(getOption("fig_trim_warned"))) {
      message("TRIM_WHITESPACE: install the 'png' package to crop figures ",
              "(renv::install(\"png\")). Figures are saved uncropped.")
      options(fig_trim_warned = TRUE)
    }
    return(invisible(FALSE))
  }
  img <- png::readPNG(path)
  rgb <- img[, , 1:3, drop = FALSE]
  bg  <- rgb[1, 1, ]                                  # top-left pixel = background
  diff <- abs(rgb[, , 1] - bg[1]) + abs(rgb[, , 2] - bg[2]) + abs(rgb[, , 3] - bg[3])
  content <- diff > tol
  if (dim(img)[3] == 4) {                             # transparent background:
    alpha <- img[, , 4]                               # content = anything visible
    if (img[1, 1, 4] < 0.01) content <- alpha > 0.01 else content <- content & alpha > 0.01
  }
  rows <- which(rowSums(content) > 0)
  cols <- which(colSums(content) > 0)
  if (!length(rows) || !length(cols)) return(invisible(FALSE))
  r1 <- max(1, min(rows) - pad); r2 <- min(nrow(content), max(rows) + pad)
  c1 <- max(1, min(cols) - pad); c2 <- min(ncol(content), max(cols) + pad)
  if (r1 == 1 && c1 == 1 && r2 == nrow(content) && c2 == ncol(content)) return(invisible(FALSE))
  png::writePNG(img[r1:r2, c1:c2, , drop = FALSE], path)
  invisible(TRUE)
}

# ── ggsave replacement ───────────────────────────────────────────────────────
ggsave <- function(filename, plot = ggplot2::last_plot(), ...) {
  tryCatch(.fig_record(filename, plot),
           error = function(e) message("figure index: could not record ", filename, " (", conditionMessage(e), ")"))
  dir.create(dirname(filename), recursive = TRUE, showWarnings = FALSE)
  if (!SHOW_MAP_AXES) plot <- .fig_strip_map_axes(plot)
  if (!SHOW_TITLES) plot <- .fig_strip_titles(plot)
  ggplot2::ggsave(filename, plot, ...)
  if (TRIM_WHITESPACE) {
    tryCatch(.fig_trim_png(filename),
             error = function(e) message("trim: could not crop ", filename, " (", conditionMessage(e), ")"))
  }
  invisible(filename)
}
