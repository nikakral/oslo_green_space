# ─────────────────────────────────────────────
# EXPORT CORRELATION SUMMARIES AS LATEX TABLES
# For use in Overleaf
# ─────────────────────────────────────────────

library(tidyverse)
library(knitr)
library(kableExtra)

# Centre tables that are wider than the text block (equal overhang on both sides)
center_wide <- function(latex) {
  latex <- sub("\\begin{tabular}", "\\makebox[\\textwidth][c]{%\n\\begin{tabular}",
               latex, fixed = TRUE)
  sub("\\end{tabular}", "\\end{tabular}}", latex, fixed = TRUE)
}

fmt_p <- function(p) ifelse(p < 0.001, "p<0.001", sprintf("p=%.3f", p))

# LaTeX version of a cell like "-0.260 (p=0.010)*": proper minus sign, p-values
# in math mode (so "<" prints correctly without T1 font encoding), superscript star
latex_cell <- function(x) {
  x <- sub("^-", "$-$", x)
  x <- sub("\\(p<0\\.001\\)", "($p<0.001$)", x)
  x <- sub("\\(p=([0-9.]+)\\)", "($p=\\1$)", x)
  ifelse(endsWith(x, "*"), sub("\\*$", "$^{*}$", x), paste0(x, "\\phantom{$^{*}$}"))
}

# p-value cell for tables with separate p columns: "$<$0.001" or three decimals
fmt_p_cell <- function(p) ifelse(p < 0.001, "$<$0.001", sprintf("%.3f", p))

# ── Correlation summaries, NDVI threshold 0.3 ──
# Same column order everywhere: population density, population trend,
# income level, income trend. Rows grouped by approach (absolute / relative).
export_cor_table <- function(file, period, base_year, label, out, thresholds,
                             method = "Pearson correlation coefficients",
                             short = "Pearson correlation") {
  d <- read_csv(file, show_col_types = FALSE) %>%
    mutate(group = sub(", (absolute|relative)$", "", measure),
           row   = ifelse(str_ends(measure, "absolute"), "Absolute", "Relative")) %>%
    select(group, row,
           `Population density`,
           `Population trend`,
           `Income baseline`,
           `Income trend`) %>%
    mutate(across(-c(group, row), latex_cell))

  idx <- table(factor(d$group, levels = unique(d$group)))

  latex <- d %>%
    select(-group) %>%
    kable(format = "latex",
          booktabs = TRUE,
          escape = FALSE,
          linesep = "",
          align = c("l", rep("r", 4)),
          caption.short = paste0(short, " of green space trends with population and income, NDVI ",
                                 thresholds, ", ", period),
          caption = paste0(
            short, " between green space trends and population and income, ", period, ". ",
            "Coefficients across the 97 subdistricts, with p-values in parentheses ($^{*}$\\,$p<0.05$). ",
            "Rows show the absolute trend and the relative trend, which is the trend as a percentage of the median level, for each approach. ",
            "Approach 3 uses green area at NDVI ", thresholds, ". ",
            "Population density is the population in 2024 per km$^{2}$ of residential land. ",
            "Population growth and income growth are Sen's slopes relative to the median population over the period and to income in ", base_year, " (\\% per year)."),
          label = label,
          col.names = c("Trend",
                        "Population density",
                        "Population growth",
                        paste("Income in", base_year),
                        "Income growth")) %>%
    pack_rows(index = idx) %>%
    kable_styling(latex_options = "hold_position", font_size = 10)
  # Slightly narrower column gaps so the table fits the text width at full size
  latex <- sub("\\begin{tabular}", "\\setlength{\\tabcolsep}{4.5pt}\n\\begin{tabular}", latex, fixed = TRUE)
  latex <- center_wide(latex)

  writeLines(latex, out)
  cat("Saved to", out, "\n")
}

spearman <- list(method = "Spearman rank correlation coefficients",
                 short  = "Spearman rank correlation")

for (cfg in list(
  # Pearson (main) and Spearman (robustness check), NDVI threshold 0.3
  list(file = "data/processed/correlation_summary_0_3.csv",
       period = "2008--2024", base_year = 2008, label = "cor_pearson_0_3_main",
       out = "outputs/tables/correlation_pearson_0_3_main.tex",
       thresholds = "threshold 0.3"),
  # Spearman versions (robustness check, appendix)
  c(list(file = "data/processed/correlation_summary_spearman_0_3.csv",
         period = "2008--2024", base_year = 2008, label = "cor_spearman_0_3_main",
         out = "outputs/tables/correlation_spearman_0_3_main.tex",
         thresholds = "threshold 0.3"), spearman)
)) {
  if (!file.exists(cfg$file)) { message("Skipping ", cfg$file, " (not found, re-run the analysis script)"); next }
  do.call(export_cor_table, cfg)
}


# ── Combined Pearson + Spearman table (main text), threshold 0.3 ──
# Coefficient and significance star only; p-values are in the separate tables
export_cor_combined <- function(pearson_file, spearman_file, period, base_year, label, out,
                                approaches = NULL) {
  preds <- c("Population density", "Population trend", "Income baseline", "Income trend")

  coef_cell <- function(x) {
    r <- sub(" \\(.*$", "", x)
    r <- sub("^-", "$-$", r)
    ifelse(endsWith(x, "*"), paste0(r, "$^{*}$"), paste0(r, "\\phantom{$^{*}$}"))
  }
  read_coefs <- function(file, suffix) {
    read_csv(file, show_col_types = FALSE) %>%
      select(measure, all_of(preds)) %>%
      mutate(across(all_of(preds), coef_cell)) %>%
      rename_with(~ paste0(.x, suffix), all_of(preds))
  }

  d <- read_coefs(pearson_file, "_r") %>%
    left_join(read_coefs(spearman_file, "_rho"), by = "measure") %>%
    mutate(group = sub(", (absolute|relative)$", "", measure),
           row   = ifelse(str_ends(measure, "absolute"), "Absolute", "Relative")) %>%
    select(group, row, as.vector(rbind(paste0(preds, "_r"), paste0(preds, "_rho"))))
  # Optional subset of approaches, e.g. c(1, 3) for the main text
  if (!is.null(approaches)) {
    d <- d %>% dplyr::filter(str_detect(group, paste0("^Approach (", paste(approaches, collapse = "|"), ")\\b")))
  }
  appr_txt <- if (is.null(approaches)) "all three approaches" else
    paste("approaches", paste(approaches, collapse = " and "))

  idx <- table(factor(d$group, levels = unique(d$group)))
  header <- setNames(c(1, 2, 2, 2, 2),
                     c(" ", "Population density", "Population growth",
                       paste("Income in", base_year), "Income growth"))

  latex <- d %>%
    select(-group) %>%
    kable(format = "latex",
          booktabs = TRUE,
          escape = FALSE,
          linesep = "",
          align = c("l", rep("r", 8)),
          caption.short = paste0("Pearson and Spearman correlation of green space trends with population and income, ",
                                 appr_txt, ", ", period),
          caption = paste0(
            "Correlation between green space trends and population and income, ", period, ", ", appr_txt, ". ",
            "Pearson correlation coefficients ($r$) and Spearman rank correlation coefficients ($\\rho$) ",
            "across the 97 subdistricts ($^{*}$\\,$p<0.05$). Rows show the absolute trend and the relative trend, ",
            "which is the trend as a percentage of the median level. Approach 3 uses green area at NDVI threshold 0.3. ",
            "Population density is the population in 2024 per km$^{2}$ of residential land. ",
            "Population growth and income growth are Sen's slopes relative to the median population over the period and to income in ", base_year, " (\\% per year). ",
            if (!is.null(approaches)) "Values for all three approaches, with p-values, are given in Appendix tables " else
              "P-values are given in Appendix tables ",
            "\\ref{tab:", sub("combined", "pearson", label), "} and \\ref{tab:",
            sub("combined", "spearman", label), "}."),
          label = label,
          col.names = c("Trend", rep(c("\\multicolumn{1}{c}{$r$}", "\\multicolumn{1}{c}{$\\rho$}"), 4))) %>%
    add_header_above(header) %>%
    pack_rows(index = idx) %>%
    kable_styling(latex_options = "hold_position", font_size = 10)
  latex <- center_wide(latex)

  writeLines(latex, out)
  cat("Saved to", out, "\n")
}

for (cfg in list(
  # Main text: approaches 1 and 3
  list(pearson_file  = "data/processed/correlation_summary_0_3.csv",
       spearman_file = "data/processed/correlation_summary_spearman_0_3.csv",
       period = "2008--2024", base_year = 2008, label = "cor_combined_0_3_main",
       out = "outputs/tables/correlation_combined_0_3_main.tex",
       approaches = c(1, 3))
)) {
  if (!file.exists(cfg$spearman_file)) { message("Skipping ", cfg$spearman_file, " (not found, re-run the analysis script)"); next }
  do.call(export_cor_combined, cfg)
}


# ── Green area trends per NDVI threshold ──
for (cfg in list(
  list(file = "data/processed/threshold_trend_summary.csv",
       period = "2008--2024", label = "threshold_trends_main",
       out = "outputs/tables/threshold_trend_summary_main.tex")
)) {
  if (!file.exists(cfg$file)) { message("Skipping ", cfg$file, " (not found, re-run the analysis script)"); next }
  latex_thr <- read_csv(cfg$file, show_col_types = FALSE) %>%
    transmute(
      Threshold   = sprintf("%.1f", threshold),
      Decreasing  = n_decreasing,
      Increasing  = n_increasing,
      Significant = n_significant,
      area        = gsub(",", "\\,", formatC(round(median_green_ha), format = "d", big.mark = ","), fixed = TRUE),
      slope_ha    = sub("^-", "$-$", sprintf("%.2f", median_slope_ha)),
      slope_rel   = sub("^-", "$-$", sprintf("%.2f", median_rel_pct))
    ) %>%
    kable(format = "latex", booktabs = TRUE, escape = FALSE, linesep = "",
          align = c("l", rep("r", 6)),
          col.names = c("Threshold", "Decreasing", "Increasing", "Significant",
                        "Area (ha)", "Trend (ha/yr)", "Trend (\\%/yr)"),
          caption.short = paste0("Green area trends at different NDVI thresholds, ", cfg$period),
          caption = paste0(
            "Green area trends (approach 3) at NDVI thresholds 0.2--0.6, ", cfg$period, ". ",
            "Number of the 97 subdistricts with decreasing and increasing green area (Sen's slope), ",
            "and with a significant trend (Mann--Kendall, $p<0.05$). ",
            "The last three columns give the median green area over the period and the median absolute ",
            "and relative trend across subdistricts."),
          label = cfg$label) %>%
    add_header_above(c(" " = 1, "Number of subdistricts" = 3, "Median across subdistricts" = 3)) %>%
    kable_styling(latex_options = "hold_position")
  latex_thr <- sub("\\begin{tabular}", "\\setlength{\\tabcolsep}{4.5pt}\n\\begin{tabular}", latex_thr, fixed = TRUE)

  latex_thr <- center_wide(latex_thr)
  writeLines(latex_thr, cfg$out)
  cat("Saved to", cfg$out, "\n")
}


# ── Agreement between approaches ──
for (cfg in list(
  list(file = "data/processed/approach_agreement.csv",
       period = "2008--2024", label = "approach_agreement_main",
       out = "outputs/tables/approach_agreement_main.tex")
)) {
  if (!file.exists(cfg$file)) { message("Skipping ", cfg$file, " (not found)"); next }
  latex_agree <- read_csv(cfg$file, show_col_types = FALSE) %>%
    mutate(
      Comparison = paste0(sub(":.*", "", approach_x), " vs ",
                          sub("Approach ", "", sub(":.*", "", approach_y))),
      Trend = trend,
      r     = sprintf("%.2f", pearson_r),
      p_r   = fmt_p_cell(pearson_p),
      rho   = sprintf("%.2f", spearman_rho),
      p_rho = fmt_p_cell(spearman_p)
    ) %>%
    select(Comparison, Trend, r, p_r, rho, p_rho) %>%
    mutate(Comparison = ifelse(duplicated(Comparison), "", Comparison)) %>%
    kable(format = "latex", booktabs = TRUE, escape = FALSE,
          linesep = c("", "\\midrule"),
          align = c("l", "l", "r", "r", "r", "r"),
          col.names = c("Comparison", "Trend", "$r$", "$p$", "$\\rho$", "$p$"),
          caption.short = paste0("Agreement between the three approaches, ", cfg$period),
          caption = paste0("Agreement between the three approaches, measured as the correlation of the ",
                           "subdistrict trend estimates, ", cfg$period, " ($n = 97$). ",
                           "Approach 1 aggregates in space first, approach 2 aggregates in time first, ",
                           "and approach 3 uses green area at NDVI threshold 0.3."),
          label = cfg$label) %>%
    add_header_above(c(" " = 2, "Pearson" = 2, "Spearman" = 2)) %>%
    kable_styling(latex_options = "hold_position")

  writeLines(latex_agree, cfg$out)
  cat("Saved to", cfg$out, "\n")
}


# ── Trend vs greenness level ──
for (cfg in list(
  list(file = "data/processed/trend_vs_level_correlation.csv",
       period = "2008--2024", label = "trend_vs_level_main",
       out = "outputs/tables/trend_vs_level_main.tex")
)) {
  if (!file.exists(cfg$file)) { message("Skipping ", cfg$file, " (not found)"); next }
  latex_level <- read_csv(cfg$file, show_col_types = FALSE) %>%
    mutate(
      Approach = sub(":.*", "", approach),
      Trend = trend,
      Level = sub("median green area \\(ha\\)", "median green area", level),
      r     = sprintf("%.2f", pearson_r),
      p_r   = fmt_p_cell(pearson_p),
      rho   = sprintf("%.2f", spearman_rho),
      p_rho = fmt_p_cell(spearman_p)
    ) %>%
    select(Approach, Trend, Level, r, p_r, rho, p_rho) %>%
    mutate(Approach = ifelse(duplicated(Approach), "", Approach)) %>%
    kable(format = "latex", booktabs = TRUE, escape = FALSE,
          linesep = c("", "\\midrule"),
          align = c("l", "l", "l", "r", "r", "r", "r"),
          col.names = c("Approach", "Trend", "Level", "$r$", "$p$", "$\\rho$", "$p$"),
          caption.short = paste0("Correlation between trend and greenness level, ", cfg$period),
          caption = paste0("Correlation between the trend in green space and the subdistrict's ",
                           "greenness level, ", cfg$period, " ($n = 97$). The level is the median NDVI ",
                           "over the period for approaches 1 and 2 (spatial and temporal aggregation ",
                           "first) and the median green area for approach 3 (NDVI threshold 0.3). ",
                           "The absolute trend is the Sen's slope, and the relative trend is the Sen's slope divided by the level. ",
                           "A positive correlation means that greener subdistricts have more positive trends."),
          label = cfg$label) %>%
    add_header_above(c(" " = 3, "Pearson" = 2, "Spearman" = 2)) %>%
    kable_styling(latex_options = "hold_position")

  writeLines(latex_level, cfg$out)
  cat("Saved to", cfg$out, "\n")
}


# ── Correlations within the inner and the outer city (main text), threshold 0.3 ──
# Relative trends, approaches 1 and 3, calculated in analysis.R
within_file <- "data/processed/correlation_within_0_3.csv"
if (!file.exists(within_file)) {
  message("Skipping ", within_file, " (not found, re-run the analysis script)")
} else {
  fmt_coef <- function(x, p) {
    s <- sub("^-", "$-$", sprintf("%.3f", x))
    ifelse(p < 0.05, paste0(s, "$^{*}$"), paste0(s, "\\phantom{$^{*}$}"))
  }
  var_order  <- c("Population density", "Population growth", "Income level", "Income growth")
  var_labels <- c("Population density", "Population growth", "Income in 2008", "Income growth")

  w_long <- read_csv(within_file, show_col_types = FALSE) %>%
    dplyr::filter(part %in% c("Inner city", "Outer city"),
                  approach %in% c("Approach 1", "Approach 3")) %>%
    mutate(appr = ifelse(str_starts(approach, "Approach 1"), "a1", "a3"),
           r_cell = fmt_coef(r, r_p), rho_cell = fmt_coef(rho, rho_p))

  n_part <- w_long %>% group_by(part) %>% summarise(n = first(n), .groups = "drop")

  w <- w_long %>%
    select(part, variable, appr, r_cell, rho_cell) %>%
    pivot_wider(names_from = appr, values_from = c(r_cell, rho_cell)) %>%
    left_join(n_part, by = "part") %>%
    mutate(variable = factor(variable, levels = var_order, labels = var_labels),
           part = factor(part, levels = c("Inner city", "Outer city")),
           group = paste0(part, " (n = ", n, ")")) %>%
    arrange(part, variable)

  idx <- table(factor(w$group, levels = unique(w$group)))

  latex_within <- w %>%
    transmute(Variable = as.character(variable), r_cell_a1, rho_cell_a1, r_cell_a3, rho_cell_a3) %>%
    kable(format = "latex", booktabs = TRUE, escape = FALSE, linesep = "",
          align = c("l", rep("r", 4)),
          caption.short = "Correlation of green space trends with population and income within the inner and the outer city, approaches 1 and 3, 2008--2024",
          caption = paste0(
            "Correlation between the relative green space trends and population and income within the inner and the outer city, 2008--2024, approaches 1 and 3. ",
            "Pearson correlation coefficients ($r$) and Spearman rank correlation coefficients ($\\rho$) across the subdistricts of each part of the city ($^{*}$\\,$p<0.05$). ",
            "The inner city comprises the inner city east and west, and the outer city the outer city east, west and south. Sentrum is not included. ",
            "Approach 3 uses green area at NDVI threshold 0.3. ",
            "Population density is the population in 2024 per km$^{2}$ of residential land. ",
            "Population growth and income growth are Sen's slopes relative to the median population over the period and to income in 2008 (\\% per year)."),
          label = "cor_within",
          col.names = c("Variable", rep(c("\\multicolumn{1}{c}{$r$}", "\\multicolumn{1}{c}{$\\rho$}"), 2))) %>%
    add_header_above(c(" " = 1, "Approach 1" = 2, "Approach 3" = 2)) %>%
    pack_rows(index = idx) %>%
    kable_styling(latex_options = "hold_position", font_size = 10)
  latex_within <- center_wide(latex_within)

  writeLines(latex_within, "outputs/tables/correlation_within_0_3_main.tex")
  cat("Saved to outputs/tables/correlation_within_0_3_main.tex\n")
}

# ═════════════════════════════════════════════════════════════════════════════
# APPENDIX TABLES ADDED FOR TRACEABILITY OF VALUES IN THE TEXT
# ═════════════════════════════════════════════════════════════════════════════

num_minus <- function(s) sub("^-", "$-$", s)
fmt_dec   <- function(x, d) num_minus(sub("^-(0\\.0+)$", "\\1", sprintf(paste0("%.", d, "f"), x)))
fmt_int   <- function(x) gsub(",", "\\,", formatC(round(x), format = "d", big.mark = ","), fixed = TRUE)
star_cell <- function(txt, p) ifelse(!is.na(p) & p < 0.05, paste0(txt, "$^{*}$"),
                                     paste0(txt, "\\phantom{$^{*}$}"))

zone_no <- c("Inner city east" = "Indre by øst", "Inner city west" = "Indre by vest",
             "Outer city west" = "Ytre by vest", "Outer city east" = "Ytre by øst",
             "Outer city south" = "Ytre by sør")
zone_groups <- c(paste0(names(zone_no), " (", zone_no, ")"), "Sentrum (not assigned to a zone)")

sub_tab_file <- "data/processed/subdistrict_trends_table.csv"
pop_file     <- "data/processed/population.csv"
inc_file     <- "data/processed/income.csv"

# ── Table B.2: population, density and income by subdistrict ──
if (all(file.exists(c(sub_tab_file, pop_file, inc_file)))) {
  sub_tab <- read_csv(sub_tab_file, show_col_types = FALSE) %>%
    mutate(district_code = as.numeric(district_code))
  pop_y <- read_csv(pop_file, show_col_types = FALSE) %>%
    mutate(district_code = as.numeric(district_code)) %>%
    dplyr::filter(year %in% c(2008, 2024)) %>%
    select(district_code, year, population) %>%
    pivot_wider(names_from = year, values_from = population, names_prefix = "pop_")
  inc_y <- read_csv(inc_file, show_col_types = FALSE) %>%
    mutate(district_code = as.numeric(district_code)) %>%
    dplyr::filter(year == 2024) %>%
    select(district_code, inc_2024 = income_nok)

  socio <- sub_tab %>%
    left_join(pop_y, by = "district_code") %>%
    left_join(inc_y, by = "district_code") %>%
    mutate(zone_lab = factor(ifelse(is.na(zone), zone_groups[6],
                                    zone_groups[match(zone, names(zone_no))]),
                             levels = zone_groups)) %>%
    arrange(zone_lab, district_code)

  cat("Population of the 97 subdistricts:", sum(socio$pop_2008), "in 2008,",
      sum(socio$pop_2024), "in 2024\n")

  idx_socio <- table(socio$zone_lab); idx_socio <- idx_socio[idx_socio > 0]

  latex_socio <- socio %>%
    transmute(Code = district_code, Subdistrict = district_name,
              p08 = fmt_int(pop_2008), p24 = fmt_int(pop_2024),
              pg  = fmt_dec(pop_slope_rel, 2),
              dens = fmt_int(pop_density),
              i08 = fmt_int(income_baseline / 1000), i24 = fmt_int(inc_2024 / 1000),
              ig  = fmt_dec(income_slope_rel, 2)) %>%
    kable(format = "latex", booktabs = TRUE, longtable = TRUE, escape = FALSE, linesep = "",
          align = c("l", "l", rep("r", 7)),
          col.names = c("Code", "Subdistrict", "2008", "2024", "Growth (\\%/yr)",
                        "Density 2024", "2008", "2024", "Growth (\\%/yr)"),
          caption.short = "Population, population density and income by subdistrict, 2008--2024",
          caption = paste0(
            "Population, population density and income by subdistrict, 2008--2024. ",
            "Population is the registered population of the subdistrict. ",
            "Population density is the population in 2024 per km$^{2}$ of residential land. ",
            "Income is the average gross income per person aged 17 and over, in 1000~NOK (nominal). ",
            "Population growth and income growth are Sen's slopes relative to the median population over the period ",
            "and to income in 2008, in percent per year."),
          label = "socio_subdistricts") %>%
    add_header_above(c(" " = 2, "Population" = 3, " " = 1, "Income (1000 NOK)" = 3)) %>%
    pack_rows(index = idx_socio) %>%
    kable_styling(latex_options = "repeat_header", font_size = 8)

  writeLines(latex_socio, "outputs/tables/socio_subdistricts_table.tex")
  cat("Saved to outputs/tables/socio_subdistricts_table.tex\n")

  # ── Table C.1: correlations between the socio-economic variables ──
  # Lower triangle Pearson r, upper triangle Spearman rho
  sv <- c(pop_density = "Population density", pop_slope_rel = "Population growth",
          income_baseline = "Income in 2008", income_slope_rel = "Income growth")
  m <- matrix("", 4, 4, dimnames = list(unname(sv), unname(sv)))
  for (i in 1:4) for (j in 1:4) {
    if (i == j) { m[i, j] <- "--"; next }
    x <- socio[[names(sv)[i]]]; y <- socio[[names(sv)[j]]]
    meth <- if (i > j) "pearson" else "spearman"
    ct <- suppressWarnings(cor.test(x, y, method = meth, exact = FALSE))
    m[i, j] <- star_cell(fmt_dec(unname(ct$estimate), 2), ct$p.value)
  }
  latex_socio_cor <- as.data.frame(m) %>%
    rownames_to_column(" ") %>%
    kable(format = "latex", booktabs = TRUE, escape = FALSE, linesep = "",
          align = c("l", rep("r", 4)),
          caption.short = "Correlation between the socio-economic variables",
          caption = paste0(
            "Correlation between the four socio-economic variables across the 97 subdistricts. ",
            "Pearson's $r$ below the diagonal and Spearman's $\\rho$ above it ($^{*}$\\,$p<0.05$). ",
            "Population density is the population in 2024 per km$^{2}$ of residential land, and income is ",
            "average gross income per person aged 17 and over. Population growth and income growth are ",
            "Sen's slopes relative to the median population over the period and to income in 2008 (\\% per year)."),
          label = "cor_socio") %>%
    kable_styling(latex_options = "hold_position", font_size = 10)
  latex_socio_cor <- center_wide(latex_socio_cor)
  writeLines(latex_socio_cor, "outputs/tables/correlation_socio_variables.tex")
  cat("Saved to outputs/tables/correlation_socio_variables.tex\n")
} else {
  message("Skipping socio-economic tables (input files not found)")
}

# ── Appendix D: sensitivity to the start year (Landsat, from 2013) ──
# Inputs from scripts/sensitivity_landsat_2013.R
sens_dir <- "outputs/sensitivity"
sens_files <- file.path(sens_dir, c("landsat_start_year_correlations.csv",
                                    "landsat_start_year_trend_vs_level.csv",
                                    "landsat_start_year_per_capita_zones.csv",
                                    "landsat_start_year_transformation_areas.csv"))
if (all(file.exists(sens_files))) {
  appr_short <- function(a) ifelse(str_starts(a, "Approach 1"), "a1", "a3")

  # D.1 Correlations from 2013, relative trends, city-wide, inner and outer city
  var_order  <- c("Population density", "Population growth", "Income level", "Income growth")
  var_labels <- c("Population density", "Population growth", "Income in 2008", "Income growth")
  d1 <- read_csv(sens_files[1], show_col_types = FALSE) %>%
    dplyr::filter(str_detect(run, "as main analysis"), trend_type == "relative") %>%
    mutate(appr = appr_short(approach),
           r_cell = star_cell(fmt_dec(r, 3), r_p), rho_cell = star_cell(fmt_dec(rho, 3), rho_p))
  n_d1 <- d1 %>% group_by(part) %>% summarise(n = first(n), .groups = "drop")
  d1 <- d1 %>%
    select(part, variable, appr, r_cell, rho_cell) %>%
    pivot_wider(names_from = appr, values_from = c(r_cell, rho_cell)) %>%
    left_join(n_d1, by = "part") %>%
    mutate(part = factor(part, levels = c("City-wide", "Inner city", "Outer city")),
           variable = factor(variable, levels = var_order, labels = var_labels),
           group = paste0(part, " (n = ", n, ")")) %>%
    arrange(part, variable)
  idx_d1 <- table(factor(d1$group, levels = unique(d1$group)))

  latex_d1 <- d1 %>%
    transmute(Variable = as.character(variable), r_cell_a1, rho_cell_a1, r_cell_a3, rho_cell_a3) %>%
    kable(format = "latex", booktabs = TRUE, escape = FALSE, linesep = "",
          align = c("l", rep("r", 4)),
          col.names = c("Variable", rep(c("\\multicolumn{1}{c}{$r$}", "\\multicolumn{1}{c}{$\\rho$}"), 2)),
          caption.short = "Correlation of green space trends with population and income, trends from 2013",
          caption = paste0(
            "Correlation between the relative green space trends calculated from 2013 (2013--2024) and population and income, ",
            "approaches 1 and 3. Pearson's $r$ and Spearman's $\\rho$ ($^{*}$\\,$p<0.05$). ",
            "The socio-economic variables are the same as in the main analysis. ",
            "The corresponding values for 2008--2024 are given in Tables~\\ref{tab:cor_combined_0_3_main} and~\\ref{tab:cor_within}."),
          label = "sens_correlations") %>%
    add_header_above(c(" " = 1, "Approach 1" = 2, "Approach 3" = 2)) %>%
    pack_rows(index = idx_d1) %>%
    kable_styling(latex_options = "hold_position", font_size = 10)
  latex_d1 <- center_wide(latex_d1)
  writeLines(latex_d1, "outputs/tables/sensitivity_2013_correlations.tex")
  cat("Saved to outputs/tables/sensitivity_2013_correlations.tex\n")

  # D.2 Trend vs level, both periods
  d2 <- read_csv(sens_files[2], show_col_types = FALSE) %>%
    mutate(appr = ifelse(str_starts(approach, "Approach 1"), "Approach 1", "Approach 3"),
           r_cell = star_cell(fmt_dec(r, 2), r_p), rho_cell = star_cell(fmt_dec(rho, 2), rho_p),
           per = ifelse(period == "2008-2024", "p08", "p13")) %>%
    select(appr, trend_type, per, r_cell, rho_cell) %>%
    pivot_wider(names_from = per, values_from = c(r_cell, rho_cell)) %>%
    arrange(appr, trend_type) %>%
    mutate(appr = ifelse(duplicated(appr), "", appr))
  latex_d2 <- d2 %>%
    transmute(appr, Trend = trend_type, r_cell_p08, rho_cell_p08, r_cell_p13, rho_cell_p13) %>%
    kable(format = "latex", booktabs = TRUE, escape = FALSE, linesep = c("", "\\addlinespace"),
          align = c("l", "l", rep("r", 4)),
          col.names = c("Approach", "Trend", rep(c("\\multicolumn{1}{c}{$r$}", "\\multicolumn{1}{c}{$\\rho$}"), 2)),
          caption.short = "Correlation between trend and greenness level, 2008--2024 and 2013--2024",
          caption = paste0(
            "Correlation between the trend in green space and the subdistrict's greenness level, ",
            "for trends from 2008 and from 2013 ($n = 97$, $^{*}$\\,$p<0.05$). ",
            "The level is the median NDVI over the period for approach 1 and the median green area for approach 3. ",
            "A positive correlation means that greener subdistricts have more positive trends."),
          label = "sens_trend_level") %>%
    add_header_above(c(" " = 2, "2008--2024" = 2, "2013--2024" = 2), escape = FALSE) %>%
    kable_styling(latex_options = "hold_position", font_size = 10)
  latex_d2 <- center_wide(latex_d2)
  writeLines(latex_d2, "outputs/tables/sensitivity_2013_trend_vs_level.tex")
  cat("Saved to outputs/tables/sensitivity_2013_trend_vs_level.tex\n")

  # D.3 Green area per person by zone, both periods
  d3 <- read_csv(sens_files[3], show_col_types = FALSE) %>%
    mutate(cell = star_cell(fmt_dec(trend_pct_per_year, 2), mk_p),
           per = ifelse(period == "2008-2024", "p08", "p13"),
           zone = factor(zone, levels = names(zone_no))) %>%
    select(zone, per, cell) %>%
    pivot_wider(names_from = per, values_from = cell) %>%
    arrange(zone)
  latex_d3 <- d3 %>%
    transmute(Zone = as.character(zone), p08, p13) %>%
    kable(format = "latex", booktabs = TRUE, escape = FALSE, linesep = "",
          align = c("l", "r", "r"),
          col.names = c("Zone", "2008--2024", "2013--2024"),
          caption.short = "Trend in green area per person by city zone, 2008--2024 and 2013--2024",
          caption = paste0(
            "Trend in green area per person by city zone for trends from 2008 and from 2013, ",
            "Sen's slope as a percentage of the zone median, in percent per year ",
            "($^{*}$\\,$p<0.05$, Mann--Kendall). Green area is the area with NDVI of at least 0.3 ",
            "within each zone and a 1 km buffer around it."),
          label = "sens_per_person") %>%
    kable_styling(latex_options = "hold_position", font_size = 10)
  latex_d3 <- center_wide(latex_d3)
  writeLines(latex_d3, "outputs/tables/sensitivity_2013_per_person_zones.tex")
  cat("Saved to outputs/tables/sensitivity_2013_per_person_zones.tex\n")

  # D.4 Transformation areas of the inner city east, both periods
  d4 <- read_csv(sens_files[4], show_col_types = FALSE)
  latex_d4 <- d4 %>%
    transmute(Code = district_code, Subdistrict = district_name,
              n08 = fmt_dec(`NDVI_rel_2008-2024`, 2), n13 = fmt_dec(`NDVI_rel_2013-2024`, 2),
              g08 = fmt_dec(`green_area_rel_2008-2024`, 2), g13 = fmt_dec(`green_area_rel_2013-2024`, 2),
              i08 = fmt_dec(`income_growth_2008-2024`, 2), i13 = fmt_dec(`income_growth_2013-2024`, 2)) %>%
    kable(format = "latex", booktabs = TRUE, escape = FALSE, linesep = "",
          align = c("l", "l", rep("r", 6)),
          col.names = c("Code", "Subdistrict", rep(c("2008--2024", "2013--2024"), 3)),
          caption.short = "Trends in the transformation areas of the inner city east, 2008--2024 and 2013--2024",
          caption = paste0(
            "Relative trends in NDVI (approach 1) and green area (approach 3), and income growth, ",
            "in the six transformation areas of the inner city east, for trends from 2008 and from 2013, ",
            "in percent per year. Income growth is relative to income in the first year of each period."),
          label = "sens_transformation") %>%
    add_header_above(c(" " = 2, "NDVI" = 2, "Green area" = 2, "Income growth" = 2)) %>%
    kable_styling(latex_options = "hold_position", font_size = 10)
  latex_d4 <- center_wide(latex_d4)
  writeLines(latex_d4, "outputs/tables/sensitivity_2013_transformation_areas.tex")
  cat("Saved to outputs/tables/sensitivity_2013_transformation_areas.tex\n")
} else {
  message("Skipping Appendix D tables (run scripts/sensitivity_landsat_2013.R first)")
}

cat("\nAll tables saved to outputs/tables/\n")