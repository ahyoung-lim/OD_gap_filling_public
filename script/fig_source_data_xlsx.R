# ==============================================================================
# Source data workbooks for the main-text figures (Fig. 1-4) and the
# Extended Data figures that show data (Extended Data Figs 1-7) and Supplementary Fig. 3
# ==============================================================================
# The journal asks for the values underlying each figure as one spreadsheet per
# figure, with the panels clearly labelled. Each figure script writes the data
# frames it plots to output/source_data/*_source_data*.csv; this script collects
# them into one workbook per figure (one sheet per panel, plus a README sheet
# that defines every column). Nothing is recomputed here.
#
# Run after:  fig1_consistency.R, fig2_region_share.R, fig3a_stacked_bar_MI.R,
#             fig3b_aroc_MI.R, fig4_wavelet_MI.R, edfig2_subannual_availability.R,
#             CV/CV_tab3c_fig_metrics_by_region_heatmap.R, sens02_growth_excl_zero.R,
#             04d_mi_wavelet_power_by_emergence_group.R, sfig3_mi_convergence.R
#             (Extended Data Fig. 1 reads data/processed_data/sankey_table.csv,
#             written by edfig1_sankey_table.R; Supplementary Figs 1 and 2 are
#             flowcharts and have no source data)
# Output   :  output/source_data/Fig1_source_data.xlsx ... Fig4_source_data.xlsx,
#             ExtendedData_Fig1_source_data.xlsx ... ExtendedData_Fig7_source_data.xlsx,
#             SupplementaryFig3_source_data.xlsx
# ==============================================================================

suppressMessages(library(openxlsx))

in_dir  <- "output/source_data"
out_dir <- "output/source_data"
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

rd <- function(f) {
  p <- file.path(in_dir, f)
  if (!file.exists(p)) stop("Missing ", p, " - run the corresponding figure script first.")
  read.csv(p, check.names = FALSE, stringsAsFactors = FALSE)
}

mi_note <- "Model-based estimates and their 95% confidence intervals are pooled across 50 imputed datasets with Rubin's rules."

# figure -> list(sheets = named list of data frames, readme = data frame sheet/column/description)
figs <- list(
  Fig1 = list(
    sheets = list(
      "Fig1a"   = rd("fig1_source_data_a.csv"),
      "Fig1b-e" = rd("fig1_source_data_b-e.csv")
    ),
    readme = rbind(
      c("Fig1a", "Year", "Calendar year"),
      c("Fig1a", "gap_filled_cumulative", "Cumulative reported dengue cases since 1990, gap-filled estimates, global (cases; plotted in millions)"),
      c("Fig1a", "who_all_cumulative", "Cumulative cases in all published WHO sources (cases)"),
      c("Fig1a", "who_db_cumulative", "Cumulative cases in WHO digitised databases only (cases)"),
      c("Fig1b-e", "panel", "Panel letter in Fig. 1"),
      c("Fig1b-e", "who_region", "WHO region shown in the panel"),
      c("Fig1b-e", "Year, *_cumulative", "As in Fig1a, for the WHO region")
    )
  ),
  Fig2 = list(
    sheets = list("Fig2" = rd("fig2_source_data.csv")),
    readme = rbind(
      c("Fig2", "Year", "Calendar year"),
      c("Fig2", "od_region", "OpenDengue region"),
      c("Fig2", "cases", "Gap-filled annual cases in the region"),
      c("Fig2", "percentage", "Share of the global gap-filled total in that year (%)")
    )
  ),
  Fig3 = list(
    sheets = list(
      "Fig3a_bars"          = rd("fig3a_source_data_bars.csv"),
      "Fig3a_trend"         = rd("fig3a_source_data_trend.csv"),
      "Fig3a_growth"        = rd("fig3a_source_data_growth.csv"),
      "Fig3b_countries"     = rd("fig3b_source_data_countries.csv"),
      "Fig3b_region_median" = rd("fig3b_source_data_region_median.csv")
    ),
    readme = rbind(
      c("Fig3a_bars", "od_region, Year, total", "Gap-filled annual cases by region (bars)"),
      c("Fig3a_trend", "fit, lwr, upr", "Fitted quasi-Poisson trend and its 95% CI (dashed line and shaded band), in cases"),
      c("Fig3a_growth", "growth_pct_per_year, lwr, upr", "Population-adjusted annual growth rate of the regional series and its 95% CI (% per year; panel subtitles)"),
      c("Fig3b_countries", "growth_pct_per_year, lwr, upr", "Population-adjusted annual growth rate per country and its 95% CI (% per year; one point per country; the plotted y-axis is truncated)"),
      c("Fig3b_region_median", "median_growth_pct_per_year, n_countries", "Median of the plotted country estimates per region (horizontal lines) and number of countries"),
      c("All sheets", "", mi_note)
    )
  ),
  Fig4 = list(
    sheets = list(
      "Fig4a"       = rd("fig4_source_data_a.csv"),
      "Fig4b"       = rd("fig4_source_data_b.csv"),
      "Fig4c_pairs" = rd("fig4_source_data_c_pairs.csv"),
      "Fig4c_diff"  = rd("fig4_source_data_c_diff.csv")
    ),
    readme = rbind(
      c("Fig4a", "pct_change_per_year, ci_lower, ci_upper", "Trend in wavelet power (% per year) and its 95% CI, by cycle and geographic scope"),
      c("Fig4b", "pct_change_per_year, ci_lower, ci_upper", "Trend in pairwise synchrony (% per year) and its 95% CI, by cycle and geographic scope"),
      c("Fig4c_pairs", "mean_sync", "Mean pairwise synchrony (0-1) of each country pair, averaged across the imputed datasets (violin and box plots)"),
      c("Fig4c_pairs", "hemisphere_pairing", "Within = both countries in the same hemisphere; Between = opposite hemispheres"),
      c("Fig4c_diff", "model_mean, mean_lower, mean_upper", "Model marginal mean synchrony per group and its 95% CI"),
      c("Fig4c_diff", "difference, diff_lower, diff_upper, p_value", "Within minus Between difference on the synchrony scale, its 95% CI and p-value (brackets)"),
      c("All sheets", "", mi_note)
    )
  )
)

# Extended Data figures (numbered in the order they are cited in the manuscript)
# and Supplementary Fig. 3
ed_figs <- list(
  ExtendedData_Fig1 = list(
    sheets = list("EDFig1" = read.csv("data/processed_data/sankey_table.csv", check.names = FALSE)),
    readme = rbind(
      c("EDFig1", "source, target", "Start and end node of each flow in the diagram"),
      c("EDFig1", "value", "Number of country-years in the flow")
    )
  ),
  ExtendedData_Fig2 = list(
    sheets = list("EDFig2" = rd("edfig2_source_data.csv")),
    readme = rbind(
      c("EDFig2", "od_region, Year", "OpenDengue region and calendar year (one panel per region)"),
      c("EDFig2", "n_country_months", "Number of country-months in the region and year"),
      c("EDFig2", "n_with_subannual", "Country-months with reported sub-annual data (not imputed or disaggregated) in country-years with at least one case"),
      c("EDFig2", "pct_subannual", "Share of country-months with complete sub-annual data (%; grey points and line)"),
      c("EDFig2", "pct_smooth", "5-year centred moving average of pct_subannual (%; coloured line)")
    )
  ),
  ExtendedData_Fig3 = list(
    sheets = list("EDFig3" = rd("edfig3_source_data.csv")),
    readme = rbind(
      c("EDFig3", "panel, resolution, model", "Row of the figure (a weekly, b monthly, c disaggregation) and the final model evaluated"),
      c("EDFig3", "task, region", "Cross-validation task (column) and OpenDengue region (row)"),
      c("EDFig3", "nMAE", "MAE of the posterior median divided by the mean observed incidence of the region and task"),
      c("EDFig3", "COV80", "Coverage of the 80% prediction interval (0-1)"),
      c("EDFig3", "nMAE, COV80", "Average over the nine fold-repetition combinations, weighted by the number of test observations")
    )
  ),
  ExtendedData_Fig4 = list(
    sheets = list("EDFig4" = rd("edfig4_source_data.csv")),
    readme = rbind(
      c("EDFig4", "panel, who_region", "Panel letter and WHO region"),
      c("EDFig4", "Year, *_cumulative", "Cumulative reported cases as in Fig. 1 (cases; plotted in millions)")
    )
  ),
  ExtendedData_Fig5 = list(
    sheets = list("EDFig5" = rd("edfig5_source_data.csv")),
    readme = rbind(
      c("EDFig5", "source", "Series shown (WHO dengue databases)"),
      c("EDFig5", "Year, od_region", "Calendar year and OpenDengue region"),
      c("EDFig5", "cases", "Annual cases in the region"),
      c("EDFig5", "percentage", "Share of the global total in that year (%)")
    )
  ),
  ExtendedData_Fig6 = list(
    sheets = list(
      "EDFig6a-b" = rd("edfig6_source_data_a-b.csv"),
      "EDFig6c"   = rd("edfig6_source_data_c.csv")
    ),
    readme = rbind(
      c("EDFig6a-b", "panel", "a: growth rate over 1990-2024; b: growth rate since first reported cases"),
      c("EDFig6a-b", "years_since_first_cases", "2024 minus the first year with reported cases (x-axis)"),
      c("EDFig6a-b", "growth_pct_per_year, lwr, upr", "Population-adjusted annual growth rate per country and its 95% CI (% per year)"),
      c("EDFig6c", "first_case_year", "First year with reported cases"),
      c("EDFig6c", "growth_pct_per_year, lwr, upr", "Population-adjusted annual growth rate since first reported cases and its 95% CI (% per year; countries with at least three years with cases)"),
      c("All sheets", "", mi_note)
    )
  ),
  ExtendedData_Fig7 = list(
    sheets = list(
      "EDFig7_series" = rd("edfig7_source_data_series.csv"),
      "EDFig7_trends" = rd("edfig7_source_data_trends.csv")
    ),
    readme = rbind(
      c("EDFig7_series", "Cycle, group, year", "Wavelet band, emergence group and calendar year"),
      c("EDFig7_series", "n_countries", "Number of countries with band power in that year"),
      c("EDFig7_series", "power, lo, hi", "Geometric mean band power across countries: mean over the imputed datasets (line) and 2.5th-97.5th percentile across datasets (band)"),
      c("EDFig7_trends", "Pct_per_yr, CI_Lower, CI_Upper, P_value, N", "Pooled log-linear trend per group and cycle (% per year), its 95% CI, P value and number of countries (dashed lines and panel text)"),
      c("All sheets", "", mi_note)
    )
  ),
  SupplementaryFig3 = list(
    sheets = list("SFig3" = rd("sfig3_source_data.csv")),
    readme = rbind(
      c("SFig3", "runs", "Number of imputations pooled"),
      c("SFig3", "w_est", "Median width of the pooled 95% interval, estimated-annual cells (cases)"),
      c("SFig3", "w_oth", "Median width of the pooled 95% interval, other gap-filled cells (cases)")
    )
  )
)
figs <- c(figs, ed_figs)

for (fig in names(figs)) {
  wb <- createWorkbook()
  readme <- as.data.frame(figs[[fig]]$readme, stringsAsFactors = FALSE)
  names(readme) <- c("sheet", "column", "description")
  addWorksheet(wb, "README")
  writeData(wb, "README", readme)
  setColWidths(wb, "README", cols = 1:3, widths = c(22, 42, 110))
  for (sh in names(figs[[fig]]$sheets)) {
    addWorksheet(wb, sh)
    writeData(wb, sh, figs[[fig]]$sheets[[sh]])
  }
  out <- file.path(out_dir, sprintf("%s_source_data.xlsx", fig))
  saveWorkbook(wb, out, overwrite = TRUE)
  cat(sprintf("wrote %s (%s)\n", out,
    paste(sprintf("%s: %d rows", names(figs[[fig]]$sheets), sapply(figs[[fig]]$sheets, nrow)), collapse = "; ")))
}
