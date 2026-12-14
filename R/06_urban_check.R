# =============================================================================
# R/06_urban_check.R — how urban is each distance band, and TFR by residence
# -----------------------------------------------------------------------------
# Part A: check of the idea that women near parks are mostly urban and women
# far away mostly rural. Two measures, by wave and band:
#   pct_urban_women    – weighted % of women living in urban clusters (v025)
#   pct_urban_clusters – unweighted % of DHS clusters classed urban
#
# Part B: five-year TFR (v208 method, as in 03_tfr.R) by band, separately for
# urban and rural women. If the near-far gap mostly disappears within urban
# and within rural women, the gap in the main figure is largely urban vs rural.
# Urban women far from parks are few: cells under 300 women are flagged.
#
# Requires: data/interim/cluster_bands.rds, data/interim/women_v208.rds
#
# Outputs (aggregate only: safe for GitHub)
#   output/tables/urban_share_by_band.csv
#   output/tables/tfr_by_band_residence.csv
#   output/figures/urban_share_by_band.png
#   output/figures/tfr_by_band_residence.png   urban | rural side by side
#
# Run:   Rscript R/06_urban_check.R
# =============================================================================

source("R/00_setup.R")
log_msg("06_urban_check: start")

wave_labels <- c(`2000` = "2000", `2005` = "2005", `2011` = "2011",
                 `2016` = "2016", `2019` = "2019", `2024` = "2024-25")

for (f in c("cluster_bands.rds", "women_v208.rds")) {
  if (!file.exists(file.path(cfg$dir_interim, f))) {
    if (s3_exists(file.path(cfg$dir_interim, f))) {
      s3_pull(file.path(cfg$dir_interim, f), file.path(cfg$dir_interim, f))
    } else stop(f, " not found: run 02_assign_bands.R and 03_tfr.R first.")
  }
}

clusters <- readRDS(file.path(cfg$dir_interim, "cluster_bands.rds")) |>
  dplyr::select(survey_year, cluster, band = band_main)

# Women: weighted share urban (v025 == 1)
women_urban <- readRDS(file.path(cfg$dir_interim, "women_v208.rds")) |>
  dplyr::select(survey_year, v001, wt, urban) |>
  dplyr::left_join(clusters, by = c("survey_year", "v001" = "cluster")) |>
  dplyr::filter(!is.na(band)) |>
  dplyr::group_by(survey_year, band) |>
  dplyr::summarise(pct_urban_women = 100 * stats::weighted.mean(urban, wt),
                   n_women = dplyr::n(), .groups = "drop")

# Clusters: unweighted share urban. A cluster's type is read from its women
# (all women in a cluster share the same v025).
cluster_urban <- readRDS(file.path(cfg$dir_interim, "women_v208.rds")) |>
  dplyr::distinct(survey_year, v001, urban) |>
  dplyr::left_join(clusters, by = c("survey_year", "v001" = "cluster")) |>
  dplyr::filter(!is.na(band)) |>
  dplyr::group_by(survey_year, band) |>
  dplyr::summarise(pct_urban_clusters = 100 * mean(urban),
                   n_clusters = dplyr::n(), .groups = "drop")

urban <- dplyr::left_join(women_urban, cluster_urban, by = c("survey_year", "band")) |>
  dplyr::mutate(band = factor(band, levels = cfg$band_labels)) |>
  dplyr::arrange(band, survey_year)
readr::write_csv(urban, file.path(cfg$dir_tables, "urban_share_by_band.csv"))

# ---- Figure: % of women urban, by band and wave --------------------------------
band_colours   <- setNames(c("black", "grey30", "grey45", "grey60", "grey75"), cfg$band_labels)
band_linetypes <- setNames(c("solid", "dashed", "dotted", "dotdash", "longdash"), cfg$band_labels)
p <- ggplot2::ggplot(urban, ggplot2::aes(survey_year, pct_urban_women,
                                         colour = band, linetype = band, group = band)) +
  ggplot2::geom_line(linewidth = 0.8) + ggplot2::geom_point(size = 2) +
  ggplot2::scale_colour_manual(values = band_colours) +
  ggplot2::scale_linetype_manual(values = band_linetypes) +
  ggplot2::scale_x_continuous(breaks = cfg$survey_years,
                              labels = wave_labels[as.character(cfg$survey_years)]) +
  ggplot2::scale_y_continuous(limits = c(0, 100)) +
  ggplot2::labs(title = "Share of women living in urban areas (%)",
                subtitle = "Women aged 15 to 49, weighted", x = NULL, y = NULL) +
  ggplot2::theme_minimal(base_size = 12) +
  ggplot2::theme(panel.grid.minor = ggplot2::element_blank(),
                 panel.grid.major.x = ggplot2::element_blank(),
                 plot.title = ggplot2::element_text(hjust = 0.5),
                 plot.subtitle = ggplot2::element_text(hjust = 0.5),
                 legend.title = ggplot2::element_blank())
ggplot2::ggsave(file.path(cfg$dir_figures, "urban_share_by_band.png"), p,
                width = 8, height = 5, dpi = 300)


# ---- Part B: five-year TFR by band, urban vs rural ------------------------------
women_res <- readRDS(file.path(cfg$dir_interim, "women_v208.rds")) |>
  dplyr::select(survey_year, v001, wt, urban, v013, v208) |>
  dplyr::left_join(clusters, by = c("survey_year", "v001" = "cluster")) |>
  dplyr::filter(!is.na(band), v013 %in% 1:7) |>
  dplyr::mutate(residence = factor(ifelse(urban, "Urban", "Rural"), levels = c("Urban", "Rural")))

tfr_res <- women_res |>
  dplyr::group_by(residence, survey_year, band, v013) |>
  dplyr::summarise(FR5_w = stats::weighted.mean(v208, wt), n = dplyr::n(), .groups = "drop") |>
  dplyr::group_by(residence, survey_year, band) |>
  dplyr::summarise(tfr = sum(FR5_w), n_women = sum(n), n_agegrps = dplyr::n(),
                   .groups = "drop") |>
  dplyr::mutate(band = factor(band, levels = cfg$band_labels),
                small_cell = n_women < 300 | n_agegrps < 7) |>
  dplyr::arrange(residence, band, survey_year)
readr::write_csv(tfr_res, file.path(cfg$dir_tables, "tfr_by_band_residence.csv"))

# Small cells drawn as hollow points so they are easy to spot.
p_res <- ggplot2::ggplot(tfr_res, ggplot2::aes(survey_year, tfr, colour = band,
                                               linetype = band, group = band)) +
  ggplot2::geom_line(linewidth = 0.8) +
  ggplot2::geom_point(ggplot2::aes(shape = small_cell), size = 2) +
  ggplot2::scale_shape_manual(values = c(`FALSE` = 16, `TRUE` = 1),
                              labels = c(`FALSE` = "300+ women", `TRUE` = "Under 300 women"),
                              name = NULL) +
  ggplot2::facet_wrap(~ residence) +
  ggplot2::scale_colour_manual(values = band_colours) +
  ggplot2::scale_linetype_manual(values = band_linetypes) +
  ggplot2::scale_x_continuous(breaks = cfg$survey_years,
                              labels = wave_labels[as.character(cfg$survey_years)]) +
  ggplot2::labs(title = "Total fertility rate (five-year) by residence",
                subtitle = "Women aged 15 to 49", x = NULL, y = NULL) +
  ggplot2::theme_minimal(base_size = 12) +
  ggplot2::theme(panel.grid.minor = ggplot2::element_blank(),
                 panel.grid.major.x = ggplot2::element_blank(),
                 plot.title = ggplot2::element_text(hjust = 0.5),
                 plot.subtitle = ggplot2::element_text(hjust = 0.5),
                 legend.title = ggplot2::element_blank(),
                 axis.text.x = ggplot2::element_text(angle = 45, hjust = 1))
ggplot2::ggsave(file.path(cfg$dir_figures, "tfr_by_band_residence.png"), p_res,
                width = 11, height = 5, dpi = 300)

# ---- Report ------------------------------------------------------------------------
show <- function(col, title) {
  cat("\n=====", title, "=====\n")
  urban |> dplyr::transmute(band, survey_year, x = round(.data[[col]], 0)) |>
    tidyr::pivot_wider(names_from = survey_year, values_from = x) |>
    as.data.frame() |> print(row.names = FALSE)
}
show("pct_urban_women",    "% of women urban (weighted)")
show("pct_urban_clusters", "% of clusters urban (unweighted)")

for (r in c("Urban", "Rural")) {
  cat("\n===== Five-year TFR,", r, "women =====\n")
  tfr_res |> dplyr::filter(residence == r) |>
    dplyr::transmute(band, survey_year, tfr = round(tfr, 2)) |>
    tidyr::pivot_wider(names_from = survey_year, values_from = tfr) |>
    as.data.frame() |> print(row.names = FALSE)
}
cat("\n===== Small cells (under 300 women or missing age groups) =====\n")
small <- dplyr::filter(tfr_res, small_cell)
if (nrow(small)) print(as.data.frame(small[, c("residence", "survey_year", "band", "n_women")]),
                       row.names = FALSE) else cat("none\n")

log_msg("06_urban_check: done")