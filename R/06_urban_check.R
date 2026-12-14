# =============================================================================
# R/06_urban_check.R — how urban is each distance band?
# -----------------------------------------------------------------------------
# Quick check of the idea that women near parks are mostly urban and women far
# away mostly rural. Two measures, by wave and band:
#   pct_urban_women    – weighted % of women living in urban clusters (v025)
#   pct_urban_clusters – unweighted % of DHS clusters classed urban
#
# Requires: data/interim/cluster_bands.rds, data/interim/women_v208.rds
#
# Outputs (aggregate only: safe for GitHub)
#   output/tables/urban_share_by_band.csv
#   output/figures/urban_share_by_band.png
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

# ---- Report ------------------------------------------------------------------------
show <- function(col, title) {
  cat("\n=====", title, "=====\n")
  urban |> dplyr::transmute(band, survey_year, x = round(.data[[col]], 0)) |>
    tidyr::pivot_wider(names_from = survey_year, values_from = x) |>
    as.data.frame() |> print(row.names = FALSE)
}
show("pct_urban_women",    "% of women urban (weighted)")
show("pct_urban_clusters", "% of clusters urban (unweighted)")

log_msg("06_urban_check: done")