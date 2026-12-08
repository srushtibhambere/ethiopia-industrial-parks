# =============================================================================
# R/04_tfr_by_cohort.R — five-year TFR by distance band, split by park cohort
# -----------------------------------------------------------------------------
# Parks are split by opening year:
#   early = opened 2008-2016: Eastern, Bole Lemi I, Velocity, Hawassa, Huajian
#           + Mekelle IP (shares Velocity's location; factory jobs there
#             from 2015, so the area is dated by Velocity)
#   late  = opened 2017 or later: the other parks
#
# Each DHS cluster takes the cohort of its single nearest park (from
# 02_assign_bands.R), and keeps its distance band (band_main). So the early
# figure compares women at different distances from early parks, and the late
# figure does the same for late parks.
#
# TFR uses the v208 method (as in 03_tfr.R and the RCT paper's Stata code).
#
# Requires: data/interim/cluster_bands.rds  (02_assign_bands.R)
#           data/interim/women_v208.rds     (03_tfr.R, current version)
#
# Outputs (aggregate only: safe for GitHub)
#   output/tables/cohort_parks.csv            which park is in which cohort
#   output/tables/cohort_bands_clusters.csv   clusters per cohort x band x wave
#   output/tables/tfr_by_cohort.csv           TFR, women per cell
#   output/figures/tfr_cohort_<early|late>_combined.png
#   output/figures/tfr_cohort_<early|late>_panels.png
#
# Run:   Rscript R/04_tfr_by_cohort.R
# =============================================================================

source("R/00_setup.R")
log_msg("04_tfr_by_cohort: start")

wave_labels <- c(`2000` = "2000", `2005` = "2005", `2011` = "2011",
                 `2016` = "2016", `2019` = "2019", `2024` = "2024-25")

# ---- 1. Park cohorts ---------------------------------------------------------
early_cutoff <- 2016   # opened in or before this year = early
parks <- readr::read_csv(cfg$parks_file, show_col_types = FALSE) |>
  dplyr::mutate(year_open_num = as.integer(stringr::str_extract(year_open, "\\d{4}")),
                cohort = dplyr::if_else(year_open_num <= early_cutoff, "early", "late"),
                # Mekelle area dated by Velocity (same coordinates, 2015)
                cohort = dplyr::if_else(park_name == "Mekelle Industrial Park", "early", cohort))
readr::write_csv(dplyr::select(parks, park_id, park_name, year_open, cohort),
                 file.path(cfg$dir_tables, "cohort_parks.csv"))
cat("\n===== Park cohorts =====\n")
print(as.data.frame(dplyr::select(parks, park_name, year_open, cohort)), row.names = FALSE)

cohort_years <- parks |>
  dplyr::group_by(cohort) |>
  dplyr::summarise(first = min(year_open_num), last = max(year_open_num),
                   names = paste(sub(" Industrial Park", "", park_name), collapse = ", "))

# ---- 2. Clusters: cohort of nearest park ---------------------------------------
for (f in c("cluster_bands.rds", "women_v208.rds")) {
  if (!file.exists(file.path(cfg$dir_interim, f))) {
    if (s3_exists(file.path(cfg$dir_interim, f))) {
      s3_pull(file.path(cfg$dir_interim, f), file.path(cfg$dir_interim, f))
    } else stop(f, " not found: run 02_assign_bands.R and 03_tfr.R first.")
  }
}

clusters <- readRDS(file.path(cfg$dir_interim, "cluster_bands.rds")) |>
  dplyr::select(survey_year, cluster, nearest_park, band_main) |>
  dplyr::left_join(dplyr::select(parks, park_name, cohort),
                   by = c("nearest_park" = "park_name"))

cl_tab <- clusters |>
  dplyr::count(cohort, band = band_main, survey_year, name = "n_clusters") |>
  tidyr::pivot_wider(names_from = survey_year, values_from = n_clusters, values_fill = 0)
readr::write_csv(cl_tab, file.path(cfg$dir_tables, "cohort_bands_clusters.csv"))

# ---- 3. TFR (v208 method) by cohort x band x wave ------------------------------
women <- readRDS(file.path(cfg$dir_interim, "women_v208.rds")) |>
  dplyr::select(wid, survey_year, v001, wt, v013, v208) |>
  dplyr::left_join(dplyr::select(clusters, survey_year, cluster, cohort, band = band_main),
                   by = c("survey_year", "v001" = "cluster")) |>
  dplyr::filter(!is.na(band), v013 %in% 1:7)

fr5 <- women |>
  dplyr::group_by(cohort, survey_year, band, v013) |>
  dplyr::summarise(FR5_w = stats::weighted.mean(v208, wt), n = dplyr::n(), .groups = "drop")
tfr <- fr5 |>
  dplyr::group_by(cohort, survey_year, band) |>
  dplyr::summarise(tfr = sum(FR5_w), n_women = sum(n), n_agegrps = dplyr::n(),
                   .groups = "drop") |>
  dplyr::mutate(band = factor(band, levels = cfg$band_labels),
                small_cell = n_women < 300) |>
  dplyr::arrange(cohort, band, survey_year)
readr::write_csv(tfr, file.path(cfg$dir_tables, "tfr_by_cohort.csv"))

# ---- 4. Figures (same style as 03_tfr.R) -----------------------------------------
band_colours   <- setNames(c("black", "grey30", "grey45", "grey60", "grey75"), cfg$band_labels)
band_linetypes <- setNames(c("solid", "dashed", "dotted", "dotdash", "longdash"), cfg$band_labels)
theme_paper <- ggplot2::theme_minimal(base_size = 12) +
  ggplot2::theme(panel.grid.minor   = ggplot2::element_blank(),
                 panel.grid.major.x = ggplot2::element_blank(),
                 plot.title         = ggplot2::element_text(hjust = 0.5),
                 plot.subtitle      = ggplot2::element_text(hjust = 0.5, size = 9),
                 legend.title       = ggplot2::element_blank(),
                 legend.background  = ggplot2::element_rect(colour = "black", fill = "white"))
x_scale <- ggplot2::scale_x_continuous(breaks = cfg$survey_years,
                                       labels = wave_labels[as.character(cfg$survey_years)])

# Grey shading = years in which this cohort's parks opened.
opening_shade <- function(co) {
  yr <- dplyr::filter(cohort_years, cohort == co)
  ggplot2::annotate("rect", xmin = yr$first, xmax = min(yr$last, max(cfg$survey_years)),
                    ymin = -Inf, ymax = Inf, alpha = 0.12)
}
subtitle_for <- function(co) {
  yr <- dplyr::filter(cohort_years, cohort == co)
  paste0(tools::toTitleCase(co), " parks (opened ", yr$first, "-", yr$last, "): ", yr$names,
         "\nWomen aged 15 to 49; shading = opening years; clusters assigned to nearest park")
}

plot_combined <- function(d, co) {
  ggplot2::ggplot(d, ggplot2::aes(survey_year, tfr, colour = band, linetype = band, group = band)) +
    opening_shade(co) +
    ggplot2::geom_line(linewidth = 0.8) + ggplot2::geom_point(size = 2) +
    ggplot2::scale_colour_manual(values = band_colours) +
    ggplot2::scale_linetype_manual(values = band_linetypes) +
    x_scale +
    ggplot2::labs(title = "Total fertility rate (five-year)", subtitle = subtitle_for(co),
                  x = NULL, y = NULL) +
    theme_paper + ggplot2::theme(legend.position = "right")
}

plot_panels <- function(d, co) {
  near <- cfg$band_labels[1]
  long <- purrr::map_dfr(cfg$band_labels[-1], function(ctrl) {
    d |> dplyr::filter(band %in% c(near, ctrl)) |>
      dplyr::mutate(panel = paste(near, "vs", ctrl),
                    group = ifelse(band == near, "Near park (0-50 km)", "Comparison band"))
  }) |>
    dplyr::mutate(panel = factor(panel, levels = paste(near, "vs", cfg$band_labels[-1])))
  ggplot2::ggplot(long, ggplot2::aes(survey_year, tfr, colour = group, linetype = group)) +
    opening_shade(co) +
    ggplot2::geom_line(linewidth = 0.8) + ggplot2::geom_point(size = 2) +
    ggplot2::facet_wrap(~ panel, ncol = 2) +
    ggplot2::scale_colour_manual(values = c("Near park (0-50 km)" = "black", "Comparison band" = "grey60")) +
    ggplot2::scale_linetype_manual(values = c("Near park (0-50 km)" = "solid", "Comparison band" = "dashed")) +
    x_scale +
    ggplot2::labs(title = "Total fertility rate (five-year)", subtitle = subtitle_for(co),
                  x = NULL, y = NULL) +
    theme_paper + ggplot2::theme(legend.position = "bottom")
}

for (co in c("early", "late")) {
  d <- dplyr::filter(tfr, cohort == co)
  stub <- file.path(cfg$dir_figures, paste0("tfr_cohort_", co))
  ggplot2::ggsave(paste0(stub, "_combined.png"), plot_combined(d, co), width = 8, height = 5, dpi = 300)
  ggplot2::ggsave(paste0(stub, "_panels.png"),   plot_panels(d, co),   width = 9, height = 7, dpi = 300)
}
log_msg("Saved 4 cohort figures to ", cfg$dir_figures)

# ---- 5. Report -------------------------------------------------------------------
cat("\n===== Clusters per cohort x band x wave =====\n")
print(as.data.frame(cl_tab), row.names = FALSE)
for (co in c("early", "late")) {
  cat("\n=====", toupper(co), "parks: five-year TFR (v208 method) =====\n")
  tfr |> dplyr::filter(cohort == co) |>
    dplyr::transmute(band, survey_year, tfr = round(tfr, 2)) |>
    tidyr::pivot_wider(names_from = survey_year, values_from = tfr) |>
    as.data.frame() |> print(row.names = FALSE)
}
cat("\n===== Cells with fewer than 300 women (interpret with care) =====\n")
small <- dplyr::filter(tfr, small_cell)
if (nrow(small)) print(as.data.frame(small[, c("cohort", "survey_year", "band", "n_women")]),
                       row.names = FALSE) else cat("none\n")

log_msg("04_tfr_by_cohort: done")