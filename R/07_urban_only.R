# =============================================================================
# R/07_urban_only.R — the main graphs again, URBAN women only (v025 == 1)
# -----------------------------------------------------------------------------
# Same methods and style as 03_tfr.R and 05_tfr1_ceb.R, restricted to women
# living in urban clusters:
#   1. Five-year TFR (v208 method): five bands on one panel + 4-panel version
#   2. Age-specific fertility (Figure 2b style): 0-50 vs 200+ km, 2000 vs 2024-25
#   3. One-year TFR, 4-panel             (needs the latest 03_tfr.R output)
#   4. Children ever born, age-standardised, 4-panel   (same)
#
# Few urban women live far from parks, so many far-band cells are small.
# Points from cells with fewer than 300 women are drawn hollow, and the
# report lists them.
#
# Requires: data/interim/cluster_bands.rds, data/interim/women_v208.rds
#
# Outputs (aggregate only: safe for GitHub)
#   output/tables/urban_tfr_by_band.csv, urban_fr5_by_band.csv,
#                 urban_tfr1_by_band.csv, urban_ceb_by_band.csv
#   output/figures/urban_tfr_combined.png, urban_tfr_panels.png,
#                  urban_asfr.png, urban_tfr1_panels.png, urban_ceb_panels.png
#
# Run:   Rscript R/07_urban_only.R
# =============================================================================

source("R/00_setup.R")
log_msg("07_urban_only: start")

wave_labels <- c(`2000` = "2000", `2005` = "2005", `2011` = "2011",
                 `2016` = "2016", `2019` = "2019", `2024` = "2024-25")
age_labels  <- c("15-19", "20-24", "25-29", "30-34", "35-39", "40-44", "45-49")
small_n     <- 300

# ---- 1. Data: urban women with a band ----------------------------------------
for (f in c("cluster_bands.rds", "women_v208.rds")) {
  if (!file.exists(file.path(cfg$dir_interim, f))) {
    if (s3_exists(file.path(cfg$dir_interim, f))) {
      s3_pull(file.path(cfg$dir_interim, f), file.path(cfg$dir_interim, f))
    } else stop(f, " not found: run 02_assign_bands.R and 03_tfr.R first.")
  }
}
clusters <- readRDS(file.path(cfg$dir_interim, "cluster_bands.rds")) |>
  dplyr::select(survey_year, cluster, band = band_main)

women_all <- readRDS(file.path(cfg$dir_interim, "women_v208.rds"))
has_new_vars <- all(c("births_12m", "v201") %in% names(women_all))
if (!has_new_vars) {
  message("NOTE: women_v208.rds is from an older 03_tfr.R, so the one-year TFR and ",
          "children-ever-born graphs are skipped. Run the latest 03_tfr.R to get them.")
}

women <- women_all |>
  dplyr::select(-dplyr::any_of(c("band_main", "band_ddalt"))) |>
  dplyr::left_join(clusters, by = c("survey_year", "v001" = "cluster")) |>
  dplyr::filter(urban, !is.na(band), v013 %in% 1:7) |>
  dplyr::mutate(band = factor(band, levels = cfg$band_labels))
log_msg("Urban women with a band: ", nrow(women))

# ---- 2. Calculations -----------------------------------------------------------------
# Five-year TFR (v208 method)
fr5 <- women |>
  dplyr::group_by(survey_year, band, v013) |>
  dplyr::summarise(FR5_w = stats::weighted.mean(v208, wt), n = dplyr::n(), .groups = "drop")
tfr5 <- fr5 |>
  dplyr::group_by(survey_year, band) |>
  dplyr::summarise(value = sum(FR5_w), n_women = sum(n), n_agegrps = dplyr::n(),
                   .groups = "drop") |>
  dplyr::mutate(small_cell = n_women < small_n | n_agegrps < 7)
readr::write_csv(tfr5, file.path(cfg$dir_tables, "urban_tfr_by_band.csv"))
readr::write_csv(fr5,  file.path(cfg$dir_tables, "urban_fr5_by_band.csv"))

if (has_new_vars) {
  # One-year TFR: 5 x sum of mean births in the last 12 months by age group
  tfr1 <- women |>
    dplyr::group_by(survey_year, band, v013) |>
    dplyr::summarise(FR1_w = stats::weighted.mean(births_12m, wt), n = dplyr::n(),
                     births = sum(births_12m), .groups = "drop") |>
    dplyr::group_by(survey_year, band) |>
    dplyr::summarise(value = 5 * sum(FR1_w), n_women = sum(n), n_births_12m = sum(births),
                     n_agegrps = dplyr::n(), .groups = "drop") |>
    dplyr::mutate(small_cell = n_women < small_n | n_agegrps < 7)
  readr::write_csv(tfr1, file.path(cfg$dir_tables, "urban_tfr1_by_band.csv"))

  # Children ever born, age-standardised to the urban age distribution
  std_age <- women |>
    dplyr::group_by(v013) |> dplyr::summarise(w = sum(wt), .groups = "drop") |>
    dplyr::mutate(std_share = w / sum(w)) |> dplyr::select(v013, std_share)
  ceb <- women |>
    dplyr::group_by(survey_year, band, v013) |>
    dplyr::summarise(ceb = stats::weighted.mean(v201, wt), n = dplyr::n(), .groups = "drop") |>
    dplyr::left_join(std_age, by = "v013") |>
    dplyr::group_by(survey_year, band) |>
    dplyr::summarise(value = sum(ceb * std_share) / sum(std_share),
                     n_women = sum(n), n_agegrps = dplyr::n(), .groups = "drop") |>
    dplyr::mutate(small_cell = n_women < small_n | n_agegrps < 7)
  readr::write_csv(ceb, file.path(cfg$dir_tables, "urban_ceb_by_band.csv"))
}

# ---- 3. Figures (same style as before; hollow points = small cells) ---------------
band_colours   <- setNames(c("black", "grey30", "grey45", "grey60", "grey75"), cfg$band_labels)
band_linetypes <- setNames(c("solid", "dashed", "dotted", "dotdash", "longdash"), cfg$band_labels)
theme_paper <- ggplot2::theme_minimal(base_size = 12) +
  ggplot2::theme(panel.grid.minor   = ggplot2::element_blank(),
                 panel.grid.major.x = ggplot2::element_blank(),
                 plot.title         = ggplot2::element_text(hjust = 0.5),
                 plot.subtitle      = ggplot2::element_text(hjust = 0.5),
                 legend.title       = ggplot2::element_blank(),
                 legend.background  = ggplot2::element_rect(colour = "black", fill = "white"))
x_scale <- ggplot2::scale_x_continuous(breaks = cfg$survey_years,
                                       labels = wave_labels[as.character(cfg$survey_years)])
shape_scale <- ggplot2::scale_shape_manual(
  values = c(`FALSE` = 16, `TRUE` = 1),
  labels = c(`FALSE` = paste0(small_n, "+ women"), `TRUE` = paste0("Under ", small_n, " women")),
  name = NULL)
sub <- "Urban women aged 15 to 49"

plot_combined <- function(d, title) {
  ggplot2::ggplot(d, ggplot2::aes(survey_year, value, colour = band, linetype = band, group = band)) +
    ggplot2::geom_line(linewidth = 0.8) +
    ggplot2::geom_point(ggplot2::aes(shape = small_cell), size = 2) +
    ggplot2::scale_colour_manual(values = band_colours) +
    ggplot2::scale_linetype_manual(values = band_linetypes) +
    shape_scale + x_scale +
    ggplot2::labs(title = title, subtitle = sub, x = NULL, y = NULL) +
    theme_paper + ggplot2::theme(legend.position = "right")
}

plot_panels <- function(d, title) {
  near <- cfg$band_labels[1]
  long <- purrr::map_dfr(cfg$band_labels[-1], function(ctrl) {
    d |> dplyr::filter(band %in% c(near, ctrl)) |>
      dplyr::mutate(panel = paste(near, "vs", ctrl),
                    group = ifelse(band == near, "Near park (0-50 km)", "Comparison band"))
  }) |>
    dplyr::mutate(panel = factor(panel, levels = paste(near, "vs", cfg$band_labels[-1])))
  ggplot2::ggplot(long, ggplot2::aes(survey_year, value, colour = group, linetype = group)) +
    ggplot2::geom_line(linewidth = 0.8) +
    ggplot2::geom_point(ggplot2::aes(shape = small_cell), size = 2) +
    ggplot2::facet_wrap(~ panel, ncol = 2) +
    ggplot2::scale_colour_manual(values = c("Near park (0-50 km)" = "black", "Comparison band" = "grey60")) +
    ggplot2::scale_linetype_manual(values = c("Near park (0-50 km)" = "solid", "Comparison band" = "dashed")) +
    shape_scale + x_scale +
    ggplot2::labs(title = title, subtitle = sub, x = NULL, y = NULL) +
    theme_paper + ggplot2::theme(legend.position = "bottom")
}

plot_asfr <- function(f) {
  first <- min(cfg$survey_years); last <- max(cfg$survey_years)
  far <- cfg$band_labels[length(cfg$band_labels)]
  d <- f |>
    dplyr::filter(survey_year %in% c(first, last), band %in% c(cfg$band_labels[1], far)) |>
    dplyr::mutate(wave = factor(wave_labels[as.character(survey_year)],
                                levels = wave_labels[as.character(c(first, last))]),
                  line = paste(band, wave))
  ggplot2::ggplot(d, ggplot2::aes(v013, FR5_w, colour = wave, linetype = band, group = line)) +
    ggplot2::geom_line(linewidth = 0.8) +
    ggplot2::scale_x_continuous(breaks = 1:7, labels = age_labels) +
    ggplot2::scale_colour_manual(values = setNames(c("black", "grey60"),
                                                   wave_labels[as.character(c(first, last))])) +
    ggplot2::scale_linetype_manual(values = setNames(c("solid", "dashed"), c(cfg$band_labels[1], far))) +
    ggplot2::labs(title = "Age-specific fertility rate (5-year)", subtitle = sub,
                  x = "5-year age group", y = NULL) +
    theme_paper + ggplot2::theme(legend.position = "right")
}

save_fig <- function(p, name, w = 9, h = 7) {
  ggplot2::ggsave(file.path(cfg$dir_figures, name), p, width = w, height = h, dpi = 300)
}
save_fig(plot_combined(tfr5, "Total fertility rate (five-year)"), "urban_tfr_combined.png", 8, 5)
save_fig(plot_panels(tfr5, "Total fertility rate (five-year)"),   "urban_tfr_panels.png")
save_fig(plot_asfr(fr5), "urban_asfr.png", 8, 5)
if (has_new_vars) {
  save_fig(plot_panels(tfr1, "Total fertility rate (one-year)"),        "urban_tfr1_panels.png")
  save_fig(plot_panels(ceb,  "Children ever born (age-standardised)"), "urban_ceb_panels.png")
}
log_msg("Saved ", if (has_new_vars) 5 else 3, " urban figures to ", cfg$dir_figures)

# ---- 4. Report ------------------------------------------------------------------------
show <- function(d, title) {
  cat("\n=====", title, "=====\n")
  d |> dplyr::transmute(band, survey_year, x = round(value, 2)) |>
    tidyr::pivot_wider(names_from = survey_year, values_from = x) |>
    as.data.frame() |> print(row.names = FALSE)
}
show(tfr5, "URBAN women: five-year TFR")
if (has_new_vars) {
  show(tfr1, "URBAN women: one-year TFR")
  show(ceb,  "URBAN women: children ever born, age-standardised")
}
cat("\n===== Urban five-year TFR cells under", small_n, "women =====\n")
small <- dplyr::filter(tfr5, small_cell)
if (nrow(small)) print(as.data.frame(small[, c("survey_year", "band", "n_women")]),
                       row.names = FALSE) else cat("none\n")

log_msg("07_urban_only: done")