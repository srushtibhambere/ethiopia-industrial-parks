# =============================================================================
# R/05_tfr1_ceb.R — one-year TFR and children ever born, by distance band
# -----------------------------------------------------------------------------
# Two new outcomes, both drawn in the 4-panel format (0-50 km vs each
# comparison band), all women, main specification:
#
# 1. One-year TFR  (same method as the five-year TFR, shorter window)
#      FR1_w(age group) = weighted mean of births in the last 12 months
#                         (births_12m, from the birth history) by v013
#      TFR1_w           = 5 * sum of FR1_w over the 7 age groups
#    The "5 *" is needed here: mean births in ONE year is the annual rate, and
#    each age group spans 5 years. (In the five-year version, mean births in
#    5 years already is ~5 x the annual rate, so no multiplier.)
#    Captures births around the survey date only, so it reacts faster to
#    recent changes, but rests on ~1/5 as many births: expect more noise.
#
# 2. Children ever born (v201), AGE-STANDARDISED
#      Mean v201 within each 5-year age group, then averaged using one fixed
#      age distribution (all women, all waves pooled, weighted). This removes
#      differences in age structure between bands and waves, so a band with
#      more young women does not look less fertile just because its women are
#      younger. The unstandardised mean and the mean at ages 40-49
#      (close to completed fertility) are saved in the table too.
#
# Requires: data/interim/cluster_bands.rds  (02_assign_bands.R)
#           data/interim/women_v208.rds     (03_tfr.R, version with births_12m)
#
# Outputs (aggregate only: safe for GitHub)
#   output/tables/tfr1_by_band.csv
#   output/tables/ceb_by_band.csv
#   output/figures/tfr1_all_main_panels.png
#   output/figures/ceb_all_main_panels.png
#
# Run:   Rscript R/05_tfr1_ceb.R
# =============================================================================

source("R/00_setup.R")
log_msg("05_tfr1_ceb: start")

wave_labels <- c(`2000` = "2000", `2005` = "2005", `2011` = "2011",
                 `2016` = "2016", `2019` = "2019", `2024` = "2024-25")

# ---- 1. Data -----------------------------------------------------------------
for (f in c("cluster_bands.rds", "women_v208.rds")) {
  if (!file.exists(file.path(cfg$dir_interim, f))) {
    if (s3_exists(file.path(cfg$dir_interim, f))) {
      s3_pull(file.path(cfg$dir_interim, f), file.path(cfg$dir_interim, f))
    } else stop(f, " not found: run 02_assign_bands.R and 03_tfr.R first.")
  }
}

women <- readRDS(file.path(cfg$dir_interim, "women_v208.rds"))
if (!all(c("births_12m", "v201") %in% names(women))) {
  stop("women_v208.rds is from an older 03_tfr.R. Replace R/03_tfr.R with the ",
       "latest version and run it again, then re-run this script.")
}

clusters <- readRDS(file.path(cfg$dir_interim, "cluster_bands.rds")) |>
  dplyr::select(survey_year, cluster, band = band_main)

women <- women |>
  dplyr::select(wid, survey_year, v001, wt, v013, v201, births_12m) |>
  dplyr::left_join(clusters, by = c("survey_year", "v001" = "cluster")) |>
  dplyr::filter(!is.na(band), v013 %in% 1:7) |>
  dplyr::mutate(band = factor(band, levels = cfg$band_labels))

# ---- 2. One-year TFR -----------------------------------------------------------
fr1 <- women |>
  dplyr::group_by(survey_year, band, v013) |>
  dplyr::summarise(FR1_w = stats::weighted.mean(births_12m, wt),
                   n = dplyr::n(), births = sum(births_12m), .groups = "drop")
tfr1 <- fr1 |>
  dplyr::group_by(survey_year, band) |>
  dplyr::summarise(value = 5 * sum(FR1_w), n_women = sum(n),
                   n_births_12m = sum(births), .groups = "drop") |>
  dplyr::mutate(small_cell = n_births_12m < 100)
readr::write_csv(tfr1, file.path(cfg$dir_tables, "tfr1_by_band.csv"))

# ---- 3. Children ever born -------------------------------------------------------
# Standard age distribution: weighted share of women in each age group, all
# waves and bands pooled.
std_age <- women |>
  dplyr::group_by(v013) |>
  dplyr::summarise(w = sum(wt), .groups = "drop") |>
  dplyr::mutate(std_share = w / sum(w)) |>
  dplyr::select(v013, std_share)

ceb_age <- women |>
  dplyr::group_by(survey_year, band, v013) |>
  dplyr::summarise(ceb = stats::weighted.mean(v201, wt), n = dplyr::n(),
                   .groups = "drop") |>
  dplyr::left_join(std_age, by = "v013")

ceb <- ceb_age |>
  dplyr::group_by(survey_year, band) |>
  dplyr::summarise(value     = sum(ceb * std_share) / sum(std_share),  # age-standardised
                   ceb_40_49 = stats::weighted.mean(ceb[v013 %in% 6:7], n[v013 %in% 6:7]),
                   n_women   = sum(n), .groups = "drop") |>
  dplyr::left_join(women |>
                     dplyr::group_by(survey_year, band) |>
                     dplyr::summarise(ceb_raw = stats::weighted.mean(v201, wt), .groups = "drop"),
                   by = c("survey_year", "band"))
readr::write_csv(ceb, file.path(cfg$dir_tables, "ceb_by_band.csv"))

# ---- 4. Four-panel figures (same style as 03_tfr.R) -------------------------------
theme_paper <- ggplot2::theme_minimal(base_size = 12) +
  ggplot2::theme(panel.grid.minor   = ggplot2::element_blank(),
                 panel.grid.major.x = ggplot2::element_blank(),
                 plot.title         = ggplot2::element_text(hjust = 0.5),
                 plot.subtitle      = ggplot2::element_text(hjust = 0.5),
                 legend.title       = ggplot2::element_blank(),
                 legend.background  = ggplot2::element_rect(colour = "black", fill = "white"))
x_scale <- ggplot2::scale_x_continuous(breaks = cfg$survey_years,
                                       labels = wave_labels[as.character(cfg$survey_years)])

plot_panels <- function(d, title, subtitle) {
  near <- cfg$band_labels[1]
  long <- purrr::map_dfr(cfg$band_labels[-1], function(ctrl) {
    d |> dplyr::filter(band %in% c(near, ctrl)) |>
      dplyr::mutate(panel = paste(near, "vs", ctrl),
                    group = ifelse(band == near, "Near park (0-50 km)", "Comparison band"))
  }) |>
    dplyr::mutate(panel = factor(panel, levels = paste(near, "vs", cfg$band_labels[-1])))
  ggplot2::ggplot(long, ggplot2::aes(survey_year, value, colour = group, linetype = group)) +
    ggplot2::geom_line(linewidth = 0.8) + ggplot2::geom_point(size = 2) +
    ggplot2::facet_wrap(~ panel, ncol = 2) +
    ggplot2::scale_colour_manual(values = c("Near park (0-50 km)" = "black", "Comparison band" = "grey60")) +
    ggplot2::scale_linetype_manual(values = c("Near park (0-50 km)" = "solid", "Comparison band" = "dashed")) +
    x_scale +
    ggplot2::labs(title = title, subtitle = subtitle, x = NULL, y = NULL) +
    theme_paper + ggplot2::theme(legend.position = "bottom")
}

ggplot2::ggsave(file.path(cfg$dir_figures, "tfr1_all_main_panels.png"),
                plot_panels(tfr1, "Total fertility rate (one-year)", "Women aged 15 to 49"),
                width = 9, height = 7, dpi = 300)
ggplot2::ggsave(file.path(cfg$dir_figures, "ceb_all_main_panels.png"),
                plot_panels(ceb, "Children ever born (age-standardised)", "Women aged 15 to 49"),
                width = 9, height = 7, dpi = 300)
log_msg("Saved 2 figures to ", cfg$dir_figures)

# ---- 5. Report -------------------------------------------------------------------
show <- function(d, col, title) {
  cat("\n=====", title, "=====\n")
  d |> dplyr::transmute(band, survey_year, x = round(.data[[col]], 2)) |>
    tidyr::pivot_wider(names_from = survey_year, values_from = x) |>
    as.data.frame() |> print(row.names = FALSE)
}
show(tfr1, "value",     "One-year TFR")
show(ceb,  "value",     "Children ever born, age-standardised")
show(ceb,  "ceb_raw",   "Children ever born, raw mean (not age-adjusted)")
show(ceb,  "ceb_40_49", "Children ever born, women 40-49")
cat("\n===== One-year TFR cells with fewer than 100 births in the last year =====\n")
small <- dplyr::filter(tfr1, small_cell)
if (nrow(small)) print(as.data.frame(small[, c("survey_year", "band", "n_births_12m")]),
                       row.names = FALSE) else cat("none\n")

log_msg("05_tfr1_ceb: done")