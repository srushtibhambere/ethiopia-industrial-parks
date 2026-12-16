# =============================================================================
# R/08_by_park.R — which parks drive the pattern?
# -----------------------------------------------------------------------------
# Parks at the same place are merged into one "site":
#   Addis Ababa area = Bole Lemi I, Bole Lemi II, Huajian, Eastern
#   Dire Dawa        = Dire Dawa IP (paper's point), CCECC Dire Dawa
#   Mekelle          = Mekelle IP, Velocity
#   every other park = its own site
# Each DHS cluster belongs to the site of its nearest park (02_assign_bands.R).
#
# A. SITE-BY-SITE graphs
#    Within each site's catchment, five-year TFR (v208 method) by distance
#    band (set by fine_breaks below, default 0-20, 20-40, 40-60, 60+ km).
#    One small panel per site; the panel title lists each park and its
#    opening year, and dashed vertical lines mark the opening years.
#    Hollow points = fewer than 300 women: most
#    sites outside Addis, Dire Dawa and Hawassa are thin, and finer bands make
#    every cell smaller.
#
# B. DISTANCE GRADIENT, all sites pooled
#    Five-year TFR by the fine bands, all sites together: does fertility rise
#    steadily with distance, or is there a jump right next to the parks?
#
# ---- Settings ----------------------------------------------------------------
restrict    <- "all"                   # "all", "rural" or "urban"
fine_breaks <- c(0, 20, 40, 60, Inf)   # km; bands for A and B (last one open-ended)
#
# Requires: data/interim/cluster_bands.rds, data/interim/women_v208.rds
#
# Outputs (aggregate only: safe for GitHub), suffix = sample:
#   output/tables/park_sites.csv
#   output/tables/bypark_counts_<sample>.csv     women per site x band x wave
#   output/tables/bypark_tfr_<sample>.csv        A: TFR per site x band x wave
#   output/figures/bypark_sites_<sample>.png     A
#   output/tables/bypark_gradient_<sample>.csv   B
#   output/figures/bypark_gradient_<sample>.png  B
#
# Run:   Rscript R/08_by_park.R
# =============================================================================

source("R/00_setup.R")
log_msg("08_by_park: start (sample = ", restrict, ")")
stopifnot(restrict %in% c("all", "rural", "urban"))

wave_labels <- c(`2000` = "2000", `2005` = "2005", `2011` = "2011",
                 `2016` = "2016", `2019` = "2019", `2024` = "2024-25")
small_n <- 300

# ---- 1. Sites -----------------------------------------------------------------
site_of <- c(
  "Bole Lemi I"                     = "Addis Ababa area",
  "Bole Lemi II Industrial Park"    = "Addis Ababa area",
  "Huajian Industrial Park"         = "Addis Ababa area",
  "Eastern Industrial Park"         = "Addis Ababa area",
  "Dire Dawa Industrial Park"       = "Dire Dawa",
  "CCECC Dire Dawa Industrial Park" = "Dire Dawa",
  "Mekelle Industrial Park"         = "Mekelle",
  "Velocity Park"                   = "Mekelle"
)
parks <- readr::read_csv(cfg$parks_file, show_col_types = FALSE) |>
  dplyr::mutate(site = dplyr::coalesce(unname(site_of[park_name]),
                                       sub(" Industrial Park$", "", park_name)))
readr::write_csv(dplyr::select(parks, park_name, year_open, site),
                 file.path(cfg$dir_tables, "park_sites.csv"))

# ---- 2. Data ----------------------------------------------------------------------
for (f in c("cluster_bands.rds", "women_v208.rds")) {
  if (!file.exists(file.path(cfg$dir_interim, f))) {
    if (s3_exists(file.path(cfg$dir_interim, f))) {
      s3_pull(file.path(cfg$dir_interim, f), file.path(cfg$dir_interim, f))
    } else stop(f, " not found: run 02_assign_bands.R and 03_tfr.R first.")
  }
}
clusters <- readRDS(file.path(cfg$dir_interim, "cluster_bands.rds")) |>
  dplyr::select(survey_year, cluster, nearest_park, dist_main) |>
  dplyr::left_join(dplyr::select(parks, park_name, site), by = c("nearest_park" = "park_name"))

women <- readRDS(file.path(cfg$dir_interim, "women_v208.rds")) |>
  dplyr::select(wid, survey_year, v001, wt, urban, v013, v208) |>
  dplyr::left_join(clusters, by = c("survey_year", "v001" = "cluster")) |>
  dplyr::filter(!is.na(site), v013 %in% 1:7)
if (restrict == "rural") women <- dplyr::filter(women, !urban)
if (restrict == "urban") women <- dplyr::filter(women, urban)

# Fine band labels from the breaks, e.g. "0-20 km", ..., "60+ km"
nb <- length(fine_breaks)
fine_labels <- c(paste0(fine_breaks[-c(nb - 1, nb)], "-", fine_breaks[-c(1, nb)], " km"),
                 paste0(fine_breaks[nb - 1], "+ km"))
women <- women |>
  dplyr::mutate(band_fine = cut(dist_main, breaks = fine_breaks, labels = fine_labels,
                                right = FALSE, include.lowest = TRUE))

# Greys from black to light, and a linetype per band
fine_colours   <- setNames(grDevices::gray(seq(0, 0.75, length.out = length(fine_labels))), fine_labels)
fine_linetypes <- setNames(rep(c("solid", "dashed", "dotted", "dotdash", "longdash", "twodash"),
                               length.out = length(fine_labels)), fine_labels)

# v208 TFR for any grouping
tfr_v208 <- function(d, ...) {
  d |>
    dplyr::group_by(..., v013) |>
    dplyr::summarise(FR5_w = stats::weighted.mean(v208, wt), n = dplyr::n(), .groups = "drop") |>
    dplyr::group_by(...) |>
    dplyr::summarise(tfr = sum(FR5_w), n_women = sum(n), n_agegrps = dplyr::n(),
                     .groups = "drop") |>
    dplyr::mutate(small_cell = n_women < small_n | n_agegrps < 7)
}

# ---- 3. A: site-by-site ------------------------------------------------------------
counts <- women |>
  dplyr::count(site, band_fine, survey_year, name = "n_women") |>
  tidyr::pivot_wider(names_from = survey_year, values_from = n_women, values_fill = 0) |>
  dplyr::arrange(site, band_fine)
readr::write_csv(counts, file.path(cfg$dir_tables, paste0("bypark_counts_", restrict, ".csv")))

site_tfr <- tfr_v208(women, site, survey_year, band_fine)
readr::write_csv(site_tfr, file.path(cfg$dir_tables, paste0("bypark_tfr_", restrict, ".csv")))

# Order panels by number of women within 50 km (largest first)
site_order <- women |> dplyr::filter(dist_main < 50) |> dplyr::count(site, sort = TRUE) |> dplyr::pull(site)
site_order <- c(site_order, setdiff(unique(women$site), site_order))
# Panel titles: site name + each park with its opening year (wrapped)
short_name <- function(x) sub(" Industrial Park$", "", x)
site_info <- parks |>
  dplyr::mutate(year_num = as.integer(stringr::str_extract(year_open, "\\d{4}"))) |>
  dplyr::arrange(site, year_num) |>
  dplyr::group_by(site) |>
  dplyr::summarise(
    parks_txt = if (dplyr::n() == 1) paste("opened", year_open[1])
                else paste(paste(short_name(park_name), year_open), collapse = ", "),
    .groups = "drop") |>
  dplyr::mutate(site_label = paste0(site, "\n",
                                    vapply(parks_txt, function(t) paste(strwrap(t, 45), collapse = "\n"),
                                           character(1))))
label_order <- site_info$site_label[match(site_order, site_info$site)]

site_tfr <- site_tfr |>
  dplyr::left_join(dplyr::select(site_info, site, site_label), by = "site") |>
  dplyr::mutate(site_label = factor(site_label, levels = label_order))

# Dashed vertical line at each park's opening year (2021+ drawn at 2021)
open_lines <- parks |>
  dplyr::mutate(year_num = as.integer(stringr::str_extract(year_open, "\\d{4}"))) |>
  dplyr::distinct(site, year_num) |>
  dplyr::left_join(dplyr::select(site_info, site, site_label), by = "site") |>
  dplyr::filter(site %in% site_order) |>
  dplyr::mutate(site_label = factor(site_label, levels = label_order))

theme_paper <- ggplot2::theme_minimal(base_size = 11) +
  ggplot2::theme(panel.grid.minor   = ggplot2::element_blank(),
                 panel.grid.major.x = ggplot2::element_blank(),
                 plot.title         = ggplot2::element_text(hjust = 0.5),
                 plot.subtitle      = ggplot2::element_text(hjust = 0.5),
                 legend.title       = ggplot2::element_blank(),
                 legend.position    = "bottom",
                 axis.text.x        = ggplot2::element_text(angle = 45, hjust = 1))
x_scale <- ggplot2::scale_x_continuous(breaks = cfg$survey_years,
                                       labels = wave_labels[as.character(cfg$survey_years)])
shape_scale <- ggplot2::scale_shape_manual(
  values = c(`FALSE` = 16, `TRUE` = 1),
  labels = c(`FALSE` = paste0(small_n, "+ women"), `TRUE` = paste0("Under ", small_n, " women")),
  name = NULL)
sample_txt <- c(all = "All women", rural = "Rural women", urban = "Urban women")[[restrict]]

pA <- ggplot2::ggplot(site_tfr, ggplot2::aes(survey_year, tfr, colour = band_fine,
                                             linetype = band_fine, group = band_fine)) +
  ggplot2::geom_vline(data = open_lines, ggplot2::aes(xintercept = year_num),
                      linetype = "dashed", colour = "grey55", linewidth = 0.4,
                      inherit.aes = FALSE) +
  ggplot2::geom_line(linewidth = 0.7) +
  ggplot2::geom_point(ggplot2::aes(shape = small_cell), size = 1.8) +
  ggplot2::facet_wrap(~ site_label, ncol = 3) +
  ggplot2::scale_colour_manual(values = fine_colours) +
  ggplot2::scale_linetype_manual(values = fine_linetypes) +
  shape_scale + x_scale +
  ggplot2::labs(title = "Total fertility rate (five-year) by park site",
                subtitle = paste0(sample_txt, " aged 15 to 49; clusters assigned to nearest park; ",
                                  "dashed lines = park opening years"),
                x = NULL, y = NULL) +
  theme_paper + ggplot2::theme(strip.text = ggplot2::element_text(size = 8))
n_sites <- length(site_order)
ggplot2::ggsave(file.path(cfg$dir_figures, paste0("bypark_sites_", restrict, ".png")), pA,
                width = 10, height = 3 * ceiling(n_sites / 3) + 1.2, dpi = 300)

# ---- 4. B: distance gradient, all sites pooled ------------------------------------
gradient <- tfr_v208(women, survey_year, band_fine)
readr::write_csv(gradient, file.path(cfg$dir_tables, paste0("bypark_gradient_", restrict, ".csv")))
pC <- ggplot2::ggplot(gradient, ggplot2::aes(survey_year, tfr, colour = band_fine,
                                             linetype = band_fine, group = band_fine)) +
  ggplot2::geom_line(linewidth = 0.8) +
  ggplot2::geom_point(ggplot2::aes(shape = small_cell), size = 2) +
  ggplot2::scale_colour_manual(values = fine_colours) +
  ggplot2::scale_linetype_manual(values = fine_linetypes) +
  shape_scale + x_scale +
  ggplot2::labs(title = "Total fertility rate (five-year) by distance to nearest park",
                subtitle = paste0(sample_txt, " aged 15 to 49; all park sites pooled"),
                x = NULL, y = NULL) +
  theme_paper + ggplot2::theme(legend.position = "right")
ggplot2::ggsave(file.path(cfg$dir_figures, paste0("bypark_gradient_", restrict, ".png")), pC,
                width = 8, height = 5, dpi = 300)
log_msg("Saved 2 figures to ", cfg$dir_figures)

# ---- 5. Report ----------------------------------------------------------------------------
cat("\n===== Women per site and band, by wave (", sample_txt, ") =====\n", sep = "")
counts |> dplyr::filter(band_fine != fine_labels[length(fine_labels)]) |>
  as.data.frame() |> print(row.names = FALSE)

cat("\n===== B: TFR by distance band, all sites pooled =====\n")
gradient |> dplyr::transmute(band_fine, survey_year, tfr = round(tfr, 2)) |>
  tidyr::pivot_wider(names_from = survey_year, values_from = tfr) |>
  as.data.frame() |> print(row.names = FALSE)

log_msg("08_by_park: done")