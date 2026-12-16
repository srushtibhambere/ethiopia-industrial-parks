# =============================================================================
# R/10_employment.R — female wage employment by distance band and by park site
# -----------------------------------------------------------------------------
# Outcome: wagejob, defined exactly as in the replication package (Stata):
#     gen wagejob = .
#     replace wagejob = 1 if v719==2 & v741==1
#     recode wagejob (.=0) if v714!=.
#   = 1 if the woman works for someone else (v719 == 2) AND is paid in cash
#       only (v741 == 1)
#   = 0 for every other woman who answered the work question (v714 not missing)
#   Plotted as the weighted % of women aged 15-49 in wage work.
#
# Waves where v714, v719 or v741 was not collected (the 2019 mini-DHS) are
# DROPPED from this analysis. (The Stata line would silently set everyone in
# such a wave to 0 = 0% wage work.) The x-axis shows only the waves used.
#
# Figures (same style as 03_tfr.R and 08_by_park.R):
#   1. Five bands on one panel, and the 4-panel version (0-50 km vs each band)
#   2. Park by park: one panel per site, fine distance bands, nearby parks
#      merged (merge_km), opening years in titles and as dashed lines
#
# Requires: data/interim/cluster_bands.rds (02), DHS files (01)
#
# Outputs (aggregate only: safe for GitHub)
#   output/tables/wagejob_availability.csv     valid answers per wave
#   output/tables/wagejob_by_band.csv
#   output/tables/wagejob_by_site.csv
#   output/figures/wagejob_combined.png, wagejob_panels.png
#   output/figures/wagejob_bypark_<sample>.png
# Off GitHub: data/interim/women_wagejob.rds
#
# Run:   Rscript R/10_employment.R
# =============================================================================

source("R/00_setup.R")
log_msg("10_employment: start")

# ---- Settings (park-by-park part; same meaning as in 08_by_park.R) -----------
restrict    <- "all"                   # "all", "rural" or "urban"
fine_breaks <- c(0, 20, 40, 60, Inf)   # km bands in the park-by-park figure
merge_km    <- 100                     # parks closer than this form one site

wave_labels <- c(`2000` = "2000", `2005` = "2005", `2011` = "2011",
                 `2016` = "2016", `2019` = "2019", `2024` = "2024-25")
small_n <- 300

# ---- 1. Read the work variables ----------------------------------------------
manifest <- readr::read_csv("output/tables/dhs_manifest.csv", show_col_types = FALSE) |>
  dplyr::filter(FileType == "Individual Recode", SurveyYear %in% cfg$survey_years) |>
  dplyr::arrange(SurveyYear)

read_work <- function(file_name, year) {
  stem <- tools::file_path_sans_ext(file_name)
  zip  <- list.files(cfg$dir_dhs_raw, pattern = paste0("^", stem, "\\.zip$"),
                     recursive = TRUE, full.names = TRUE, ignore.case = TRUE)
  if (length(zip) == 0) stop("IR zip not found for ", file_name)
  exdir <- file.path(tempdir(), stem)
  utils::unzip(zip[1], exdir = exdir)
  dta <- list.files(exdir, pattern = "\\.dta$", recursive = TRUE, full.names = TRUE,
                    ignore.case = TRUE)
  d <- haven::read_dta(dta[1], col_select = dplyr::any_of(
         c("v001", "v005", "v013", "v025", "v714", "v719", "v741")))
  num <- function(nm) if (nm %in% names(d)) as.numeric(haven::zap_labels(d[[nm]])) else rep(NA_real_, nrow(d))
  tibble::tibble(survey_year = as.integer(year),
                 v001 = num("v001"), wt = num("v005") / 1e6, v013 = num("v013"),
                 urban = num("v025") == 1,
                 v714 = num("v714"), v719 = num("v719"), v741 = num("v741"))
}

women <- purrr::map2_dfr(manifest$FileName, manifest$SurveyYear, function(f, y) {
  log_msg("Reading ", f, " (", y, ")"); read_work(f, y)
})

# Availability: share of women with a valid answer, per wave
avail <- women |>
  dplyr::group_by(survey_year) |>
  dplyr::summarise(n_women = dplyr::n(),
                   pct_v714 = round(100 * mean(!is.na(v714)), 1),
                   pct_v719 = round(100 * mean(!is.na(v719)), 1),
                   pct_v741 = round(100 * mean(!is.na(v741)), 1), .groups = "drop") |>
  dplyr::mutate(usable = pct_v714 > 0 & pct_v719 > 0 & pct_v741 > 0)
readr::write_csv(avail, file.path(cfg$dir_tables, "wagejob_availability.csv"))
cat("\n===== Valid answers per wave (% of women) =====\n")
print(as.data.frame(avail), row.names = FALSE)

# ---- 2. wagejob, exactly as in the Stata code ----------------------------------
women <- women |>
  dplyr::left_join(dplyr::select(avail, survey_year, usable), by = "survey_year") |>
  dplyr::mutate(
    wagejob = dplyr::case_when(!usable                          ~ NA_real_,
                               v719 %in% 2 & v741 %in% 1         ~ 1,
                               !is.na(v714)                      ~ 0,
                               TRUE                              ~ NA_real_))
bad_waves <- avail$survey_year[!avail$usable]
emp_years <- setdiff(cfg$survey_years, bad_waves)
if (length(bad_waves)) {
  log_msg("Dropped wave(s) ", paste(bad_waves, collapse = ", "),
          " from wage-work analysis: v714, v719 or v741 not collected.")
}

clusters <- readRDS(file.path(cfg$dir_interim, "cluster_bands.rds")) |>
  dplyr::select(survey_year, cluster, band = band_main, nearest_park, dist_main)
women <- women |>
  dplyr::left_join(clusters, by = c("survey_year", "v001" = "cluster")) |>
  dplyr::filter(!is.na(band), !is.na(wagejob)) |>
  dplyr::mutate(band = factor(band, levels = cfg$band_labels))
saveRDS(women, file.path(cfg$dir_interim, "women_wagejob.rds"))
s3_push(file.path(cfg$dir_interim, "women_wagejob.rds"),
        file.path(cfg$dir_interim, "women_wagejob.rds"))

share <- function(d, ...) {
  d |> dplyr::group_by(...) |>
    dplyr::summarise(value = 100 * stats::weighted.mean(wagejob, wt),
                     n_women = dplyr::n(), .groups = "drop") |>
    dplyr::mutate(small_cell = n_women < small_n)
}

# ---- 3. By distance band (all women) ------------------------------------------------
by_band <- share(women, survey_year, band)
readr::write_csv(by_band, file.path(cfg$dir_tables, "wagejob_by_band.csv"))

band_colours   <- setNames(c("black", "grey30", "grey45", "grey60", "grey75"), cfg$band_labels)
band_linetypes <- setNames(c("solid", "dashed", "dotted", "dotdash", "longdash"), cfg$band_labels)
theme_paper <- ggplot2::theme_minimal(base_size = 12) +
  ggplot2::theme(panel.grid.minor   = ggplot2::element_blank(),
                 panel.grid.major.x = ggplot2::element_blank(),
                 plot.title         = ggplot2::element_text(hjust = 0.5),
                 plot.subtitle      = ggplot2::element_text(hjust = 0.5),
                 legend.title       = ggplot2::element_blank(),
                 legend.background  = ggplot2::element_rect(colour = "black", fill = "white"))
x_scale <- ggplot2::scale_x_continuous(breaks = emp_years,
                                       labels = wave_labels[as.character(emp_years)])
shape_scale <- ggplot2::scale_shape_manual(
  values = c(`FALSE` = 16, `TRUE` = 1),
  labels = c(`FALSE` = paste0(small_n, "+ women"), `TRUE` = paste0("Under ", small_n, " women")),
  name = NULL)
title_txt <- "Women in wage work (%)"
sub_txt   <- paste0("Women aged 15 to 49; works for someone else and paid in cash",
                    if (length(bad_waves)) paste0(" (", paste(bad_waves, collapse = ", "),
                                                  " not collected)") else "")

p_comb <- ggplot2::ggplot(by_band, ggplot2::aes(survey_year, value, colour = band,
                                                linetype = band, group = band)) +
  ggplot2::geom_line(linewidth = 0.8) +
  ggplot2::geom_point(ggplot2::aes(shape = small_cell), size = 2) +
  ggplot2::scale_colour_manual(values = band_colours) +
  ggplot2::scale_linetype_manual(values = band_linetypes) +
  shape_scale + x_scale +
  ggplot2::labs(title = title_txt, subtitle = sub_txt, x = NULL, y = NULL) +
  theme_paper + ggplot2::theme(legend.position = "right")
ggplot2::ggsave(file.path(cfg$dir_figures, "wagejob_combined.png"), p_comb,
                width = 8, height = 5, dpi = 300)

near <- cfg$band_labels[1]
long <- purrr::map_dfr(cfg$band_labels[-1], function(ctrl) {
  by_band |> dplyr::filter(band %in% c(near, ctrl)) |>
    dplyr::mutate(panel = paste(near, "vs", ctrl),
                  group = ifelse(band == near, "Near park (0-50 km)", "Comparison band"))
}) |>
  dplyr::mutate(panel = factor(panel, levels = paste(near, "vs", cfg$band_labels[-1])))
p_pan <- ggplot2::ggplot(long, ggplot2::aes(survey_year, value, colour = group, linetype = group)) +
  ggplot2::geom_line(linewidth = 0.8) +
  ggplot2::geom_point(ggplot2::aes(shape = small_cell), size = 2) +
  ggplot2::facet_wrap(~ panel, ncol = 2) +
  ggplot2::scale_colour_manual(values = c("Near park (0-50 km)" = "black", "Comparison band" = "grey60")) +
  ggplot2::scale_linetype_manual(values = c("Near park (0-50 km)" = "solid", "Comparison band" = "dashed")) +
  shape_scale + x_scale +
  ggplot2::labs(title = title_txt, subtitle = sub_txt, x = NULL, y = NULL) +
  theme_paper + ggplot2::theme(legend.position = "bottom")
ggplot2::ggsave(file.path(cfg$dir_figures, "wagejob_panels.png"), p_pan,
                width = 9, height = 7, dpi = 300)

# ---- 4. Park by park (sites, fine bands) --------------------------------------------
parks <- readr::read_csv(cfg$parks_file, show_col_types = FALSE) |>
  dplyr::mutate(short = sub(" Park$", "", sub(" Industrial Park$", "", park_name)),
                year_num = as.integer(stringr::str_extract(year_open, "\\d{4}")))
D_pk <- matrix(as.numeric(sf::st_distance(sf::st_as_sf(parks, coords = c("lon", "lat"), crs = 4326))) / 1000,
               nrow = nrow(parks))
grp <- seq_len(nrow(parks))
repeat {
  changed <- FALSE
  for (i in seq_len(nrow(parks))) for (j in which(D_pk[i, ] <= merge_km)) {
    if (grp[i] != grp[j]) { grp[grp == max(grp[i], grp[j])] <- min(grp[i], grp[j]); changed <- TRUE }
  }
  if (!changed) break
}
name_site <- function(m) {
  if (length(m) == 1) return(m)
  if ("Bole Lemi I" %in% m) {
    return(if (any(c("Adama", "CCCC Arerti", "Debre Birhan") %in% m))
      "Central corridor (Addis Ababa area and nearby)" else "Addis Ababa area")
  }
  if ("Mekelle" %in% m) return("Mekelle")
  if ("Dire Dawa" %in% m) return("Dire Dawa")
  paste(m, collapse = " + ")
}
site_names <- vapply(split(parks$short, grp), name_site, character(1))
parks$site <- unname(site_names[as.character(grp)])

nb <- length(fine_breaks)
fine_labels <- c(paste0(fine_breaks[-c(nb - 1, nb)], "-", fine_breaks[-c(1, nb)], " km"),
                 paste0(fine_breaks[nb - 1], "+ km"))
fine_colours   <- setNames(grDevices::gray(seq(0, 0.75, length.out = length(fine_labels))), fine_labels)
fine_linetypes <- setNames(rep(c("solid", "dashed", "dotted", "dotdash", "longdash", "twodash"),
                               length.out = length(fine_labels)), fine_labels)

wp <- women |>
  dplyr::left_join(dplyr::select(parks, park_name, site), by = c("nearest_park" = "park_name")) |>
  dplyr::mutate(band_fine = cut(dist_main, breaks = fine_breaks, labels = fine_labels,
                                right = FALSE, include.lowest = TRUE))
if (restrict == "rural") wp <- dplyr::filter(wp, !urban)
if (restrict == "urban") wp <- dplyr::filter(wp, urban)

by_site <- share(wp, site, survey_year, band_fine)
readr::write_csv(by_site, file.path(cfg$dir_tables, paste0("wagejob_by_site_", restrict, ".csv")))

site_order <- wp |> dplyr::filter(dist_main < 50) |> dplyr::count(site, sort = TRUE) |> dplyr::pull(site)
site_order <- c(site_order, setdiff(unique(wp$site), site_order))
site_info <- parks |>
  dplyr::arrange(site, year_num) |>
  dplyr::group_by(site) |>
  dplyr::summarise(parks_txt = if (dplyr::n() == 1) paste("opened", year_open[1])
                               else paste(paste(short, year_open), collapse = ", "),
                   .groups = "drop") |>
  dplyr::mutate(site_label = paste0(site, "\n",
                                    vapply(parks_txt, function(t) paste(strwrap(t, 45), collapse = "\n"),
                                           character(1))))
label_order <- site_info$site_label[match(site_order, site_info$site)]
by_site <- by_site |>
  dplyr::left_join(dplyr::select(site_info, site, site_label), by = "site") |>
  dplyr::mutate(site_label = factor(site_label, levels = label_order))
open_lines <- parks |>
  dplyr::distinct(site, year_num) |>
  dplyr::left_join(dplyr::select(site_info, site, site_label), by = "site") |>
  dplyr::filter(site %in% site_order) |>
  dplyr::mutate(site_label = factor(site_label, levels = label_order))

sample_txt <- c(all = "Women", rural = "Rural women", urban = "Urban women")[[restrict]]
p_site <- ggplot2::ggplot(by_site, ggplot2::aes(survey_year, value, colour = band_fine,
                                                linetype = band_fine, group = band_fine)) +
  ggplot2::geom_vline(data = open_lines, ggplot2::aes(xintercept = year_num),
                      linetype = "dashed", colour = "grey55", linewidth = 0.4, inherit.aes = FALSE) +
  ggplot2::geom_line(linewidth = 0.7) +
  ggplot2::geom_point(ggplot2::aes(shape = small_cell), size = 1.8) +
  ggplot2::facet_wrap(~ site_label, ncol = 3) +
  ggplot2::scale_colour_manual(values = fine_colours) +
  ggplot2::scale_linetype_manual(values = fine_linetypes) +
  shape_scale + x_scale +
  ggplot2::labs(title = paste(title_txt, "by park site"),
                subtitle = paste0(sample_txt, " aged 15 to 49; clusters assigned to nearest park; ",
                                  "dashed lines = park opening years"),
                x = NULL, y = NULL) +
  theme_paper +
  ggplot2::theme(legend.position = "bottom", strip.text = ggplot2::element_text(size = 8),
                 axis.text.x = ggplot2::element_text(angle = 45, hjust = 1),
                 plot.subtitle = ggplot2::element_text(hjust = 0.5, size = 9))
ggplot2::ggsave(file.path(cfg$dir_figures, paste0("wagejob_bypark_", restrict, ".png")), p_site,
                width = 10, height = 3 * ceiling(length(site_order) / 3) + 1.2, dpi = 300)
log_msg("Saved 3 figures to ", cfg$dir_figures)

# ---- 5. Report -------------------------------------------------------------------------
cat("\n===== % of women in wage work, by band =====\n")
by_band |> dplyr::transmute(band, survey_year, pct = round(value, 1)) |>
  tidyr::pivot_wider(names_from = survey_year, values_from = pct) |>
  as.data.frame() |> print(row.names = FALSE)
cat("\n===== % in wage work, women within 20 km of each site =====\n")
by_site |> dplyr::filter(band_fine == fine_labels[1]) |>
  dplyr::transmute(site, survey_year, pct = round(value, 1)) |>
  tidyr::pivot_wider(names_from = survey_year, values_from = pct) |>
  as.data.frame() |> print(row.names = FALSE)

log_msg("10_employment: done")