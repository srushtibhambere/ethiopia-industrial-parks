# =============================================================================
# R/03_tfr.R — five-year TFR by DHS wave and distance band, plus figures
# -----------------------------------------------------------------------------
# Two TFR methods are computed:
#
#   v208 method (USED FOR THE FIGURES; same as the RCT paper's Stata code)
#     FR5_w(age group)  = weighted mean of v208 (births in the last 5 years)
#                         among women in that current age group (v013 = 1..7,
#                         15-19 ... 45-49), weight = v005/1e6
#     TFR5_w            = sum of FR5_w over the 7 age groups
#     (Mean births in 5 years is ~5 x the annual rate, so the plain sum is the
#      TFR. Age is the woman's age at interview, not at each birth.)
#
#   DHS standard method (validation + comparison)
#     Births and woman-years of exposure in the window before the interview by
#     age AT BIRTH, from the birth history (b3_*). TFR = 5 * sum(ASFR).
#     With a 36-month window this reproduces the published national TFR, which
#     checks that the data are read correctly.
#
#   Ethiopian DHS dates are in the Ethiopian calendar, but all dates in each
#   calculation use the same calendar, so TFRs are unaffected.
#
# Sample: all women with a geocoded cluster.
# Bands: band_main (Dire Dawa at the RCT paper's point).
#
# Outputs (aggregate only: safe for GitHub)
#   output/tables/tfr_validation.csv     national DHS-method TFR vs published
#   output/tables/tfr_by_band.csv        both methods, women/births per cell
#   output/tables/fr5_by_band.csv        FR5_w by age group (v208 method)
#   output/figures/tfr_<sample>_<spec>_combined.png   Figure 2a style, 5 bands
#   output/figures/tfr_<sample>_<spec>_panels.png     0-50 km vs each control
#   output/figures/asfr_<sample>_<spec>.png           Figure 2b style
# Off GitHub:
#   data/interim/tfr_components.rds
#
# Run:   Rscript R/03_tfr.R
# =============================================================================

source("R/00_setup.R")
log_msg("03_tfr: start")

# Published national TFRs (3 years before the survey, women 15-49), from the
# DHS final / key indicator reports. Used only to validate the calculation.
published_tfr <- c(`2000` = 5.5, `2005` = 5.4, `2011` = 4.8,
                   `2016` = 4.6, `2019` = 4.1, `2024` = 4.0)
wave_labels <- c(`2000` = "2000", `2005` = "2005", `2011` = "2011",
                 `2016` = "2016", `2019` = "2019", `2024` = "2024-25")

# ---- 1. Read the women's files (only the columns we need) --------------------
manifest <- readr::read_csv("output/tables/dhs_manifest.csv", show_col_types = FALSE) |>
  dplyr::filter(FileType == "Individual Recode", SurveyYear %in% cfg$survey_years)

read_ir <- function(file_name, year) {
  stem <- tools::file_path_sans_ext(file_name)
  zip  <- list.files(cfg$dir_dhs_raw, pattern = paste0("^", stem, "\\.zip$"),
                     recursive = TRUE, full.names = TRUE, ignore.case = TRUE)
  if (length(zip) == 0) stop("IR zip not found for ", file_name)
  exdir <- file.path(tempdir(), stem)
  utils::unzip(zip[1], exdir = exdir)
  dta <- list.files(exdir, pattern = "\\.dta$", recursive = TRUE,
                    full.names = TRUE, ignore.case = TRUE)
  if (length(dta) == 0) stop("No .dta inside ", zip[1])

  d <- haven::read_dta(dta[1], col_select = c(dplyr::any_of(
         c("v001", "v005", "v008", "v011", "v013", "v024", "v025", "v201", "v208")),
         dplyr::starts_with("b3_")))
  d |>
    dplyr::mutate(
      survey_year = as.integer(year),
      region      = as.character(haven::as_factor(v024)),
      urban       = as.integer(haven::zap_labels(v025)) == 1,
      wt          = as.numeric(v005) / 1e6,
      dplyr::across(c(v001, v008, v011, v013, v201, v208, dplyr::starts_with("b3_")),
                    ~ as.numeric(haven::zap_labels(.x)))
    ) |>
    dplyr::select(-v005, -v024, -v025) |>
    dplyr::mutate(wid = paste(year, dplyr::row_number(), sep = "_"))
}

women <- purrr::map2(manifest$FileName, manifest$SurveyYear, function(f, y) {
  log_msg("Reading ", f, " (", y, ")")
  read_ir(f, y)
})
names(women) <- manifest$SurveyYear

# ---- 2. Births and exposure per woman and age group ---------------------------
# Expands each woman to one row per month of the window (fine in memory:
# ~20k women x 60 months per wave).
components <- function(w, period) {
  b3cols <- grep("^b3_", names(w), value = TRUE)

  exposure <- w |>
    dplyr::select(wid, v008, v011) |>
    tidyr::uncount(period, .id = "k") |>
    dplyr::mutate(m = v008 - k,                    # months v008-1 ... v008-period
                  age = (m - v011) %/% 12) |>
    dplyr::filter(age >= 15, age <= 49) |>
    dplyr::mutate(agegrp = age %/% 5 * 5) |>      # 15, 20, ..., 45
    dplyr::count(wid, agegrp, name = "exp_months")

  births <- w |>
    dplyr::select(wid, v008, v011, dplyr::all_of(b3cols)) |>
    tidyr::pivot_longer(dplyr::all_of(b3cols), values_to = "b3", values_drop_na = TRUE) |>
    dplyr::filter(b3 >= v008 - period, b3 <= v008 - 1) |>
    dplyr::mutate(age = (b3 - v011) %/% 12) |>
    dplyr::filter(age >= 15, age <= 49) |>
    dplyr::mutate(agegrp = age %/% 5 * 5) |>
    dplyr::count(wid, agegrp, name = "births")

  dplyr::full_join(exposure, births, by = c("wid", "agegrp")) |>
    dplyr::mutate(exp_months = dplyr::coalesce(exp_months, 0L),
                  births     = dplyr::coalesce(births, 0L))
}

# Aggregate components into ASFRs and TFR for any grouping.
tfr_table <- function(comp, ...) {
  asfr <- comp |>
    dplyr::group_by(..., agegrp) |>
    dplyr::summarise(births_w = sum(wt * births),
                     exp_w    = sum(wt * exp_months) / 12,
                     n_births = sum(births),
                     .groups  = "drop") |>
    dplyr::mutate(asfr = births_w / exp_w)
  tfr <- asfr |>
    dplyr::group_by(...) |>
    dplyr::summarise(tfr = 5 * sum(asfr), n_births = sum(n_births),
                     n_agegrps = dplyr::n(), .groups = "drop")
  list(asfr = asfr, tfr = tfr)
}

attach_vars <- function(comp, w) {
  dplyr::left_join(comp, dplyr::select(w, wid, survey_year, v001, wt, region, urban),
                   by = "wid")
}

# ---- 3. Validation: national 3-year TFR vs published --------------------------
comp36 <- purrr::map_dfr(women, ~ attach_vars(components(.x, 36), .x))
val <- tfr_table(comp36, survey_year)$tfr |>
  dplyr::mutate(published  = unname(published_tfr[as.character(survey_year)]),
                difference = round(tfr - published, 2),
                tfr        = round(tfr, 2))
readr::write_csv(val, file.path(cfg$dir_tables, "tfr_validation.csv"))
cat("\n===== VALIDATION: national 3-year TFR vs DHS published =====\n")
print(as.data.frame(val[, c("survey_year", "tfr", "published", "difference")]), row.names = FALSE)
if (any(abs(val$difference) > 0.15, na.rm = TRUE)) {
  warning("Some waves differ from the published TFR by more than 0.15: check before ",
          "trusting the band results.")
} else {
  log_msg("Validation passed: all waves within 0.15 of published TFR")
}

# ---- 4. Five-year TFR by band (both methods) --------------------------------
clusters <- readRDS(file.path(cfg$dir_interim, "cluster_bands.rds")) |>
  dplyr::select(survey_year, cluster, band_main)

# Woman-level file for the v208 method
# Births in the last n months (0 to n-1 months before the interview, counting
# the interview month, the same definition as DHS v208/v209), from the birth
# history. births_12m feeds the one-year TFR in 05_tfr1_ceb.R; births_60m is a
# check that the birth history reproduces v208.
births_last <- function(w, n) {
  b3 <- as.matrix(w[, grep("^b3_", names(w)), drop = FALSE])
  gap <- w$v008 - b3
  rowSums(!is.na(gap) & gap >= 0 & gap < n)
}
women_df <- dplyr::bind_rows(lapply(women, function(w)
                w |>
                  dplyr::mutate(births_12m = births_last(w, 12),
                                births_60m = births_last(w, 60)) |>
                  dplyr::select(wid, survey_year, v001, wt, region, urban, v013,
                                v201, v208, births_12m, births_60m))) |>
  dplyr::left_join(clusters, by = c("survey_year", "v001" = "cluster"))

agree <- round(100 * mean(women_df$births_60m == women_df$v208, na.rm = TRUE), 1)
log_msg("Birth-history check: births in last 60 months = v208 for ", agree, "% of women")

# Saved for later scripts (04, 05) so they don't re-read the IR files.
saveRDS(women_df, file.path(cfg$dir_interim, "women_v208.rds"))
s3_push(file.path(cfg$dir_interim, "women_v208.rds"),
        file.path(cfg$dir_interim, "women_v208.rds"))

# Birth-history components for the DHS method (60-month window)
comp60 <- purrr::map_dfr(women, ~ attach_vars(components(.x, cfg$tfr_period), .x)) |>
  dplyr::left_join(clusters, by = c("survey_year", "v001" = "cluster"))
saveRDS(comp60, file.path(cfg$dir_interim, "tfr_components.rds"))
s3_push(file.path(cfg$dir_interim, "tfr_components.rds"),
        file.path(cfg$dir_interim, "tfr_components.rds"))

n_nogps <- sum(is.na(women_df$band_main))
log_msg("Women without a geocoded cluster (excluded from band TFRs): ", n_nogps)

# v208 method, exactly as in the Stata code
v208_tables <- function(d, ...) {
  fr5 <- d |>
    dplyr::filter(v013 %in% 1:7) |>
    dplyr::group_by(..., v013) |>
    dplyr::summarise(FR5_w = stats::weighted.mean(v208, wt), n = dplyr::n(), .groups = "drop")
  tfr <- fr5 |>
    dplyr::group_by(...) |>
    dplyr::summarise(TFR5_w = sum(FR5_w), n_women = sum(n),
                     n_agegrps = dplyr::n(), .groups = "drop")
  list(fr5 = fr5, tfr = tfr)
}

samples <- list(all = function(d) d)
specs <- c(main = "band_main")

results <- list(); fr5s <- list()
for (s in names(samples)) for (sp in names(specs)) {
  bv <- specs[[sp]]
  dw <- samples[[s]](women_df) |> dplyr::filter(!is.na(.data[[bv]])) |>
    dplyr::mutate(band = .data[[bv]])
  dc <- samples[[s]](comp60)   |> dplyr::filter(!is.na(.data[[bv]])) |>
    dplyr::mutate(band = .data[[bv]])

  v <- v208_tables(dw, survey_year, band)
  dhs <- tfr_table(dc, survey_year, band)$tfr |>
    dplyr::select(survey_year, band, tfr_dhs = tfr, n_births_dhs = n_births)

  results[[paste(s, sp)]] <- v$tfr |>
    dplyr::left_join(dhs, by = c("survey_year", "band")) |>
    dplyr::mutate(sample = s, spec = sp)
  fr5s[[paste(s, sp)]] <- dplyr::mutate(v$fr5, sample = s, spec = sp)
}
tfr_all <- dplyr::bind_rows(results) |>
  dplyr::mutate(band = factor(band, levels = cfg$band_labels),
                tfr = TFR5_w,                 # figures use the v208 method
                small_cell = n_women < 300) |>
  dplyr::select(sample, spec, survey_year, band, tfr, tfr_dhs, n_women,
                n_births_dhs, n_agegrps, small_cell) |>
  dplyr::arrange(sample, spec, band, survey_year)
fr5_all <- dplyr::bind_rows(fr5s) |>
  dplyr::mutate(band = factor(band, levels = cfg$band_labels))
readr::write_csv(tfr_all, file.path(cfg$dir_tables, "tfr_by_band.csv"))
readr::write_csv(fr5_all, file.path(cfg$dir_tables, "fr5_by_band.csv"))

# ---- 5. Figures -------------------------------------------------------------------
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

sample_titles <- c(all = "All women")
spec_titles   <- c(main = "")

plot_combined <- function(d, s, sp) {
  ggplot2::ggplot(d, ggplot2::aes(survey_year, tfr, colour = band, linetype = band, group = band)) +
    ggplot2::geom_line(linewidth = 0.8) + ggplot2::geom_point(size = 2) +
    ggplot2::scale_colour_manual(values = band_colours) +
    ggplot2::scale_linetype_manual(values = band_linetypes) +
    x_scale +
    ggplot2::labs(title = "Total fertility rate (five-year)",
                  subtitle = paste0("Women aged 15 to 49 | ", sample_titles[[s]], spec_titles[[sp]]),
                  x = NULL, y = NULL) +
    theme_paper + ggplot2::theme(legend.position = "right")
}

plot_panels <- function(d, s, sp) {
  near <- cfg$band_labels[1]
  long <- purrr::map_dfr(cfg$band_labels[-1], function(ctrl) {
    d |> dplyr::filter(band %in% c(near, ctrl)) |>
      dplyr::mutate(panel = paste(near, "vs", ctrl),
                    group = ifelse(band == near, "Near park (0-50 km)", "Comparison band"))
  }) |>
    dplyr::mutate(panel = factor(panel, levels = paste(near, "vs", cfg$band_labels[-1])))
  ggplot2::ggplot(long, ggplot2::aes(survey_year, tfr, colour = group, linetype = group)) +
    ggplot2::geom_line(linewidth = 0.8) + ggplot2::geom_point(size = 2) +
    ggplot2::facet_wrap(~ panel, ncol = 2) +
    ggplot2::scale_colour_manual(values = c("Near park (0-50 km)" = "black", "Comparison band" = "grey60")) +
    ggplot2::scale_linetype_manual(values = c("Near park (0-50 km)" = "solid", "Comparison band" = "dashed")) +
    x_scale +
    ggplot2::labs(title = "Total fertility rate (five-year)",
                  subtitle = paste0("Women aged 15 to 49 | ", sample_titles[[s]], spec_titles[[sp]]),
                  x = NULL, y = NULL) +
    theme_paper + ggplot2::theme(legend.position = "bottom")
}

# Figure 2b style: FR5_w by age group, near band (solid) vs farthest band
# (dashed), first wave (black) vs last wave (grey).
age_labels <- c("15-19", "20-24", "25-29", "30-34", "35-39", "40-44", "45-49")
plot_asfr <- function(f, s, sp) {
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
    ggplot2::labs(title = "Age-specific fertility rate (5-year)",
                  subtitle = paste0(sample_titles[[s]], spec_titles[[sp]]),
                  x = "5-year age group", y = NULL) +
    theme_paper + ggplot2::theme(legend.position = "right")
}

for (s in names(samples)) for (sp in names(specs)) {
  d <- dplyr::filter(tfr_all, sample == s, spec == sp)
  stub <- file.path(cfg$dir_figures, paste0("tfr_", s, "_", sp))
  ggplot2::ggsave(paste0(stub, "_combined.png"), plot_combined(d, s, sp), width = 8, height = 5, dpi = 300)
  ggplot2::ggsave(paste0(stub, "_panels.png"),   plot_panels(d, s, sp),   width = 9, height = 7, dpi = 300)
  ggplot2::ggsave(file.path(cfg$dir_figures, paste0("asfr_", s, "_", sp, ".png")),
                  plot_asfr(dplyr::filter(fr5_all, sample == s, spec == sp), s, sp),
                  width = 8, height = 5, dpi = 300)
}
log_msg("Saved ", 3 * length(samples) * length(specs), " figures to ", cfg$dir_figures)

# ---- 6. Report --------------------------------------------------------------------
cat("\n===== FIVE-YEAR TFR BY BAND (main spec, v208 method = figures) =====\n")
for (s in names(samples)) {
  cat("\n--", sample_titles[[s]], "--\n")
  tfr_all |>
    dplyr::filter(sample == s, spec == "main") |>
    dplyr::select(band, survey_year, tfr) |>
    dplyr::mutate(tfr = round(tfr, 2)) |>
    tidyr::pivot_wider(names_from = survey_year, values_from = tfr) |>
    as.data.frame() |> print(row.names = FALSE)
}
cat("\n===== Method check, all women, main spec: v208 vs DHS standard (5-year) =====\n")
tfr_all |>
  dplyr::filter(sample == "all", spec == "main") |>
  dplyr::transmute(band, survey_year, v208 = round(tfr, 2), dhs = round(tfr_dhs, 2)) |>
  as.data.frame() |> print(row.names = FALSE)

cat("\n===== Cells with fewer than 300 women (interpret with care) =====\n")
small <- dplyr::filter(tfr_all, small_cell)
if (nrow(small)) print(as.data.frame(small[, c("sample", "spec", "survey_year", "band", "n_women")]),
                       row.names = FALSE) else cat("none\n")

log_msg("03_tfr: done")