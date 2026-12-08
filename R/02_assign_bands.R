# =============================================================================
# R/02_assign_bands.R — distance from each DHS cluster to the nearest park
# -----------------------------------------------------------------------------
# For every DHS GPS cluster in every wave:
#   1. Reads the cluster coordinates (GE files) and drops missing ones (0,0).
#   2. Computes the great-circle distance to each park in config/parks.csv.
#   3. Assigns the distance band (0-50, 50-100, 100-150, 150-200, 200+ km)
#      three ways:
#        band_main   – nearest of ALL 16 parks (fixed over waves: our main spec)
#        band_ddalt  – same, but Dire Dawa at the IPDC park site instead of
#                      the RCT paper's point (robustness check)
#        band_open   – nearest park already open BEFORE the survey year
#                      (time-varying; for later analyses)
#   4. Flags clusters within 10 km of a band cut-off: DHS displaces cluster
#      points by up to 2 km (urban) / 5 km (rural, 1% up to 10 km), so these
#      could truly belong to the neighbouring band.
#
# Outputs
#   data/interim/cluster_bands.rds        cluster-level file (has coordinates:
#                                         stays off GitHub, backed up to S3)
#   data/interim/cluster_map.png          visual check (off GitHub: shows
#                                         cluster locations)
#   output/tables/bands_clusters.csv      clusters per wave x band (3 specs)
#   output/tables/bands_ddalt_changes.csv clusters that switch band if Dire
#                                         Dawa moves to the park site
#   output/tables/bands_near_park.csv     which park the 0-50 km clusters are near
#   output/tables/clusters_by_region.csv  clusters per wave x region (coverage
#                                         check, e.g. Tigray in 2024-25)
#
# Run:   Rscript R/02_assign_bands.R
# =============================================================================

source("R/00_setup.R")
log_msg("02_assign_bands: start")

# ---- 1. Parks ----------------------------------------------------------------
# year_open like "2021+" becomes 2021.
parks <- readr::read_csv(cfg$parks_file, show_col_types = FALSE) |>
  dplyr::mutate(year_open_num = as.integer(stringr::str_extract(year_open, "\\d{4}")))

# Robustness version: Dire Dawa (park_id 11) at the IPDC park site from OSM.
parks_ddalt <- parks |>
  dplyr::mutate(lat = dplyr::if_else(park_id == 11, 9.621202, lat),
                lon = dplyr::if_else(park_id == 11, 41.727443, lon))

to_sf <- function(df) sf::st_as_sf(df, coords = c("lon", "lat"), crs = 4326, remove = FALSE)
parks_sf       <- to_sf(parks)
parks_ddalt_sf <- to_sf(parks_ddalt)
log_msg("Parks loaded: ", nrow(parks))

# ---- 2. Read the GPS cluster files -------------------------------------------
manifest <- readr::read_csv("output/tables/dhs_manifest.csv", show_col_types = FALSE) |>
  dplyr::filter(FileType == "Geographic Data", SurveyYear %in% cfg$survey_years)

# Return a column if it exists in the file, NA otherwise (older GE files lack some).
col_or_na <- function(df, nm) if (nm %in% names(df)) df[[nm]] else rep(NA, nrow(df))

read_ge <- function(file_name, year) {
  stem <- tools::file_path_sans_ext(file_name)
  zip  <- list.files(cfg$dir_dhs_raw, pattern = paste0("^", stem, "\\.zip$"),
                     recursive = TRUE, full.names = TRUE, ignore.case = TRUE)
  if (length(zip) == 0) stop("GPS zip not found in ", cfg$dir_dhs_raw, " for ", file_name)

  exdir <- file.path(tempdir(), stem)
  utils::unzip(zip[1], exdir = exdir)
  shp <- list.files(exdir, pattern = "\\.shp$", recursive = TRUE,
                    full.names = TRUE, ignore.case = TRUE)
  if (length(shp) == 0) stop("No .shp inside ", zip[1])

  g <- sf::st_read(shp[1], quiet = TRUE) |> sf::st_drop_geometry()
  names(g) <- toupper(names(g))

  tibble::tibble(
    survey_year = as.integer(year),
    cluster     = as.integer(g$DHSCLUST),
    urban_rural = as.character(col_or_na(g, "URBAN_RURA")),   # "U" / "R"
    region_gps  = as.character(col_or_na(g, "ADM1NAME")),
    lat         = as.numeric(g$LATNUM),
    lon         = as.numeric(g$LONGNUM)
  )
}

clusters_all <- purrr::map2_dfr(manifest$FileName, manifest$SurveyYear, read_ge)

# Missing coordinates are stored as 0,0 in DHS GE files.
missing_xy <- with(clusters_all, is.na(lat) | is.na(lon) | (lat == 0 & lon == 0))
log_msg("Clusters read: ", nrow(clusters_all), "; dropped with missing coordinates: ",
        sum(missing_xy))
print(table(wave = clusters_all$survey_year, missing_coords = missing_xy))
clusters <- clusters_all[!missing_xy, ]

# ---- 3. Distances and bands --------------------------------------------------
# Distance matrix (clusters x parks) in km. sf uses great-circle distance for
# lon/lat points.
dist_km <- function(cl, pk_sf) {
  pts <- sf::st_as_sf(cl, coords = c("lon", "lat"), crs = 4326)
  d <- sf::st_distance(pts, pk_sf)
  matrix(as.numeric(d) / 1000, nrow = nrow(d))
}

make_band <- function(d) {
  cut(d, breaks = cfg$band_breaks, labels = cfg$band_labels,
      right = FALSE, include.lowest = TRUE)
}

D       <- dist_km(clusters, parks_sf)
D_ddalt <- dist_km(clusters, parks_ddalt_sf)

# Nearest park among all parks
nearest_idx <- apply(D, 1, which.min)
clusters$dist_main    <- D[cbind(seq_len(nrow(D)), nearest_idx)]
clusters$nearest_park <- parks$park_name[nearest_idx]
clusters$band_main    <- make_band(clusters$dist_main)

# Dire Dawa robustness
clusters$dist_ddalt <- apply(D_ddalt, 1, min)
clusters$band_ddalt <- make_band(clusters$dist_ddalt)

# Time-varying: only parks whose opening year is BEFORE the survey year.
# (Conservative: e.g. Hawassa, opened July 2016, does not count for the 2016
# DHS, whose fieldwork ran Jan-Jun 2016.)
clusters$dist_open <- vapply(seq_len(nrow(clusters)), function(i) {
  open <- parks$year_open_num < clusters$survey_year[i]
  if (any(open)) min(D[i, open]) else NA_real_
}, numeric(1))
clusters$band_open <- make_band(clusters$dist_open)   # NA = no park open yet

# Clusters within 10 km of a band cut-off (could be displaced across it)
cutoffs <- cfg$band_breaks[is.finite(cfg$band_breaks) & cfg$band_breaks > 0]
clusters$near_cutoff <- vapply(clusters$dist_main,
                               function(d) any(abs(d - cutoffs) <= 10), logical(1))

# ---- 4. Save the cluster file (off GitHub) -----------------------------------
out_rds <- file.path(cfg$dir_interim, "cluster_bands.rds")
saveRDS(clusters, out_rds)
s3_push(out_rds, out_rds)
log_msg("Saved ", out_rds, " (", nrow(clusters), " clusters)")

# ---- 5. Summary tables (aggregate: safe for GitHub) --------------------------
count_bands <- function(var) {
  clusters |>
    dplyr::count(survey_year, band = .data[[var]], name = "n_clusters") |>
    dplyr::mutate(spec = var)
}
bands_tab <- dplyr::bind_rows(count_bands("band_main"),
                              count_bands("band_ddalt"),
                              count_bands("band_open")) |>
  tidyr::pivot_wider(names_from = survey_year, values_from = n_clusters, values_fill = 0) |>
  dplyr::arrange(spec, band)
readr::write_csv(bands_tab, file.path(cfg$dir_tables, "bands_clusters.csv"))

ddalt_changes <- clusters |>
  dplyr::filter(band_main != band_ddalt) |>
  dplyr::count(survey_year, from = band_main, to = band_ddalt, name = "n_clusters")
readr::write_csv(ddalt_changes, file.path(cfg$dir_tables, "bands_ddalt_changes.csv"))

near_park <- clusters |>
  dplyr::filter(band_main == cfg$band_labels[1]) |>
  dplyr::count(nearest_park, survey_year, name = "n_clusters") |>
  tidyr::pivot_wider(names_from = survey_year, values_from = n_clusters, values_fill = 0)
readr::write_csv(near_park, file.path(cfg$dir_tables, "bands_near_park.csv"))

by_region <- clusters_all |>
  dplyr::mutate(region_gps = dplyr::coalesce(region_gps, "(not in GE file)")) |>
  dplyr::count(region_gps, survey_year, name = "n_clusters") |>
  tidyr::pivot_wider(names_from = survey_year, values_from = n_clusters, values_fill = 0)
readr::write_csv(by_region, file.path(cfg$dir_tables, "clusters_by_region.csv"))

# ---- 6. Map for a visual check (off GitHub) ----------------------------------
p <- ggplot2::ggplot() +
  ggplot2::geom_point(data = clusters, ggplot2::aes(lon, lat, colour = band_main), size = 0.5) +
  ggplot2::geom_point(data = parks, ggplot2::aes(lon, lat), shape = 17, size = 2.5) +
  ggplot2::facet_wrap(~ survey_year) +
  ggplot2::coord_quickmap() +
  ggplot2::labs(colour = "Distance to\nnearest park", x = NULL, y = NULL,
                title = "DHS clusters by distance band (triangles = parks)") +
  ggplot2::theme_minimal(base_size = 9)
ggplot2::ggsave(file.path(cfg$dir_interim, "cluster_map.png"), p, width = 10, height = 7, dpi = 150)

# ---- 7. Report ---------------------------------------------------------------
cat("\n===== CLUSTERS PER BAND (main spec: nearest of all parks) =====\n")
print(as.data.frame(dplyr::filter(bands_tab, spec == "band_main")), row.names = FALSE)
cat("\n===== Clusters switching band if Dire Dawa = IPDC park site =====\n")
if (nrow(ddalt_changes)) print(as.data.frame(ddalt_changes), row.names = FALSE) else cat("none\n")
cat("\n===== Clusters within 10 km of a band cut-off =====\n")
print(table(wave = clusters$survey_year, near_cutoff = clusters$near_cutoff))
cat("\n===== 0-50 km clusters by nearest park =====\n")
print(as.data.frame(near_park), row.names = FALSE)
cat("\n===== Clusters by region (coverage check) =====\n")
print(as.data.frame(by_region), row.names = FALSE)

log_msg("02_assign_bands: done")