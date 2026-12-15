# =============================================================================
# R/09_park_map.R — map of the industrial parks, with scale bar and distances
# -----------------------------------------------------------------------------
# Draws every park in config/parks.csv on a map of Ethiopia:
#   - circles = public parks, triangles = private parks
#   - label = short name + opening year
#   - scale bar (km) and north arrow
#   - optional dashed rings at a chosen radius (default 50 km = the near band)
# Plus a zoomed map of the Addis Ababa area, where several parks sit close
# together, and a table of park-to-park distances.
#
# Map data: country outline from Natural Earth (rnaturalearth), regional
# boundaries from GADM (geodata). Both are downloaded on first run; if the
# regions can't be downloaded the map is drawn without them.
#
# Only park locations are shown (no DHS clusters), so outputs are safe for
# GitHub.
#
# Outputs
#   output/figures/park_map.png              whole country
#   output/figures/park_map_addis.png        Addis Ababa area zoom
#   output/tables/park_distances_km.csv      distance between every pair of parks
#   output/tables/park_nearest_neighbour.csv nearest other park for each park
#
# Run:   Rscript R/09_park_map.R
# =============================================================================

source("R/00_setup.R")
log_msg("09_park_map: start")

# ---- Settings ------------------------------------------------------------------
ring_km    <- 50     # radius of dashed rings around each park; set to NA for none
map_crs    <- 32637  # WGS 84 / UTM zone 37N: metric projection for Ethiopia
addis_zoom <- 60     # km around central Addis Ababa shown in the zoom map

# ---- Packages (map-specific; installed if missing) --------------------------------
map_pkgs <- c("ggspatial", "ggrepel", "rnaturalearth", "rnaturalearthdata", "geodata")
missing  <- map_pkgs[!vapply(map_pkgs, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing)) install.packages(missing, repos = "https://cloud.r-project.org")

# ---- 1. Parks ---------------------------------------------------------------------
parks <- readr::read_csv(cfg$parks_file, show_col_types = FALSE) |>
  dplyr::mutate(short = sub(" Industrial Park$", "", park_name),
                short = sub(" Park$", "", short),
                label = paste0(short, " (", year_open, ")"))
parks_sf <- sf::st_as_sf(parks, coords = c("lon", "lat"), crs = 4326, remove = FALSE) |>
  sf::st_transform(map_crs)

# Parks sharing a location (Mekelle/Velocity, Bole Lemi I/II) get one label
# so they don't print on top of each other.
labels_sf <- parks_sf |>
  dplyr::group_by(lat, lon) |>
  dplyr::summarise(label = paste(label, collapse = "\n"),
                   type = paste(sort(unique(type)), collapse = "/"), .groups = "drop")

# ---- 2. Boundaries -----------------------------------------------------------------
eth <- rnaturalearth::ne_countries(scale = "medium", country = "Ethiopia",
                                   returnclass = "sf") |>
  sf::st_transform(map_crs)

regions <- tryCatch({
  r <- geodata::gadm("ETH", level = 1, path = file.path(tempdir(), "gadm"))
  sf::st_transform(sf::st_as_sf(r), map_crs)
}, error = function(e) {
  message("Regional boundaries not available (", conditionMessage(e), "): drawing without them.")
  NULL
})

# ---- 3. Distances -----------------------------------------------------------------
D <- sf::st_distance(sf::st_transform(parks_sf, 4326))   # great-circle, metres
D_km <- round(matrix(as.numeric(D) / 1000, nrow = nrow(parks)), 1)
dimnames(D_km) <- list(parks$short, parks$short)
readr::write_csv(tibble::as_tibble(D_km, rownames = "park"),
                 file.path(cfg$dir_tables, "park_distances_km.csv"))

nearest <- purrr::map_dfr(seq_len(nrow(parks)), function(i) {
  d <- D_km[i, ]; d[i] <- NA
  # ignore parks at the identical location (distance 0)
  d[d == 0] <- NA
  j <- which.min(d)
  tibble::tibble(park = parks$short[i], year_open = parks$year_open[i],
                 nearest_other_park = parks$short[j], distance_km = d[j])
})
readr::write_csv(nearest, file.path(cfg$dir_tables, "park_nearest_neighbour.csv"))

# ---- 4. Map helpers ----------------------------------------------------------------
draw_map <- function(xlim = NULL, ylim = NULL, title, label_size = 3) {
  p <- ggplot2::ggplot()
  if (!is.null(regions)) {
    p <- p + ggplot2::geom_sf(data = regions, fill = "grey97", colour = "grey75", linewidth = 0.25)
  }
  p <- p + ggplot2::geom_sf(data = eth, fill = NA, colour = "grey30", linewidth = 0.5)
  if (!is.na(ring_km)) {
    rings <- sf::st_buffer(dplyr::distinct(parks_sf, lat, lon, .keep_all = TRUE), ring_km * 1000)
    p <- p + ggplot2::geom_sf(data = rings, fill = NA, colour = "grey55",
                              linetype = "dashed", linewidth = 0.3)
  }
  p +
    ggplot2::geom_sf(data = parks_sf, ggplot2::aes(shape = type), size = 2.6,
                     fill = "black", colour = "black") +
    ggrepel::geom_text_repel(
      data = labels_sf,
      ggplot2::aes(geometry = geometry, label = label),
      stat = "sf_coordinates", size = label_size, lineheight = 0.9,
      min.segment.length = 0, box.padding = 0.4, max.overlaps = Inf, seed = 1) +
    ggplot2::scale_shape_manual(values = c(Public = 16, Private = 17), name = NULL) +
    ggspatial::annotation_scale(location = "bl", width_hint = 0.25, unit_category = "metric",
                                style = "ticks", text_cex = 0.8) +
    ggspatial::annotation_north_arrow(location = "tr", height = grid::unit(0.9, "cm"),
                                      width = grid::unit(0.7, "cm"),
                                      style = ggspatial::north_arrow_minimal()) +
    ggplot2::coord_sf(crs = map_crs, xlim = xlim, ylim = ylim, expand = FALSE) +
    ggplot2::labs(title = title,
                  subtitle = if (!is.na(ring_km)) paste0("Dashed circles: ", ring_km,
                                                         " km around each park") else NULL,
                  x = NULL, y = NULL) +
    ggplot2::theme_minimal(base_size = 11) +
    ggplot2::theme(plot.title = ggplot2::element_text(hjust = 0.5),
                   plot.subtitle = ggplot2::element_text(hjust = 0.5),
                   panel.grid = ggplot2::element_line(colour = "grey92"),
                   legend.position = "bottom")
}

# ---- 5. Whole-country map ----------------------------------------------------------
bb <- sf::st_bbox(eth)
p_all <- draw_map(xlim = unname(c(bb["xmin"], bb["xmax"])), ylim = unname(c(bb["ymin"], bb["ymax"])),
                  title = "Industrial parks in Ethiopia (opening year)", label_size = 2.8)
ggplot2::ggsave(file.path(cfg$dir_figures, "park_map.png"), p_all, width = 9, height = 8, dpi = 300)

# ---- 6. Addis Ababa zoom -----------------------------------------------------------
addis <- sf::st_transform(sf::st_sfc(sf::st_point(c(38.7578, 9.0300)), crs = 4326), map_crs)
ac <- sf::st_coordinates(addis)
z  <- addis_zoom * 1000
p_addis <- draw_map(xlim = c(ac[1] - z, ac[1] + z), ylim = c(ac[2] - z, ac[2] + z),
                    title = paste0("Parks around Addis Ababa (", addis_zoom, " km around the city centre)"),
                    label_size = 3.2)
ggplot2::ggsave(file.path(cfg$dir_figures, "park_map_addis.png"), p_addis, width = 8, height = 8, dpi = 300)
log_msg("Saved park_map.png and park_map_addis.png")

# ---- 7. Report ----------------------------------------------------------------------
cat("\n===== Nearest other park, for each park (km) =====\n")
print(as.data.frame(nearest), row.names = FALSE)
cat("\nFull distance matrix: output/tables/park_distances_km.csv\n")

log_msg("09_park_map: done")