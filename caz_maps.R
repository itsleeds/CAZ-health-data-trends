# Static maps with one panel per CAZ, used instead of interactive (tmap view)
# maps: they render much faster and keep the pages small. Each panel has a
# faded OpenStreetMap basemap and a minimalist
# scale bar.
#
# Usage:
#   source(file.path(here::here(), "caz_maps.R"))
#   caz_panels(function(nm) {
#     caz_panel_base(nm) +            # basemap, under everything else
#       geom_sf(...) +
#       caz_panel_view(nm) +          # extent, scale bar and theme
#       labs(title = caz_label(nm))
#   })
#
# Basemap tiles are downloaded once and cached in data_raw/tiles/.

caz_tiles_dir <- file.path(here::here(), "data_raw", "tiles")
caz_basemap_provider <- "OpenStreetMap"
caz_basemap_credit <- "Basemap: © OpenStreetMap contributors"

# CAZ boundaries and buffers (CAZ, Treatment, Exclusion) from CAZ_definition.qmd
read_caz_buffers <- function() {
  sf::st_read(file.path(here::here(), "data_raw", "CAZ_buffers.gpkg"), quiet = TRUE) |>
    sf::st_make_valid()
}

# Extent of the panel of one CAZ: its exclusion zone (or `extent`, an sf
# object, if given) plus a margin in metres, as an sf bbox in EPSG:27700
caz_panel_bbox <- function(nm, buffers = read_caz_buffers(), extent = NULL, margin = 1000) {
  if (is.null(extent)) {
    extent <- buffers[buffers$name == nm & buffers$buffer_type == "Exclusion", ]
  }
  extent <- sf::st_transform(sf::st_union(sf::st_geometry(extent)), 27700)
  sf::st_bbox(sf::st_buffer(extent, margin))
}

# Basemap layer (a ggplot layer list) for a bbox in EPSG:27700
basemap_layer <- function(bb, provider = caz_basemap_provider) {
  tiles <- tryCatch(
    maptiles::get_tiles(
      sf::st_as_sfc(bb),
      provider = provider,
      crop = TRUE,
      project = TRUE,
      retina = TRUE,
      cachedir = caz_tiles_dir,
      verbose = FALSE
    ),
    error = function(e) NULL
  )
  if (is.null(tiles)) {
    # No basemap (e.g. offline): the map is drawn without it
    return(list())
  }
  # Faded, so that the data drawn on top stand out
  list(tidyterra::geom_spatraster_rgb(data = tiles, maxcell = 5e6, interpolate = TRUE, alpha = 0.55))
}

# Start a panel: ggplot() with the basemap of the panel's extent
caz_panel_base <- function(nm, buffers = read_caz_buffers(), extent = NULL, margin = 1000) {
  ggplot2::ggplot() + basemap_layer(caz_panel_bbox(nm, buffers, extent, margin))
}

# A minimalist scale bar (a line with end ticks and its length in km) in the
# bottom-left corner of a bbox in EPSG:27700
scale_bar_layers <- function(bb, size = 2.8) {
  width <- bb[["xmax"]] - bb[["xmin"]]
  height <- bb[["ymax"]] - bb[["ymin"]]
  # Longest "nice" length up to a quarter of the panel width
  nice <- c(0.5, 1, 2, 5, 10, 20, 50, 100, 200) * 1000
  len <- max(nice[nice <= width / 4])
  x0 <- bb[["xmin"]] + 0.05 * width
  y0 <- bb[["ymin"]] + 0.05 * height
  tick <- 0.012 * height
  list(
    ggplot2::annotate("segment", x = x0, xend = x0 + len, y = y0, yend = y0, linewidth = 0.5),
    ggplot2::annotate("segment", x = c(x0, x0 + len), xend = c(x0, x0 + len), y = y0, yend = y0 + tick, linewidth = 0.5),
    ggplot2::annotate("text", x = x0 + len / 2, y = y0 + tick, label = paste(len / 1000, "km"), vjust = -0.5, size = size)
  )
}

# Coordinates, scale bar and theme of the panel of one CAZ (add last)
caz_panel_view <- function(nm, buffers = read_caz_buffers(), extent = NULL, margin = 1000) {
  bb <- caz_panel_bbox(nm, buffers, extent, margin)
  c(
    scale_bar_layers(bb),
    list(
      ggplot2::coord_sf(xlim = bb[c(1, 3)], ylim = bb[c(2, 4)], crs = 27700, datum = NA, expand = FALSE),
      ggplot2::theme_void(base_size = 9),
      ggplot2::theme(plot.title = ggplot2::element_text(face = "bold"))
    )
  )
}

# One panel per CAZ, arranged in a grid with a single, shared legend and the
# basemap credit
caz_panels <- function(plot_one, names = unique(read_caz_buffers()$name), ncol = 4) {
  patchwork::wrap_plots(lapply(names, plot_one), ncol = ncol, guides = "collect") +
    patchwork::plot_annotation(
      caption = caz_basemap_credit,
      theme = ggplot2::theme(plot.caption = ggplot2::element_text(size = 7, colour = "grey40"))
    )
}
