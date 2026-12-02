# Static maps with one panel per CAZ, used instead of interactive (tmap view)
# maps: they render much faster and keep the pages small.
#
# Usage:
#   source(file.path(here::here(), "caz_maps.R"))
#   caz_panels(function(nm) {
#     ggplot() + ... + caz_panel_view(nm) + labs(title = caz_label(nm))
#   })

# CAZ boundaries and buffers (CAZ, Treatment, Exclusion) from CAZ_definition.qmd
read_caz_buffers <- function() {
  sf::st_read(file.path(here::here(), "data_raw", "CAZ_buffers.gpkg"), quiet = TRUE) |>
    sf::st_make_valid()
}

# Coordinates and theme of the panel of one CAZ: the extent of its exclusion
# zone (or of `extent`, an sf object, if given) plus a margin in metres
caz_panel_view <- function(nm, buffers = read_caz_buffers(), extent = NULL, margin = 1000) {
  if (is.null(extent)) {
    extent <- buffers[buffers$name == nm & buffers$buffer_type == "Exclusion", ]
  }
  bb <- sf::st_bbox(sf::st_buffer(sf::st_union(sf::st_geometry(extent)), margin))
  list(
    ggplot2::coord_sf(xlim = bb[c(1, 3)], ylim = bb[c(2, 4)], datum = NA),
    ggplot2::theme_void(base_size = 9),
    ggplot2::theme(plot.title = ggplot2::element_text(face = "bold"))
  )
}

# One panel per CAZ, arranged in a grid with a single, shared legend
caz_panels <- function(plot_one, names = unique(read_caz_buffers()$name), ncol = 4) {
  patchwork::wrap_plots(lapply(names, plot_one), ncol = ncol, guides = "collect")
}
