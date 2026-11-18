# Display labels for CAZ names.
#
# Internal CAZ names (e.g. "BANES") are used as keys in data joins, figure file
# names and page file names, so they are kept unchanged. Use caz_label() only for
# text shown to readers (plot titles, legends, facet strips, page prose).

caz_display_names <- c(
  "BANES" = "B&NES"
)

caz_label <- function(x) {
  x <- as.character(x)
  out <- unname(caz_display_names[x])
  ifelse(is.na(out), x, out)
}
