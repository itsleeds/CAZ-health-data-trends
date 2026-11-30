# Shared parameters for defining CAZ treatment areas and the control group.
#
# Each CAZ has an area-equivalent radius r = sqrt(area / pi). The treatment
# area of a CAZ is its boundary plus a buffer of `factor_rad * r`, so small
# and large CAZs get proportional treatment areas instead of a fixed distance.
#
# Practices within `exclusion_km` of any CAZ boundary but outside its
# treatment area form an exclusion ring ("out CAZ"): they are neither treated
# nor used as controls, to avoid spillover effects (e.g. diverted traffic).

factor_rad <- 2
exclusion_km <- 10

# Location classes, ordered from the CAZ outwards. The inner ring ("within r")
# is only meaningful when the treatment buffer is wider than r.
treatment_label <- paste0("within ", factor_rad, "r")
treatment_classes <- unique(c(
  "within CAZ",
  if (factor_rad > 1) "within r",
  treatment_label
))
location_levels <- c(treatment_classes, "out CAZ", "Control")

# Colours (ColorBrewer Set1) and line types for plots by location class
location_colours <- setNames(
  c(
    c("#E41A1C", "#377EB8", "#4DAF4A")[seq_along(treatment_classes)],
    "#984EA3",
    "gray30"
  ),
  location_levels
)
location_linetypes <- setNames(
  c(rep("solid", length(location_levels) - 1), "dashed"),
  location_levels
)

# Classify a practice from its distance to the CAZ boundary expressed in units
# of the CAZ equivalent radius (dist_rel = dist_km / radius_eq_km)
classify_location <- function(dist_rel) {
  location_class <- dplyr::case_when(
    dist_rel == 0 ~ "within CAZ",
    factor_rad > 1 & dist_rel <= 1 ~ "within r",
    dist_rel <= factor_rad ~ treatment_label,
    TRUE ~ "out CAZ"
  )
  factor(location_class, levels = location_levels, ordered = TRUE)
}
