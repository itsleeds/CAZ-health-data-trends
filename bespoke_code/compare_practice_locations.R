# Compare the practice locations built from the EPD and OS Code-Point Open
# (data_raw/gp_locations.gpkg, written by qmds_ghpages/practice_data.qmd) with
# the locations previously downloaded from the OpenPrescribing org_location API
# (kept as data_raw/gp_locations_openprescribing.gpkg).
#
# Prints how many practices are in each source, and the distribution of the
# distance between the two locations of the practices in both.

library(tidyverse)
library(sf)
library(here)

new <- st_read(here("data_raw", "gp_locations.gpkg"), quiet = TRUE)
old <- st_read(here("data_raw", "gp_locations_openprescribing.gpkg"), quiet = TRUE)

cat(
  "Practices: EPD/Code-Point", nrow(new),
  "| OpenPrescribing", nrow(old),
  "| both", sum(new$code %in% old$code), "\n"
)

both <- inner_join(
  tibble(code = new$code, new_geom = st_geometry(new)),
  tibble(code = old$code, old_geom = st_geometry(old)),
  by = "code"
)
both$dist_m <- as.numeric(st_distance(
  both$new_geom,
  st_transform(both$old_geom, 27700),
  by_element = TRUE
))
# A few OpenPrescribing locations are empty geometries
both <- filter(both, !is.na(dist_m))

cat("\nDistance between the two locations (m):\n")
print(quantile(both$dist_m, c(0, 0.5, 0.75, 0.9, 0.95, 0.99, 1)))
cat("\nShare of practices within 10 m:", round(mean(both$dist_m <= 10), 4),
    "| within 100 m:", round(mean(both$dist_m <= 100), 4),
    "| over 1 km:", sum(both$dist_m > 1000), "practices\n")

# Practices in the OpenPrescribing file only, by setting (4 = GP practice).
# The EPD list only includes organisations prescribing since the start of the
# study period, so these are mostly practices that closed before it.
cat("\nOpenPrescribing only, by setting:\n")
print(old |> st_drop_geometry() |> filter(!code %in% new$code) |> count(setting))

# Practices more than 1 km apart (most likely moved premises)
cat("\nPractices more than 1 km apart:\n")
print(
  both |>
    filter(dist_m > 1000) |>
    select(code, dist_m) |>
    left_join(st_drop_geometry(new) |> select(code, name, postcode), by = "code") |>
    arrange(desc(dist_m)),
  n = 20
)
