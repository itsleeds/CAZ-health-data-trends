# LSOA-based CAZ areas and prescribing, for the second (LSOA-based) analysis.
# The practice-based analysis is not affected.
#
# How:
#   1. Area classes (lsoa_classes()): each LSOA is classified, from its
#      population weighted centroid, for each CAZ and test:
#        * test "2r": treatment = centroid within the CAZ, within r or within
#          2r of the CAZ boundary (r = area-equivalent radius, see
#          caz_params.R);
#        * test "bua": treatment = centroid within the CAZ or within the ONS
#          Major Towns and Cities built-up area containing it;
#        * ring ("out CAZ"): not treatment, but within `exclusion_km` of a CAZ
#          or within its treatment area; excluded from both groups;
#        * control: centroid in another major town or city (not London),
#          outside every exclusion zone.
#      An LSOA in the treatment area of one CAZ is never a ring LSOA of
#      another. 2011 and 2021 LSOAs are classified separately.
#   2. Practice shares (lsoa_practice_shares()): for each quarter of the
#      LSOA patient data, the share of each practice's registered patients
#      living in each area class, and the number of those patients.
#   3. Area series (lsoa_area_series()): each practice's monthly prescribing
#      is allocated to the area classes by those shares (months between
#      quarters use the previous quarter), and summed by area. Rates are then
#      prescribing per registered patient living in the area. The joins run in
#      DuckDB, on the Parquet files.
#
# Storage (ignored by git): data_raw/lsoa_analysis/ with lsoa_classes.parquet,
# practice_shares.parquet and area_series.parquet.

source(file.path(here::here(), "caz_params.R"))
source(file.path(here::here(), "lsoa_patients.R")) # also patients_data.R
source(file.path(here::here(), "epd_bnf.R")) # also epd_saba.R

lsoa_analysis_dir <- file.path(here::here(), "data_raw", "lsoa_analysis")
lsoa_tests <- c("2r", "bua")

# Location classes of each test, from the CAZ outwards
lsoa_location_levels <- list(
  "2r" = location_levels, # within CAZ, within r, within 2r, out CAZ, Control
  "bua" = c("within CAZ", "built-up area", "out CAZ", "Control")
)

# 1. Area classes ------------------------------------------------------------------

# CAZ boundaries (with their equivalent radius) and the built-up areas
lsoa_caz_geometries <- function() {
  caz <- sf::st_read(file.path(here::here(), "data_raw", "CAZ_buffers.gpkg"), quiet = TRUE) |>
    dplyr::filter(buffer_type == "CAZ") |>
    sf::st_make_valid()
  towns <- sf::st_read(file.path(here::here(), "data_raw", "towns_boundaries.gpkg"), quiet = TRUE) |>
    sf::st_make_valid()
  # Built-up area(s) of each CAZ: those containing at least 1% of the CAZ area
  # (drops slivers, e.g. Gateshead for Newcastle). The BUA treatment area is
  # the CAZ plus its built-up area(s).
  caz_geom <- sf::st_geometry(caz)
  town_geom <- sf::st_geometry(towns)
  bua_names <- character(nrow(caz))
  treatment_bua <- vector("list", nrow(caz))
  for (i in seq_len(nrow(caz))) {
    hit <- which(sf::st_intersects(town_geom, caz_geom[i], sparse = FALSE)[, 1])
    overlap <- vapply(hit, \(k) as.numeric(sf::st_area(sf::st_intersection(town_geom[k], caz_geom[i]))), numeric(1))
    keep <- hit[overlap / as.numeric(sf::st_area(caz_geom[i])) >= 0.01]
    bua_names[i] <- paste(towns$TCITY15NM[keep], collapse = " + ")
    treatment_bua[[i]] <- sf::st_union(c(caz_geom[i], town_geom[keep]))[[1]]
  }
  caz$built_up_area <- bua_names
  caz$treatment_bua <- sf::st_sfc(treatment_bua, crs = sf::st_crs(caz))
  list(caz = caz, towns = towns)
}

# Classify the LSOAs of one version ("2011" or "2021")
classify_lsoas <- function(version, geoms = lsoa_caz_geometries()) {
  caz <- geoms$caz
  towns <- geoms$towns
  pts <- read_lsoa_centroids(version) |>
    sf::st_as_sf(coords = c("x", "y"), crs = 27700, remove = FALSE)

  dist_km <- sf::st_distance(pts, caz) |> units::set_units("km") |> units::drop_units()
  dist_rel <- sweep(dist_km, 2, caz$radius_eq_km, "/")
  in_bua <- sf::st_intersects(pts, caz$treatment_bua, sparse = FALSE)
  in_exclusion_base <- dist_km <= exclusion_km
  control_town <- lengths(sf::st_intersects(pts, towns[towns$TCITY15NM != "London", ])) > 0

  pick <- function(candidates, score) {
    # For each LSOA, the candidate CAZ with the lowest score (NA if none)
    s <- ifelse(candidates, score, Inf)
    best <- max.col(-s, ties.method = "first")
    ifelse(rowSums(candidates) > 0, best, NA_integer_)
  }

  out <- lapply(lsoa_tests, \(test) {
    treat <- if (test == "2r") dist_rel <= factor_rad else in_bua
    excl <- in_exclusion_base | treat
    t_caz <- pick(treat, if (test == "2r") dist_rel else dist_km)
    r_caz <- pick(excl, dist_km)
    caz_idx <- ifelse(!is.na(t_caz), t_caz, r_caz)
    d_rel <- dist_rel[cbind(seq_len(nrow(pts)), dplyr::coalesce(caz_idx, 1L))]
    d_km <- dist_km[cbind(seq_len(nrow(pts)), dplyr::coalesce(caz_idx, 1L))]
    location_class <- dplyr::case_when(
      !is.na(t_caz) & d_km == 0 ~ "within CAZ",
      !is.na(t_caz) & test == "2r" & factor_rad > 1 & d_rel <= 1 ~ "within r",
      !is.na(t_caz) & test == "2r" ~ treatment_label,
      !is.na(t_caz) ~ "built-up area",
      !is.na(r_caz) ~ "out CAZ",
      control_town ~ "Control",
      TRUE ~ NA_character_
    )
    tibble::tibble(
      lsoa_version = version,
      lsoa_code = pts$lsoa_code,
      test = test,
      CAZ_name = ifelse(is.na(caz_idx), NA_character_, caz$name[caz_idx]),
      location_class = location_class,
      treatment = !is.na(t_caz),
      dist_km = ifelse(is.na(caz_idx), NA_real_, d_km)
    ) |>
      dplyr::filter(!is.na(location_class))
  })
  dplyr::bind_rows(out)
}

# All classes (both LSOA versions and tests), saved as lsoa_classes.parquet
lsoa_classes <- function(refresh = FALSE) {
  f <- file.path(lsoa_analysis_dir, "lsoa_classes.parquet")
  if (file.exists(f) && !refresh) {
    return(arrow::read_parquet(f))
  }
  dir.create(lsoa_analysis_dir, recursive = TRUE, showWarnings = FALSE)
  geoms <- lsoa_caz_geometries()
  classes <- dplyr::bind_rows(lapply(c("2011", "2021"), classify_lsoas, geoms = geoms))
  arrow::write_parquet(classes, f)
  classes
}

# 2. Practice shares ----------------------------------------------------------------

# For each LSOA quarter, practice, test, CAZ and class: the practice's
# registered patients living in LSOAs of that class, and their share of all
# the practice's registered patients (including those living elsewhere or
# without an LSOA centroid). Saved as practice_shares.parquet.
lsoa_practice_shares <- function(refresh = FALSE) {
  f <- file.path(lsoa_analysis_dir, "practice_shares.parquet")
  if (file.exists(f) && !refresh) {
    return(arrow::read_parquet(f))
  }
  classes <- lsoa_classes()
  pl <- arrow::open_dataset(patients_lsoa_dir)
  totals <- pl |>
    dplyr::group_by(date, code) |>
    dplyr::summarise(practice_patients = sum(patients), .groups = "drop")
  shares <- pl |>
    dplyr::inner_join(
      arrow::arrow_table(dplyr::select(classes, lsoa_version, lsoa_code, test, CAZ_name, location_class, treatment)),
      by = c("lsoa_version", "lsoa_code")
    ) |>
    dplyr::group_by(date, code, test, CAZ_name, location_class, treatment) |>
    dplyr::summarise(patients = sum(patients), .groups = "drop") |>
    dplyr::inner_join(totals, by = c("date", "code")) |>
    dplyr::mutate(share = patients / practice_patients) |>
    dplyr::collect() |>
    dplyr::rename(lsoa_date = date)
  arrow::write_parquet(shares, f)
  shares
}

# 3. Area series --------------------------------------------------------------------

# Monthly prescribing allocated to each area class, with the registered
# patients living there: test, CAZ_name (NA for the control), location_class,
# treatment, date, measure, value, patients. Measures: "saba" and "ics"
# (inhalers, from the EPD SABA/ICS counts) and the BNF groups of
# epd_bnf_groups (items). Saved as area_series.parquet.
lsoa_area_series <- function(refresh = FALSE) {
  f <- file.path(lsoa_analysis_dir, "area_series.parquet")
  if (file.exists(f) && !refresh) {
    return(arrow::read_parquet(f))
  }
  shares_file <- file.path(lsoa_analysis_dir, "practice_shares.parquet")
  if (!file.exists(shares_file)) lsoa_practice_shares()

  con <- DBI::dbConnect(duckdb::duckdb())
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  path <- function(p) gsub("\\\\", "/", p)
  DBI::dbExecute(con, sprintf("CREATE VIEW shares AS SELECT * FROM read_parquet('%s')", path(shares_file)))
  DBI::dbExecute(con, sprintf("CREATE VIEW saba AS SELECT * FROM read_parquet('%s/*.parquet')", path(epd_saba_dir)))
  DBI::dbExecute(con, sprintf("CREATE VIEW bnf AS SELECT * FROM read_parquet('%s/*.parquet')", path(file.path(here::here(), "data_raw", "epd_bnf"))))

  # Prescribing months and the LSOA quarter each one uses
  months <- DBI::dbGetQuery(con, "SELECT DISTINCT date FROM saba UNION SELECT DISTINCT date FROM bnf")$date
  lookup <- lsoa_quarter_for(months) |> dplyr::filter(!is.na(lsoa_date))
  duckdb::duckdb_register(con, "month_quarter", lookup)

  allocate <- function(rx_sql) {
    DBI::dbGetQuery(con, sprintf("
      WITH rx AS (%s)
      SELECT s.test, s.CAZ_name, s.location_class, s.treatment, rx.date, rx.measure,
             SUM(rx.value * s.share) AS value
      FROM rx
      JOIN month_quarter mq ON rx.date = mq.date
      JOIN shares s ON s.lsoa_date = mq.lsoa_date AND s.code = rx.code
      GROUP BY ALL", rx_sql))
  }
  rx <- dplyr::bind_rows(
    allocate("SELECT org_id AS code, date, 'saba' AS measure, saba AS value FROM saba
              UNION ALL
              SELECT org_id AS code, date, 'ics' AS measure, ics AS value FROM saba"),
    allocate("SELECT org_id AS code, date, bnf AS measure, items AS value FROM bnf")
  )

  # Registered patients living in each area, by quarter, then by month
  patients <- DBI::dbGetQuery(con, "
    SELECT mq.date, s.test, s.CAZ_name, s.location_class, SUM(s.patients) AS patients
    FROM shares s JOIN month_quarter mq ON s.lsoa_date = mq.lsoa_date
    GROUP BY ALL")

  series <- rx |>
    dplyr::left_join(patients, by = c("date", "test", "CAZ_name", "location_class")) |>
    dplyr::mutate(date = as.Date(date)) |>
    dplyr::arrange(test, CAZ_name, location_class, measure, date)
  dir.create(lsoa_analysis_dir, recursive = TRUE, showWarnings = FALSE)
  arrow::write_parquet(series, f)
  series
}
