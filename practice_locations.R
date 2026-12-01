# GP practice locations from the NHSBSA English Prescribing Dataset (EPD) and
# OS Code-Point Open, replacing the OpenPrescribing org_location API.
#
# How:
#   * Practice code, name, postcode and NHS region are taken from the monthly
#     EPD tables (one small query per month, cached as Parquet in
#     data_raw/epd_practices/). Each practice is located at its most recent
#     postcode, so practices that closed during the study period are included.
#   * Postcodes are located with OS Code-Point Open (open data, unit postcode
#     positions in British National Grid, EPSG:27700), downloaded once from the
#     OS Data Hub and saved as data_raw/codepoint/codepoint_open.parquet.
#     Code-Point Open only contains live postcodes, so a practice whose last
#     postcode has since been terminated has no location and is reported.
#
# Usage:
#   source(file.path(here::here(), "practice_locations.R"))
#   practices <- build_practice_locations(from = "2020-05")

source(file.path(here::here(), "epd_saba.R")) # epd_resources(), epd_query()

# Postcodes compared without spaces and in upper case
normalise_postcode <- function(x) toupper(gsub("[^A-Za-z0-9]", "", x))

# OS Code-Point Open ------------------------------------------------------------

codepoint_file <- file.path(here::here(), "data_raw", "codepoint", "codepoint_open.parquet")

# Download Code-Point Open (CSV, GB) from the OS Data Hub and save the postcode
# positions as Parquet. Skipped if already saved, unless `refresh = TRUE`
# (Code-Point Open is updated quarterly).
fetch_codepoint <- function(refresh = FALSE, out = codepoint_file) {
  if (file.exists(out) && !refresh) {
    return(invisible(out))
  }
  dir.create(dirname(out), recursive = TRUE, showWarnings = FALSE)
  meta <- jsonlite::fromJSON(
    "https://api.os.uk/downloads/v1/products/CodePointOpen/downloads"
  )
  meta <- meta[meta$format == "CSV" & meta$area == "GB", ]

  tmp <- tempfile("codepoint_")
  dir.create(tmp)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
  zip_file <- file.path(tmp, meta$fileName)
  curl::curl_download(meta$url, zip_file, quiet = TRUE)
  if (unname(tools::md5sum(zip_file)) != meta$md5) {
    stop("Code-Point Open download failed its MD5 check")
  }
  utils::unzip(zip_file, exdir = tmp)

  # The data files have no header; the column names are in a separate file
  header_file <- list.files(tmp, pattern = "Column_Headers\\.csv$", recursive = TRUE, full.names = TRUE)
  header <- names(readr::read_csv(header_file[1], n_max = 0, show_col_types = FALSE))
  data_files <- list.files(file.path(tmp, "Data", "CSV"), pattern = "\\.csv$", full.names = TRUE)

  codepoint <- readr::read_csv(
    data_files,
    col_names = header,
    col_types = readr::cols(.default = "c"),
    show_col_types = FALSE
  ) |>
    dplyr::transmute(
      postcode = normalise_postcode(PC),
      positional_quality = as.integer(PQ),
      eastings = as.numeric(EA),
      northings = as.numeric(NO)
    )
  arrow::write_parquet(codepoint, out)
  invisible(out)
}

# Practices in the EPD -----------------------------------------------------------

epd_practices_dir <- file.path(here::here(), "data_raw", "epd_practices")

# Practice code, name, postcode and NHS region in one monthly EPD table, saved
# as data_raw/epd_practices/epd_practices_YYYYMM.parquet.
fetch_epd_practices_month <- function(resource, month, dir = epd_practices_dir) {
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  f <- file.path(dir, paste0("epd_practices_", format(month, "%Y%m"), ".parquet"))
  if (file.exists(f)) {
    return(invisible(f))
  }
  raw <- epd_query(
    paste0(
      "SELECT DISTINCT PRACTICE_CODE, PRACTICE_NAME, POSTCODE, REGIONAL_OFFICE_NAME ",
      "FROM `", resource, "`"
    ),
    resource
  )
  if (nrow(raw) == 0) {
    stop("Empty result for ", resource, "; rerun to retry")
  }
  raw |>
    dplyr::transmute(
      date = month,
      code = as.character(PRACTICE_CODE),
      name = as.character(PRACTICE_NAME),
      postcode = as.character(POSTCODE),
      region = as.character(REGIONAL_OFFICE_NAME)
    ) |>
    arrow::write_parquet(f)
  invisible(f)
}

# Download any missing months from `from` to `to` (YYYY-MM).
fetch_epd_practices <- function(from = "2020-05", to = NULL, dir = epd_practices_dir) {
  res <- epd_resources() |>
    dplyr::filter(month >= as.Date(paste0(from, "-01")))
  if (!is.null(to)) res <- dplyr::filter(res, month <= as.Date(paste0(to, "-01")))
  for (i in seq_len(nrow(res))) {
    message("EPD practices ", format(res$month[i], "%Y-%m"))
    fetch_epd_practices_month(res$resource[i], res$month[i], dir)
  }
  invisible(dir)
}

# Practice locations -------------------------------------------------------------

# One row per practice code (excluding prescribing not attributed to a
# practice, code "-"), with the name, postcode and region of the most recent
# month in which it has a postcode, located with Code-Point Open. Returns an sf
# object in EPSG:27700 with columns code, name, postcode, region, first_month,
# last_month and positional_quality; practices with no postcode in the EPD, or
# a postcode not in Code-Point Open, are returned in the "unmatched" attribute.
build_practice_locations <- function(from = "2020-05", to = NULL) {
  fetch_epd_practices(from = from, to = to)
  fetch_codepoint()

  # The EPD records an empty postcode in the last months of practices that
  # closed, so the most recent non-empty postcode is used
  all_months <- arrow::open_dataset(epd_practices_dir) |>
    dplyr::collect() |>
    dplyr::filter(code != "-")
  months_seen <- all_months |>
    dplyr::summarise(first_month = min(date), last_month = max(date), .by = code)

  practices <- all_months |>
    dplyr::filter(!is.na(postcode), trimws(postcode) != "") |>
    dplyr::arrange(code, dplyr::desc(date)) |>
    dplyr::summarise(
      name = dplyr::first(name),
      postcode = dplyr::first(postcode),
      region = dplyr::first(region),
      .by = code
    ) |>
    dplyr::left_join(months_seen, by = "code") |>
    dplyr::mutate(postcode_key = normalise_postcode(postcode))

  codepoint <- arrow::read_parquet(codepoint_file)
  located <- dplyr::left_join(
    practices,
    codepoint,
    by = c("postcode_key" = "postcode")
  )
  no_postcode <- all_months |>
    dplyr::filter(!code %in% practices$code) |>
    dplyr::arrange(code, dplyr::desc(date)) |>
    dplyr::summarise(name = dplyr::first(name), region = dplyr::first(region), .by = code) |>
    dplyr::left_join(months_seen, by = "code") |>
    dplyr::mutate(postcode = NA_character_)
  unmatched <- dplyr::bind_rows(dplyr::filter(located, is.na(eastings)), no_postcode)
  if (nrow(unmatched) > 0) {
    message(
      nrow(unmatched), " practices have no postcode in the EPD or a postcode ",
      "not in Code-Point Open"
    )
  }

  out <- located |>
    dplyr::filter(!is.na(eastings)) |>
    sf::st_as_sf(coords = c("eastings", "northings"), crs = 27700) |>
    dplyr::select(code, name, postcode, region, first_month, last_month, positional_quality)
  attr(out, "unmatched") <- dplyr::select(unmatched, code, name, postcode, region, first_month, last_month)
  out
}
