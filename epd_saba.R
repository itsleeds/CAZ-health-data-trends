# SABA and ICS inhalers by practice and month, straight from the NHSBSA English
# Prescribing Dataset (EPD), as an alternative to the OpenPrescribing `saba`
# measure.
#
# Why: the OpenPrescribing measure API returns about the last five years only
# (from mid-2020 at the time of writing), so every pre-CAZ period starts during
# the COVID-19 lockdown. The EPD, which OpenPrescribing is built from, goes back
# to January 2014, which gives five to seven years before every CAZ go-live and
# lets the lockdown months be dropped.
#
# How: the NHSBSA Open Data Portal (CKAN) accepts SQL against each monthly EPD
# table and aggregates on the server, so one query per month returns one row per
# practice (about 7,000 rows) instead of the ~17 million rows of the full month.
# Monthly tables are `EPD_YYYYMM` to June 2025 and `EPD_SNOMED_YYYYMM` after
# that (the SNOMED tables start in November 2020 and rename some columns).
#
# Counting rules (from the CAZ prescribing study at the University of Leeds;
# check against OpenPrescribing with bespoke_code/compare_epd_openprescribing.R
# before switching):
#   * inhaler devices only: the presentation name contains "inh" or "haler" and
#     not "neb" or "respule";
#   * SABA: salbutamol (0301011R0) and terbutaline (0301011V0);
#   * ICS: BNF section 3.2 (0302000...) plus the triple inhaler classified
#     under 0301011AB;
#   * inhalers: the dispensed quantity, except where a presentation has more
#     than 10 units per item (recorded in doses or capsules), which counts one
#     inhaler per item.
#
# Output columns match the OpenPrescribing measure_by_practice CSV used in
# qmds_ghpages/prescription_data.qmd (measure, org_type, org_id, org_name, date,
# numerator, denominator, calc_value), plus postcode and the separate SABA and
# ICS counts, so `fetch_epd_saba()` / `read_epd_saba()` can stand in for
# `all_saba_raw`. org_name is NA: the EPD carries practice names, but they are
# not needed here.
#
# Usage:
#   source(file.path(here::here(), "epd_saba.R"))
#   all_saba_raw <- fetch_epd_saba(from = "2016-01")  # download and read
#   all_saba_raw <- read_epd_saba()                   # read saved months only
#
# Monthly results are saved as one Parquet file per month in data_raw/epd_saba/
# (ignored by git), which is the only copy of the data: a rerun only fetches
# new months, and read_epd_saba() builds the measure table from these files.

epd_api <- "https://opendata.nhsbsa.net/api/3/action/"

# Monthly EPD tables available on the portal, as a tibble (month, resource).
# The legacy tables are used to June 2025 and the SNOMED tables after that.
epd_resources <- function() {
  list_pkg <- function(id) {
    j <- jsonlite::fromJSON(paste0(epd_api, "package_show?id=", id))
    j$result$resources$name
  }
  legacy <- list_pkg("english-prescribing-data-epd")
  snomed <- list_pkg("english-prescribing-dataset-epd-with-snomed-code")
  tibble::tibble(resource = c(legacy, snomed)) |>
    dplyr::mutate(
      month = as.Date(paste0(sub(".*_(\\d{6})$", "\\1", resource), "01"), "%Y%m%d"),
      snomed = grepl("SNOMED", resource)
    ) |>
    dplyr::filter(
      (!snomed & month <= as.Date("2025-06-01")) |
        (snomed & month > as.Date("2025-06-01"))
    ) |>
    dplyr::arrange(month)
}

# Server-side SQL for one monthly table: one row per practice and postcode.
epd_saba_sql <- function(resource, snomed) {
  if (snomed) {
    chem <- "BNF_CHEMICAL_SUBSTANCE_CODE"
    code <- "BNF_PRESENTATION_CODE"
    name <- "BNF_PRESENTATION_NAME"
  } else {
    chem <- "BNF_CHEMICAL_SUBSTANCE"
    code <- "BNF_CODE"
    name <- "BNF_DESCRIPTION"
  }
  device <- paste(
    "(LOWER(NM) LIKE '%inh%' OR LOWER(NM) LIKE '%haler%')",
    "AND LOWER(NM) NOT LIKE '%neb%' AND LOWER(NM) NOT LIKE '%respule%'"
  )
  saba <- "CH IN ('0301011R0', '0301011V0')"
  ics <- "(C LIKE '0302000%' OR CH = '0301011AB')"
  inhalers <- "(CASE WHEN Q > 10 * I THEN I ELSE Q END)"
  paste0(
    "SELECT PRACTICE_CODE, POSTCODE, ",
    "SUM(CASE WHEN ", device, " AND ", saba, " THEN ", inhalers, " ELSE 0 END) AS SABA, ",
    "SUM(CASE WHEN ", device, " AND NOT ", saba, " AND ", ics, " THEN ", inhalers, " ELSE 0 END) AS ICS ",
    "FROM (SELECT PRACTICE_CODE, POSTCODE, ", code, " AS C, ", name, " AS NM, ", chem, " AS CH, ",
    "SUM(ITEMS) AS I, SUM(TOTAL_QUANTITY) AS Q FROM `", resource, "` ",
    "WHERE (", chem, " LIKE '0301011%' OR ", chem, " LIKE '0302000%') ",
    "GROUP BY PRACTICE_CODE, POSTCODE, ", code, ", ", name, ", ", chem, ") t ",
    "GROUP BY PRACTICE_CODE, POSTCODE"
  )
}

# Run one SQL query against the portal, retrying on network or server errors.
# Small results come back as JSON records; results over 32,000 rows come back
# as links to gzipped CSV files (`gc_urls`). Those links contain the backtick-
# quoted table name, which has to be URL-encoded before downloading.
epd_query <- function(sql, resource, tries = 6) {
  url <- paste0(
    epd_api, "datastore_search_sql?resource_id=", resource,
    "&sql=", utils::URLencode(sql, reserved = TRUE)
  )
  err <- NULL
  for (attempt in seq_len(tries)) {
    out <- tryCatch(
      {
        j <- jsonlite::fromJSON(url)
        if (!isTRUE(j$success)) stop(paste(unlist(j$error), collapse = " "))
        if (!is.null(j$result$gc_urls)) {
          urls <- j$result$gc_urls$url
          dplyr::bind_rows(lapply(urls, \(u) {
            f <- tempfile(fileext = ".csv.gz")
            curl::curl_download(utils::URLencode(u), f, quiet = TRUE)
            readr::read_csv(f, col_types = readr::cols(.default = "c"))
          }))
        } else {
          tibble::as_tibble(j$result$result$records)
        }
      },
      error = \(e) e
    )
    if (!inherits(out, "error")) return(out)
    err <- conditionMessage(out)
    Sys.sleep(10 * attempt)
  }
  stop(resource, ": ", err)
}

epd_saba_dir <- file.path(here::here(), "data_raw", "epd_saba")

# One month, saved as data_raw/epd_saba/epd_saba_YYYYMM.parquet (columns date,
# org_id, postcode, saba, ics). Months saved by earlier versions as CSV in
# data_raw/epd/ are converted instead of queried again, and the CSV removed.
fetch_epd_saba_month <- function(resource, snomed, month,
                                 cache_dir = epd_saba_dir,
                                 old_csv_dir = file.path(here::here(), "data_raw", "epd")) {
  dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)
  f <- file.path(cache_dir, paste0("epd_saba_", format(month, "%Y%m"), ".parquet"))
  if (file.exists(f)) {
    return(invisible(f))
  }
  old_csv <- file.path(old_csv_dir, paste0("epd_saba_", format(month, "%Y%m"), ".csv"))
  if (file.exists(old_csv)) {
    d <- readr::read_csv(old_csv, col_types = "Dccdd")
  } else {
    raw <- epd_query(epd_saba_sql(resource, snomed), resource)
    # Every month has SABA prescribing, so an empty result is an error from
    # the portal (a rerun resumes from this month)
    if (nrow(raw) == 0) {
      stop("Empty result for ", resource, "; rerun to retry")
    }
    d <- raw |>
      dplyr::transmute(
        date = month,
        org_id = as.character(PRACTICE_CODE),
        postcode = as.character(POSTCODE),
        saba = as.numeric(SABA),
        ics = as.numeric(ICS)
      )
  }
  arrow::write_parquet(d, f)
  if (file.exists(old_csv)) file.remove(old_csv)
  invisible(f)
}

# Download any missing months from `from` to `to` (YYYY-MM; `to` defaults to
# the latest month published), then read them with read_epd_saba().
fetch_epd_saba <- function(from = "2016-01", to = NULL, cache_dir = epd_saba_dir) {
  res <- epd_resources() |>
    dplyr::filter(month >= as.Date(paste0(from, "-01")))
  if (!is.null(to)) res <- dplyr::filter(res, month <= as.Date(paste0(to, "-01")))
  for (i in seq_len(nrow(res))) {
    message("EPD ", format(res$month[i], "%Y-%m"))
    fetch_epd_saba_month(res$resource[i], res$snomed[i], res$month[i], cache_dir)
  }
  read_epd_saba(from = from, to = to, cache_dir = cache_dir)
}

# Saved months from `from` to `to` (YYYY-MM; all saved months by default),
# shaped like the OpenPrescribing measure_by_practice CSV. Reads local files
# only. A practice with more than one postcode in a month is summed over
# postcodes, and practice-months with no SABA or ICS inhalers are dropped (the
# measure has no denominator for them).
read_epd_saba <- function(from = NULL, to = NULL, cache_dir = epd_saba_dir) {
  ds <- arrow::open_dataset(cache_dir)
  if (!is.null(from)) {
    from_date <- as.Date(paste0(from, "-01"))
    ds <- dplyr::filter(ds, date >= from_date)
  }
  if (!is.null(to)) {
    to_date <- as.Date(paste0(to, "-01"))
    ds <- dplyr::filter(ds, date <= to_date)
  }
  # Grouping runs in Arrow, so only one row per practice-month is loaded into
  # R. Where a practice has more than one postcode in a month, the
  # alphabetically last is kept (the postcode is not used in the analysis).
  ds |>
    dplyr::group_by(date, org_id) |>
    dplyr::summarise(
      postcode = max(postcode),
      saba = sum(saba),
      ics = sum(ics),
      .groups = "drop"
    ) |>
    dplyr::filter(saba + ics > 0) |>
    dplyr::collect() |>
    dplyr::mutate(
      measure = "saba_epd",
      org_type = "practice",
      org_name = NA_character_,
      numerator = saba,
      denominator = saba + ics,
      calc_value = numerator / denominator
    ) |>
    dplyr::relocate(measure, org_type, org_id, org_name, date, numerator, denominator, calc_value) |>
    dplyr::arrange(date, org_id)
}
