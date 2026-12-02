# Patients registered at each GP practice by the Lower layer Super Output Area
# (LSOA) where they live, from the NHS England (NHS Digital) publication
# "Patients Registered at a GP Practice", and the ONS population weighted
# centroids of the LSOAs, stored as Parquet.
#
# How:
#   * The LSOA files are published quarterly (January, April, July and
#     October). Publications are found from the series page (see
#     patients_data.R).
#   * Since July 2024 most quarters are published with both 2011 and 2021 LSOA
#     codes. The 2021 version is used when available, otherwise 2011. Files are
#     labelled "2011" or "2021" in some quarters only, and the column names are
#     the same in both, so the version of each file is identified from its
#     LSOA codes, comparing them with the 2011 and 2021 LSOA lists.
#   * Formats: 2016 to 2017, one CSV with a row per practice and LSOA ("tall"
#     file); from 2018, a zip with all, male and female CSVs in long format,
#     of which the "all" file is used. Only patients of all sexes are kept.
#   * Population weighted centroids of 2011 and 2021 LSOAs come from the ONS
#     Open Geography Portal (ArcGIS feature services, British National Grid).
#
# Storage (ignored by git):
#   * data_raw/patients_lsoa/patients_lsoa_YYYYMM.parquet: date, code
#     (practice), lsoa_code, lsoa_version ("2011" or "2021"), patients. The
#     LSOA code can also be a placeholder such as "CLOSED" in some quarters.
#   * data_raw/lsoa_centroids/lsoa_2011_pwc.parquet and lsoa_2021_pwc.parquet:
#     lsoa_code, x, y (EPSG:27700).
#
# Usage:
#   source(file.path(here::here(), "lsoa_patients.R"))
#   fetch_lsoa_centroids()
#   fetch_patients_lsoa(from = "2016-01")
#   lsoa <- read_patients_lsoa(with_centroids = TRUE)        # quarters
#   lsoa_m <- read_patients_lsoa(months = seq(as.Date("2023-01-01"),
#     as.Date("2023-12-01"), "month"))                      # monthly, each
#                                                            # from its quarter

source(file.path(here::here(), "patients_data.R")) # patient_publications()

patients_lsoa_dir <- file.path(here::here(), "data_raw", "patients_lsoa")
lsoa_centroids_dir <- file.path(here::here(), "data_raw", "lsoa_centroids")

# Population weighted centroids ------------------------------------------------

lsoa_centroid_services <- c(
  "2011" = "https://services-eu1.arcgis.com/6BsumkdKnml1ntNV/arcgis/rest/services/2011_LSOA_Population_Weighted_Centroid/FeatureServer/0",
  "2021" = "https://services-eu1.arcgis.com/6BsumkdKnml1ntNV/arcgis/rest/services/2021_LSOA_Population_Weighted_Centroid/FeatureServer/0"
)

lsoa_centroids_file <- function(version) {
  file.path(lsoa_centroids_dir, paste0("lsoa_", version, "_pwc.parquet"))
}

# Download the centroids of one LSOA version (the service returns at most
# 1,000 records per request, so they are requested in pages).
fetch_lsoa_centroids_version <- function(version, refresh = FALSE) {
  f <- lsoa_centroids_file(version)
  if (file.exists(f) && !refresh) {
    return(invisible(f))
  }
  dir.create(lsoa_centroids_dir, recursive = TRUE, showWarnings = FALSE)
  service <- lsoa_centroid_services[[version]]
  n <- jsonlite::fromJSON(paste0(service, "/query?where=1%3D1&returnCountOnly=true&f=json"))$count
  page_size <- 1000
  pages <- lapply(seq(0, n - 1, by = page_size), \(offset) {
    j <- jsonlite::fromJSON(paste0(
      service, "/query?where=1%3D1&outFields=CODE&outSR=27700",
      "&orderByFields=OBJECTID&resultOffset=", offset,
      "&resultRecordCount=", page_size, "&f=json"
    ))
    tibble::tibble(
      lsoa_code = j$features$attributes$CODE,
      x = j$features$geometry$x,
      y = j$features$geometry$y
    )
  })
  centroids <- dplyr::bind_rows(pages)
  if (nrow(centroids) != n || anyDuplicated(centroids$lsoa_code)) {
    stop("Incomplete download of the ", version, " LSOA centroids")
  }
  arrow::write_parquet(centroids, f)
  invisible(f)
}

fetch_lsoa_centroids <- function(refresh = FALSE) {
  for (v in names(lsoa_centroid_services)) fetch_lsoa_centroids_version(v, refresh)
  invisible(lsoa_centroids_dir)
}

read_lsoa_centroids <- function(version) {
  arrow::read_parquet(lsoa_centroids_file(version))
}

# Registered patients by LSOA ---------------------------------------------------

# Read one downloaded LSOA file (tall CSV or zip) into: code, lsoa_code,
# patients (all sexes).
read_lsoa_file <- function(path) {
  if (grepl("\\.zip$", path, ignore.case = TRUE)) {
    # Some ".zip" files are RAR archives (e.g. one of the July 2018 files):
    # zips are opened with unzip(), anything else with the archive package
    tmp <- tempfile("lsoa_")
    on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
    is_zip <- identical(readBin(path, "raw", 2), as.raw(c(0x50, 0x4b)))
    if (is_zip) {
      utils::unzip(path, exdir = tmp, junkpaths = TRUE)
    } else if (requireNamespace("archive", quietly = TRUE)) {
      archive::archive_extract(path, dir = tmp)
    } else {
      stop(basename(path), " is not a zip file; install the 'archive' package to read it")
    }
    inner <- list.files(tmp, pattern = "\\.csv$", recursive = TRUE, full.names = TRUE, ignore.case = TRUE)
    all_file <- inner[grepl("all", basename(inner), ignore.case = TRUE)]
    if (length(all_file) != 1) stop("No single 'all' CSV in ", basename(path))
    d <- readr::read_csv(all_file, col_types = readr::cols(.default = "c"), show_col_types = FALSE)
    patients_col <- names(d)[grepl("number.*patients", names(d), ignore.case = TRUE)]
    d <- d |>
      dplyr::filter(toupper(SEX) == "ALL") |>
      dplyr::transmute(code = PRACTICE_CODE, lsoa_code = LSOA_CODE, patients = .data[[patients_col]])
  } else {
    # 2016-2017 "tall" CSV: PRACTICE_CODE, NAME, LSOA_CODE, Male Patients,
    # Female Patients, All Patients (upper case with underscores in some
    # quarters, so the names are normalised)
    d <- readr::read_csv(path, col_types = readr::cols(.default = "c"), show_col_types = FALSE)
    names(d) <- toupper(gsub("\\s+", "_", trimws(names(d))))
    d <- dplyr::transmute(d, code = PRACTICE_CODE, lsoa_code = LSOA_CODE, patients = ALL_PATIENTS)
  }
  d |>
    dplyr::mutate(patients = as.numeric(patients)) |>
    dplyr::filter(!is.na(lsoa_code), lsoa_code != "")
}

# LSOA version of a file from its codes: the codes found in only one of the
# 2011 and 2021 LSOA lists decide which version it uses.
detect_lsoa_version <- function(lsoa_codes) {
  c11 <- read_lsoa_centroids("2011")$lsoa_code
  c21 <- read_lsoa_centroids("2021")$lsoa_code
  codes <- unique(lsoa_codes)
  only_2011 <- sum(codes %in% setdiff(c11, c21))
  only_2021 <- sum(codes %in% setdiff(c21, c11))
  if (only_2011 == only_2021) stop("Cannot tell the LSOA version of the codes")
  if (only_2021 > only_2011) "2021" else "2011"
}

# The LSOA files of a publication, with the version given in the file name
# ("2011", "2021" or NA when not labelled). In 2016-2017 only the "tall" CSV
# is used.
lsoa_file_links <- function(url) {
  links <- rvest::html_attr(rvest::html_elements(rvest::read_html(url), "a"), "href")
  links <- unique(links[grepl("lsoa", links, ignore.case = TRUE) & grepl("\\.(csv|zip)$", links, ignore.case = TRUE)])
  csvs <- links[grepl("\\.csv$", links, ignore.case = TRUE)]
  if (length(csvs) > 0) links <- csvs[grepl("tall", csvs, ignore.case = TRUE)]
  tibble::tibble(
    url = xml2::url_absolute(links, url),
    labelled = dplyr::case_when(
      grepl("lsoa-2021", links, ignore.case = TRUE) ~ "2021",
      grepl("lsoa-2011", links, ignore.case = TRUE) ~ "2011",
      TRUE ~ NA_character_
    )
  )
}

# Download, convert and save one quarter as
# data_raw/patients_lsoa/patients_lsoa_YYYYMM.parquet, using the 2021 LSOA
# version when available. Returns FALSE if the publication has no LSOA file.
fetch_patients_lsoa_month <- function(month, url, dir = patients_lsoa_dir) {
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  f <- file.path(dir, paste0("patients_lsoa_", format(month, "%Y%m"), ".parquet"))
  if (file.exists(f)) {
    return(invisible(TRUE))
  }
  files <- lsoa_file_links(url)
  if (nrow(files) == 0) {
    return(invisible(FALSE))
  }

  tmp <- tempfile("lsoa_dl_")
  dir.create(tmp)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)

  # Files labelled 2021 first, then unlabelled, then labelled 2011; keep the
  # first one whose codes are 2021 LSOAs, or else a 2011 one
  files <- files[order(match(dplyr::coalesce(files$labelled, "none"), c("2021", "none", "2011"))), ]
  chosen <- NULL
  for (i in seq_len(nrow(files))) {
    path <- file.path(tmp, paste0(i, "_", basename(files$url[i])))
    d <- tryCatch(
      {
        curl::curl_download(files$url[i], path, quiet = TRUE)
        read_lsoa_file(path)
      },
      error = function(e) {
        warning(format(month, "%Y-%m"), ": could not read ", basename(files$url[i]), ": ", conditionMessage(e))
        NULL
      }
    )
    if (is.null(d)) next
    version <- detect_lsoa_version(d$lsoa_code)
    if (!is.na(files$labelled[i]) && files$labelled[i] != version) {
      warning(format(month, "%Y-%m"), ": file labelled ", files$labelled[i], " has ", version, " LSOA codes")
    }
    if (is.null(chosen) || (version == "2021" && chosen$version == "2011")) {
      chosen <- list(data = d, version = version)
    }
    if (chosen$version == "2021") break
  }
  if (is.null(chosen)) {
    stop("None of the LSOA files of ", format(month, "%Y-%m"), " could be read")
  }

  chosen$data |>
    dplyr::transmute(
      date = month,
      code,
      lsoa_code,
      lsoa_version = chosen$version,
      patients
    ) |>
    arrow::write_parquet(f)
  invisible(TRUE)
}

# Download every quarter with LSOA files from `from` to `to` (YYYY-MM) not yet
# saved. Monthly publications without LSOA files are skipped (only the
# publication pages are read, which is quick).
fetch_patients_lsoa <- function(from = "2016-01", to = NULL, dir = patients_lsoa_dir) {
  fetch_lsoa_centroids()
  pubs <- patient_publications() |>
    dplyr::filter(
      date >= as.Date(paste0(from, "-01")),
      date <= Sys.Date(),
      format(date, "%m") %in% c("01", "04", "07", "10")
    )
  if (!is.null(to)) pubs <- dplyr::filter(pubs, date <= as.Date(paste0(to, "-01")))
  for (i in seq_len(nrow(pubs))) {
    f <- file.path(dir, paste0("patients_lsoa_", format(pubs$date[i], "%Y%m"), ".parquet"))
    if (file.exists(f)) next
    message("Patients by LSOA ", format(pubs$date[i], "%Y-%m"))
    found <- fetch_patients_lsoa_month(pubs$date[i], pubs$url[i], dir)
    if (!found) message("  no LSOA file; skipped")
    Sys.sleep(1) # be considerate to the NHS website
  }
  invisible(dir)
}

# For each month in `months`, the most recent saved quarter on or before it:
# months between quarters use the distribution of the previous quarter (the
# spatial distribution of a practice's patients changes slowly). Returns a
# tibble (date, lsoa_date); months before the first saved quarter get NA.
lsoa_quarter_for <- function(months, dir = patients_lsoa_dir) {
  files <- list.files(dir, pattern = "^patients_lsoa_\\d{6}\\.parquet$")
  quarters <- sort(as.Date(paste0(sub("^patients_lsoa_(\\d{6})\\.parquet$", "\\1", files), "01"), "%Y%m%d"))
  months <- as.Date(months)
  idx <- findInterval(months, quarters)
  tibble::tibble(date = months, lsoa_date = quarters[dplyr::na_if(idx, 0L)])
}

# Patients by practice and LSOA.
#   * By default, the saved quarters, optionally limited to `from` / `to`
#     (YYYY-MM).
#   * With `months` (a vector of dates), one set of rows per requested month,
#     taken from the most recent quarter on or before it (see
#     lsoa_quarter_for()); `date` is the requested month and `lsoa_date` the
#     quarter used. `from` / `to` are then ignored.
# With `with_centroids = TRUE` the population weighted centroid (x, y in
# EPSG:27700) of each LSOA is added, for the LSOA version of each quarter;
# placeholder codes such as "CLOSED" have no centroid.
read_patients_lsoa <- function(from = NULL, to = NULL, with_centroids = FALSE,
                               months = NULL, dir = patients_lsoa_dir) {
  ds <- arrow::open_dataset(dir)
  if (!is.null(months)) {
    lookup <- dplyr::filter(lsoa_quarter_for(months, dir), !is.na(lsoa_date))
    quarters <- unique(lookup$lsoa_date)
    ds <- dplyr::filter(ds, date %in% quarters)
  } else {
    if (!is.null(from)) {
      from_date <- as.Date(paste0(from, "-01"))
      ds <- dplyr::filter(ds, date >= from_date)
    }
    if (!is.null(to)) {
      to_date <- as.Date(paste0(to, "-01"))
      ds <- dplyr::filter(ds, date <= to_date)
    }
  }
  if (with_centroids) {
    centroids <- dplyr::bind_rows(
      dplyr::mutate(read_lsoa_centroids("2011"), lsoa_version = "2011"),
      dplyr::mutate(read_lsoa_centroids("2021"), lsoa_version = "2021")
    )
    ds <- dplyr::left_join(ds, arrow::arrow_table(centroids), by = c("lsoa_code", "lsoa_version"))
  }
  out <- dplyr::collect(ds)
  if (!is.null(months)) {
    out <- out |>
      dplyr::rename(lsoa_date = date) |>
      dplyr::inner_join(lookup, by = "lsoa_date", relationship = "many-to-many") |>
      dplyr::relocate(date, lsoa_date)
  }
  out
}
