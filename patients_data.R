# Patients registered at each GP practice, by month, sex and 5-year age band,
# from the NHS England (NHS Digital) publication "Patients Registered at a GP
# Practice", stored as Parquet.
#
# How:
#   * The monthly publication pages are found from the series page (their
#     addresses are not all of the form month-year).
#   * From each publication only the 5-year age band file ("prac-quin-age") is
#     downloaded. It has each practice's total (sex ALL, age ALL) and its
#     patients by sex and age band, so it replaces the separate totals and
#     single-year-of-age files. Three formats are handled: a wide file with one
#     row per practice (2016 to early 2017), a long file with one row per
#     organisation, sex and age band (from 2017), and the long file zipped
#     (recent months).
#   * Publications were quarterly until early 2017 (January, April, July,
#     October) and monthly afterwards. The readers fill the months without a
#     publication with the most recent published month (list sizes change
#     slowly); use `fill_months = FALSE` for the published months only.
#
# Storage: one Parquet file per month in data_raw/patients/ (ignored by git),
# with columns date, code, sex (ALL, MALE, FEMALE), age_group (ALL, 0_4, ...,
# 95+) and patients. The downloaded files are not kept. A rerun only downloads
# months not yet saved.
#
# Usage:
#   source(file.path(here::here(), "patients_data.R"))
#   fetch_patients(from = "2016-01")
#   patients <- read_patients()              # totals by practice and month
#   patients_age <- read_patients_age(10)    # 10-year age groups

patients_series_url <- paste0(
  "https://digital.nhs.uk/data-and-information/publications/statistical/",
  "patients-registered-at-a-gp-practice"
)
patients_dir <- file.path(here::here(), "data_raw", "patients")

# Publications in the series, as a tibble (date, title, url). The date is the
# first "Month YYYY" in the title; pages listed for future releases are kept,
# and skipped when they have no data yet.
patient_publications <- function() {
  links <- rvest::html_elements(rvest::read_html(patients_series_url), "a")
  month_year <- stringr::regex(
    "(Jan|Feb|Mar|Apr|May|Jun|Jul|Aug|Sep|Oct|Nov|Dec)[a-z]*\\.?\\s+(\\d{4})",
    ignore_case = TRUE
  )
  tibble::tibble(
    title = stringr::str_squish(rvest::html_text(links)),
    href = rvest::html_attr(links, "href")
  ) |>
    dplyr::filter(stringr::str_detect(href, "patients-registered-at-a-gp-practice/.+")) |>
    dplyr::mutate(url = xml2::url_absolute(href, patients_series_url)) |>
    dplyr::distinct(url, .keep_all = TRUE) |>
    dplyr::mutate(
      parts = stringr::str_match(title, month_year),
      month_num = match(tolower(parts[, 2]), tolower(month.abb)),
      date = as.Date(sprintf("%s-%02d-01", parts[, 3], month_num))
    ) |>
    dplyr::filter(!is.na(date)) |>
    dplyr::arrange(date) |>
    dplyr::distinct(date, .keep_all = TRUE) |>
    dplyr::select(date, title, url)
}

# Convert the 5-year age band file of one month (either format) into the
# stored long format: date, code, sex, age_group, patients.
normalise_quin_age <- function(d, month) {
  if ("GP_PRACTICE_CODE" %in% toupper(names(d))) {
    # Wide format: one row per practice, columns Total_All, Total_Male,
    # Total_Female, Male_0-4, ..., Female_95+ (upper case in some months)
    names(d) <- toupper(names(d))
    out <- d |>
      dplyr::select(
        code = GP_PRACTICE_CODE,
        dplyr::matches("^TOTAL_(ALL|MALE|FEMALE)$"),
        dplyr::matches("^(MALE|FEMALE)_")
      ) |>
      tidyr::pivot_longer(-code, names_to = "var", values_to = "patients") |>
      dplyr::mutate(
        sex = dplyr::case_when(
          var == "TOTAL_ALL" ~ "ALL",
          var == "TOTAL_MALE" | startsWith(var, "MALE_") ~ "MALE",
          TRUE ~ "FEMALE"
        ),
        age_group = dplyr::if_else(
          startsWith(var, "TOTAL_"),
          "ALL",
          sub("-", "_", sub("^(MALE|FEMALE)_", "", var))
        )
      )
  } else if (all(c("ORG_TYPE", "ORG_CODE", "SEX", "AGE_GROUP_5") %in% names(d))) {
    # Long format: one row per organisation, sex and age band
    out <- d |>
      dplyr::filter(ORG_TYPE == "GP") |>
      dplyr::transmute(
        code = ORG_CODE,
        sex = SEX,
        age_group = AGE_GROUP_5,
        patients = NUMBER_OF_PATIENTS
      )
  } else {
    stop("Unknown format of the 5-year age band file for ", format(month, "%Y-%m"))
  }
  out |>
    dplyr::transmute(
      date = month,
      code = as.character(code),
      sex = toupper(as.character(sex)),
      age_group = as.character(age_group),
      patients = as.numeric(patients)
    )
}

# Download, convert and save one month as
# data_raw/patients/patients_YYYYMM.parquet. Returns FALSE (and saves nothing)
# if the publication has no 5-year age band file, e.g. a page listed for a
# future release.
fetch_patients_month <- function(month, url, dir = patients_dir) {
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  f <- file.path(dir, paste0("patients_", format(month, "%Y%m"), ".parquet"))
  if (file.exists(f)) {
    return(invisible(TRUE))
  }

  links <- rvest::html_attr(rvest::html_elements(rvest::read_html(url), "a"), "href")
  quin <- links[grepl("prac-quin-age", links) & grepl("\\.(csv|zip)$", links, ignore.case = TRUE)]
  if (length(quin) == 0) {
    message("No 5-year age band file for ", format(month, "%Y-%m"), "; skipped")
    return(invisible(FALSE))
  }
  quin <- xml2::url_absolute(quin[1], url)

  tmp <- tempfile("patients_")
  dir.create(tmp)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
  download <- file.path(tmp, basename(quin))
  curl::curl_download(quin, download, quiet = TRUE)
  if (grepl("\\.zip$", download, ignore.case = TRUE)) {
    utils::unzip(download, exdir = tmp)
    download <- list.files(tmp, pattern = "quin-age.*\\.csv$", recursive = TRUE, full.names = TRUE)[1]
  }

  d <- readr::read_csv(download, col_types = readr::cols(.default = "c"), show_col_types = FALSE) |>
    normalise_quin_age(month)

  # Check: sex x age band adds up to each practice's total
  by_age <- d |>
    dplyr::filter(sex != "ALL", age_group != "ALL") |>
    dplyr::summarise(s = sum(patients), .by = code)
  totals <- d |>
    dplyr::filter(sex == "ALL", age_group == "ALL") |>
    dplyr::select(code, total = patients)
  both <- dplyr::inner_join(by_age, totals, by = "code")
  if (nrow(both) == 0 || mean(both$s == both$total) < 0.99) {
    stop("Totals and age bands do not agree for ", format(month, "%Y-%m"))
  }

  arrow::write_parquet(d, f)
  invisible(TRUE)
}

# Download any published months from `from` to `to` (YYYY-MM) not yet saved.
fetch_patients <- function(from = "2016-01", to = NULL, dir = patients_dir) {
  pubs <- patient_publications() |>
    dplyr::filter(date >= as.Date(paste0(from, "-01")), date <= Sys.Date())
  if (!is.null(to)) pubs <- dplyr::filter(pubs, date <= as.Date(paste0(to, "-01")))
  for (i in seq_len(nrow(pubs))) {
    f <- file.path(dir, paste0("patients_", format(pubs$date[i], "%Y%m"), ".parquet"))
    if (file.exists(f)) next
    message("Patients ", format(pubs$date[i], "%Y-%m"))
    fetch_patients_month(pubs$date[i], pubs$url[i], dir)
    Sys.sleep(1) # be considerate to the NHS website
  }
  invisible(dir)
}

# Every month from the first to the last saved month, with the most recent
# saved month on or before it (`source_date`). The publication was quarterly
# until early 2017, so e.g. February and March 2016 take January 2016: list
# sizes are not expected to change much from one month to the next.
patients_month_lookup <- function(dir = patients_dir) {
  files <- list.files(dir, pattern = "^patients_\\d{6}\\.parquet$")
  saved <- sort(as.Date(paste0(sub("^patients_(\\d{6})\\.parquet$", "\\1", files), "01"), "%Y%m%d"))
  months <- seq(min(saved), max(saved), by = "month")
  tibble::tibble(date = months, source_date = saved[findInterval(months, saved)])
}

# Open the saved months, optionally limited to `from` / `to` (YYYY-MM). With
# `fill_months = TRUE` (the default) months without a publication are filled
# with the most recent published month (see patients_month_lookup()).
open_patients <- function(from = NULL, to = NULL, fill_months = TRUE, dir = patients_dir) {
  ds <- arrow::open_dataset(dir)
  if (fill_months) {
    ds <- ds |>
      dplyr::rename(source_date = date) |>
      dplyr::inner_join(arrow::arrow_table(patients_month_lookup(dir)), by = "source_date") |>
      dplyr::select(-source_date)
  }
  if (!is.null(from)) {
    from_date <- as.Date(paste0(from, "-01"))
    ds <- dplyr::filter(ds, date >= from_date)
  }
  if (!is.null(to)) {
    to_date <- as.Date(paste0(to, "-01"))
    ds <- dplyr::filter(ds, date <= to_date)
  }
  ds
}

# Registered patients by practice and month: CODE, NUMBER_OF_PATIENTS, month
# (1-12), year, as in the CSV used before. Months without a publication take
# the most recent published month unless `fill_months = FALSE`.
read_patients <- function(from = NULL, to = NULL, fill_months = TRUE, dir = patients_dir) {
  # The totals are small, so the months are filled after loading (faster
  # than a join in Arrow)
  totals <- open_patients(fill_months = FALSE, dir = dir) |>
    dplyr::filter(sex == "ALL", age_group == "ALL") |>
    dplyr::select(code, date, patients) |>
    dplyr::collect()
  if (fill_months) {
    totals <- totals |>
      dplyr::rename(source_date = date) |>
      dplyr::inner_join(patients_month_lookup(dir), by = "source_date", relationship = "many-to-many")
  }
  if (!is.null(from)) totals <- dplyr::filter(totals, date >= as.Date(paste0(from, "-01")))
  if (!is.null(to)) totals <- dplyr::filter(totals, date <= as.Date(paste0(to, "-01")))
  totals |>
    dplyr::transmute(
      CODE = code,
      NUMBER_OF_PATIENTS = patients,
      month = as.integer(lubridate::month(date)),
      year = as.integer(lubridate::year(date))
    )
}

# Registered patients by practice, month and age group of `width` years (a
# multiple of 5), both sexes together. The last group is open-ended (e.g.
# "90+" for 10-year groups); its age_upper is set `width` years above its lower
# bound, so that its midpoint can be used as an approximate mean age. Months
# without a publication take the most recent published month unless
# `fill_months = FALSE`.
read_patients_age <- function(width = 10, from = NULL, to = NULL, fill_months = TRUE,
                              dir = patients_dir) {
  stopifnot(width %% 5 == 0)

  # The 5-year bands and the wider group each belongs to, as small lookup
  # tables: all the work on the ~35 million rows (filter, join, grouping, month
  # and year) runs in Arrow, and only the grouped rows are loaded into R
  bands <- tibble::tibble(
    age_group = c(paste0(seq(0, 90, 5), "_", seq(4, 94, 5)), "95+"),
    band_lower = c(seq(0L, 90L, 5L), 95L)
  ) |>
    dplyr::mutate(age_lower = as.integer(pmin(band_lower %/% width * width, 95 %/% width * width)))
  groups <- dplyr::distinct(bands, age_lower) |>
    dplyr::mutate(
      age_upper = age_lower + as.integer(width),
      age_group = dplyr::if_else(
        age_lower == max(age_lower),
        paste0(age_lower, "+"),
        paste0(age_lower, "-", age_upper - 1L)
      )
    )

  open_patients(from, to, fill_months, dir) |>
    dplyr::filter(sex != "ALL", age_group != "ALL") |>
    dplyr::inner_join(
      arrow::arrow_table(dplyr::select(bands, age_group, age_lower)),
      by = "age_group"
    ) |>
    dplyr::group_by(code, date, age_lower) |>
    dplyr::summarise(patients = sum(patients), .groups = "drop") |>
    dplyr::inner_join(arrow::arrow_table(groups), by = "age_lower") |>
    dplyr::mutate(
      month = lubridate::month(date),
      year = lubridate::year(date)
    ) |>
    dplyr::select(code, date, month, year, age_group, age_lower, age_upper, patients) |>
    dplyr::collect()
}
