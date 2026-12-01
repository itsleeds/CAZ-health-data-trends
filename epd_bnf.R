# Prescribing by BNF group, practice and month, straight from the NHSBSA English
# Prescribing Dataset (EPD), stored as Parquet. Replaces the per-code, per-month
# CSV files downloaded from the OpenPrescribing spending_by_org API
# (data_raw/bnf_all/).
#
# How: one SQL query per monthly EPD table returns items, quantity and cost for
# every practice and every BNF group at once. Each group is a BNF code prefix
# (a chapter such as "03", or a section/chemical such as "0303020G0"), matched
# against the presentation code, so overlapping groups (e.g. "020505" and
# "0205051") are each counted in full. Table selection and the query helper
# come from epd_saba.R.
#
# Storage: one Parquet file per month in data_raw/epd_bnf/ (ignored by git),
# with columns date, org_id, bnf, items, quantity, actual_cost. A rerun only
# queries new months, or the groups missing from a month already saved. The
# folder can be read as a single table with arrow::open_dataset() or DuckDB
# (SELECT ... FROM read_parquet('data_raw/epd_bnf/*.parquet')).
#
# Usage:
#   source(file.path(here::here(), "epd_bnf.R"))
#   fetch_epd_bnf(from = "2020-05")
#   statins <- read_epd_bnf("0212")

source(file.path(here::here(), "epd_saba.R"))

# BNF groups downloaded by default: all BNF chapters, plus the selected
# sections and chemical substances used in the analysis.
epd_bnf_groups <- tibble::tribble(
  ~bnf        , ~label                                    , ~type     ,
  "01"        , "Gastro-intestinal system"                , "chapter" ,
  "02"        , "Cardiovascular system"                   , "chapter" ,
  "03"        , "Respiratory system"                      , "chapter" ,
  "04"        , "Central nervous system"                  , "chapter" ,
  "05"        , "Infections"                              , "chapter" ,
  "06"        , "Endocrine system"                        , "chapter" ,
  "07"        , "Obstetrics, gynaecology and urinary-tract", "chapter" ,
  "08"        , "Malignant disease and immunosuppression" , "chapter" ,
  "09"        , "Nutrition and blood"                     , "chapter" ,
  "10"        , "Musculoskeletal and joint diseases"      , "chapter" ,
  "11"        , "Eye"                                     , "chapter" ,
  "12"        , "Ear, nose and oropharynx"                , "chapter" ,
  "13"        , "Skin"                                    , "chapter" ,
  "14"        , "Immunological products and vaccines"     , "chapter" ,
  "15"        , "Anaesthesia"                             , "chapter" ,
  "18"        , "Preparations used in diagnosis"          , "chapter" ,
  "19"        , "Other drugs and preparations"            , "chapter" ,
  "20"        , "Dressings"                               , "chapter" ,
  "21"        , "Appliances"                              , "chapter" ,
  "22"        , "Incontinence appliances"                 , "chapter" ,
  "23"        , "Stoma appliances"                        , "chapter" ,
  "0303020G0" , "Montelukast"                             , "selected",
  "0403"      , "Antidepressant drugs"                    , "selected",
  "040102"    , "Anxiolytics"                             , "selected",
  "0603020S0" , "Methylprednisolone"                      , "selected",
  "020201"    , "Thiazides and related diuretics"         , "selected",
  "0205051"   , "Angiotensin-converting enzyme inhibitors", "selected",
  "020505"    , "Renin-angiotensin system drugs"          , "selected",
  "0204"      , "Beta-adrenoceptor blocking drugs"        , "selected",
  "0212"      , "Lipid-regulating drugs"                  , "selected"
)

# Server-side SQL for one monthly table: one row per practice and BNF group.
epd_bnf_sql <- function(resource, snomed, codes) {
  code <- if (snomed) "BNF_PRESENTATION_CODE" else "BNF_CODE"
  groups <- paste0("['", paste(codes, collapse = "', '"), "']")
  paste0(
    "SELECT PRACTICE_CODE, bnf, ",
    "SUM(ITEMS) AS items, SUM(TOTAL_QUANTITY) AS quantity, ",
    "SUM(ACTUAL_COST) AS actual_cost ",
    "FROM `", resource, "`, UNNEST(", groups, ") AS bnf ",
    "WHERE STARTS_WITH(", code, ", bnf) ",
    "GROUP BY PRACTICE_CODE, bnf"
  )
}

# One month, saved as data_raw/epd_bnf/epd_bnf_YYYYMM.parquet. If the file
# exists, only the groups not queried yet are queried and added. The groups
# queried are recorded in the file metadata ("bnf_groups"), because a group
# with no prescribing in a month has no rows.
fetch_epd_bnf_month <- function(resource, snomed, month, codes,
                                dir = file.path(here::here(), "data_raw", "epd_bnf")) {
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  f <- file.path(dir, paste0("epd_bnf_", format(month, "%Y%m"), ".parquet"))
  saved <- NULL
  queried <- character(0)
  if (file.exists(f)) {
    # Not memory-mapped, so that the file can be overwritten on Windows
    saved_tbl <- arrow::read_parquet(f, as_data_frame = FALSE, mmap = FALSE)
    saved <- as.data.frame(saved_tbl)
    queried <- union(
      strsplit(saved_tbl$metadata$bnf_groups %||% "", ",")[[1]],
      unique(saved$bnf)
    )
  }
  missing <- setdiff(codes, queried)
  if (length(missing) == 0) {
    return(invisible(f))
  }

  raw <- epd_query(epd_bnf_sql(resource, snomed, missing), resource)
  # The portal occasionally returns an empty result. The cardiovascular
  # chapter (02) is prescribed by practically every practice every month, so
  # an empty result for a query including it is an error (a rerun resumes
  # from this month); an empty result for a sparse group (e.g. chapter 18,
  # preparations used in diagnosis) is valid.
  if (nrow(raw) == 0 && "02" %in% missing) {
    stop("Empty result for ", resource, "; rerun to retry")
  }
  new <- if (nrow(raw) == 0) {
    NULL
  } else {
    raw |>
      dplyr::transmute(
        date = month,
        org_id = as.character(PRACTICE_CODE),
        bnf = as.character(bnf),
        items = as.numeric(items),
        quantity = as.numeric(quantity),
        actual_cost = as.numeric(actual_cost)
      )
  }

  out <- arrow::arrow_table(dplyr::bind_rows(saved, new))
  out$metadata$bnf_groups <- paste(union(queried, missing), collapse = ",")
  arrow::write_parquet(out, f)
  invisible(f)
}

# All months from `from` to `to` (YYYY-MM; `to` defaults to the latest month
# published), for the BNF groups in `codes`.
fetch_epd_bnf <- function(from = "2020-05", to = NULL,
                          codes = epd_bnf_groups$bnf,
                          dir = file.path(here::here(), "data_raw", "epd_bnf")) {
  res <- epd_resources() |>
    dplyr::filter(month >= as.Date(paste0(from, "-01")))
  if (!is.null(to)) res <- dplyr::filter(res, month <= as.Date(paste0(to, "-01")))
  for (i in seq_len(nrow(res))) {
    message("EPD BNF ", format(res$month[i], "%Y-%m"))
    fetch_epd_bnf_month(res$resource[i], res$snomed[i], res$month[i], codes, dir)
  }
  invisible(dir)
}

# Read the saved data for some BNF groups (all if `codes` is NULL) as a
# data.table, with the practice code in `row_id` as in the OpenPrescribing
# files used before.
read_epd_bnf <- function(codes = NULL,
                         dir = file.path(here::here(), "data_raw", "epd_bnf")) {
  ds <- arrow::open_dataset(dir)
  if (!is.null(codes)) {
    ds <- dplyr::filter(ds, bnf %in% codes)
  }
  ds |>
    dplyr::collect() |>
    dplyr::rename(row_id = org_id) |>
    data.table::as.data.table()
}
