# Rebuild the whole analysis and site from the raw data sources.
#
#   Rscript reproduce.R            # re-run every page, then build the site
#   Rscript reproduce.R analysis   # re-run from the analysis stage onwards
#   Rscript reproduce.R results    # re-run the per-CAZ results pages only
#
# Why this script: the site uses freeze: auto (_quarto.yml), so a normal
# `quarto render` only re-executes pages whose own source changed. Pages that
# read files written by other pages (see the stages below) then keep stale
# results. Rendering a single file always executes it, so this script renders
# each page in dependency order, and then the whole site, which reuses the
# results just computed.
#
# Downloads and NHSBSA queries are cached in data_raw/: delete a file or folder
# there to fetch it again. A fresh clone needs several hours and network access
# for the first run.

stages <- list(
  # Data: downloads and processing, written to data_raw/
  data = c(
    "qmds_ghpages/CAZ_definition.qmd",    # CAZ boundaries, list and buffers
    "qmds_ghpages/prescription_data.qmd", # EPD prescribing (epd_saba/, epd_bnf/)
    "qmds_ghpages/practice_data.qmd",     # practice locations, patients, LSOA patients
    "qmds_ghpages/rural_urban_class.qmd", # towns, OA classes, urban/rural practices
    "qmds_ghpages/fingertips_data.qmd"    # Fingertips indicators
  ),
  # Analysis: reads the data stage, writes data_raw/*.rda,
  # data_raw/lsoa_analysis/ and qmds_ghpages/figures/
  analysis = c(
    "qmds_ghpages/CAZ_practice_age_analysis.qmd",
    "qmds_ghpages/CAZ_prescription_trends.qmd", # trends_data.rda, did_data.rda, figures
    "qmds_ghpages/Corr_analysis.qmd",
    "qmds_ghpages/lsoa_prescription_trends.qmd", # lsoa_analysis/*.parquet
    "qmds_ghpages/lsoa_allocation_example.qmd",
    "qmds_ghpages/fingertips_trends.qmd"         # admissions figures
  ),
  # Per-CAZ pages generated from the templates (generate_caz_pages.R), filled
  # in below once they have been generated. Files are listed one by one:
  # `quarto render qmds_ghpages/03_results` would also render 03_results_lsoa
  results = character()
)

args <- commandArgs(trailingOnly = TRUE)
from <- if (length(args) > 0) args[[1]] else names(stages)[[1]]
if (!from %in% names(stages)) {
  stop("Unknown stage '", from, "'; use one of: ", paste(names(stages), collapse = ", "))
}

quarto <- Sys.which("quarto")
if (!nzchar(quarto)) stop("Quarto was not found on the PATH")

quarto_render <- function(target = NULL) {
  message("\n=== quarto render ", if (is.null(target)) "(site)" else target)
  status <- system2(quarto, c("render", target))
  if (status != 0) stop("Rendering ", target, " failed (status ", status, ")")
}

source("generate_caz_pages.R")
stages$results <- list.files(
  c("qmds_ghpages/03_results", "qmds_ghpages/03_results_lsoa"),
  pattern = "^[^_].*_(results|DiD_analysis|results_lsoa|DiD_lsoa)\\.qmd$",
  full.names = TRUE
)
stages$results <- stages$results[!grepl("/template_", stages$results)]

start <- Sys.time()
for (stage in names(stages)[match(from, names(stages)):length(stages)]) {
  message("\n##### Stage: ", stage)
  for (target in stages[[stage]]) quarto_render(target)
}
# Whole site: re-executes nothing that is up to date, and builds the
# navigation, search and the root redirect
quarto_render()

message(
  "\nDone in ", format(round(difftime(Sys.time(), start, units = "mins"), 1)),
  ". Publish with: quarto publish gh-pages --no-render"
)
