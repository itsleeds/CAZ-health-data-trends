# Create the LSOA-based results and DiD pages of each CAZ from their templates,
# by changing only the current_caz parameter (as create_caz_did_files.R and
# create_caz_results_files.R do for the practice-based pages).

library(stringr)
library(sf)

caz_names <- st_read(file.path("data_raw", "CAZ_boundaries.gpkg"), quiet = TRUE)$name
output_dir <- "qmds_ghpages/03_results_lsoa"

templates <- c(
  results_lsoa = file.path(output_dir, "template_results_lsoa.qmd"),
  DiD_lsoa = file.path(output_dir, "template_DiD_lsoa.qmd")
)

for (page in names(templates)) {
  template_content <- readLines(templates[[page]])
  for (caz in caz_names) {
    filename <- caz |>
      str_replace_all(" upon ", "_upon_") |>
      str_replace_all(" ", "_")
    output_path <- file.path(output_dir, paste0(filename, "_", page, ".qmd"))
    modified_content <- str_replace(
      template_content,
      'current_caz: "[^"]*"',
      paste0('current_caz: "', caz, '"')
    )
    writeLines(modified_content, output_path)
    cat("Created: ", output_path, "\n", sep = "")
  }
}
