# Generate the per-CAZ results pages from their templates, by changing only the
# current_caz parameter. Run by Quarto before every render (pre-render in
# _quarto.yml), and can be run on its own with Rscript generate_caz_pages.R.
#
# Templates (in qmds_ghpages/) and the pages created from them:
#   03_results/template_results.qmd       -> 03_results/<CAZ>_results.qmd
#   03_results/template_DiD.qmd           -> 03_results/<CAZ>_DiD_analysis.qmd
#   03_results_lsoa/template_results_lsoa.qmd -> 03_results_lsoa/<CAZ>_results_lsoa.qmd
#   03_results_lsoa/template_DiD_lsoa.qmd     -> 03_results_lsoa/<CAZ>_DiD_lsoa.qmd
#
# A page is only rewritten when its content changes, so that Quarto's freeze
# does not re-execute unchanged pages. The CAZ names come from the CAZ
# boundaries, downloaded from the project release (as CAZ_definition.qmd does)
# when they are not available yet, so this works on a fresh clone.

local({
  root <- if (nzchar(Sys.getenv("QUARTO_PROJECT_DIR"))) {
    Sys.getenv("QUARTO_PROJECT_DIR")
  } else {
    "."
  }

  boundaries <- file.path(root, "data_raw", "CAZ_boundaries.gpkg")
  if (!file.exists(boundaries)) {
    dir.create(dirname(boundaries), showWarnings = FALSE, recursive = TRUE)
    download.file(
      "https://github.com/itsleeds/CAZ-health-data-trends/releases/download/v0/CAZ_boundaries.gpkg",
      destfile = boundaries,
      mode = "wb",
      quiet = TRUE
    )
  }
  caz_names <- sf::st_read(boundaries, quiet = TRUE)$name

  pages <- list(
    c(dir = "03_results", template = "template_results.qmd", suffix = "_results"),
    c(dir = "03_results", template = "template_DiD.qmd", suffix = "_DiD_analysis"),
    c(dir = "03_results_lsoa", template = "template_results_lsoa.qmd", suffix = "_results_lsoa"),
    c(dir = "03_results_lsoa", template = "template_DiD_lsoa.qmd", suffix = "_DiD_lsoa")
  )

  # File names: "Newcastle upon Tyne" -> "Newcastle_upon_Tyne"
  file_stem <- function(caz) gsub(" ", "_", caz, fixed = TRUE)

  n_written <- 0
  for (p in pages) {
    out_dir <- file.path(root, "qmds_ghpages", p[["dir"]])
    template <- readLines(file.path(out_dir, p[["template"]]), encoding = "UTF-8")
    for (caz in caz_names) {
      content <- sub(
        'current_caz: "[^"]*"',
        paste0('current_caz: "', caz, '"'),
        template
      )
      out <- file.path(out_dir, paste0(file_stem(caz), p[["suffix"]], ".qmd"))
      if (!file.exists(out) || !identical(readLines(out, encoding = "UTF-8"), content)) {
        writeLines(content, out, useBytes = TRUE)
        message("Generated ", out)
        n_written <- n_written + 1
      }
    }
  }
  message(
    "CAZ pages: ", length(caz_names) * length(pages), " up to date (",
    n_written, " rewritten)"
  )
})
