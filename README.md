# CAZ health data trends

Analysis of prescribing and health indicators around England's Clean Air
Zones (CAZ), with a difference-in-differences comparison of practices and
LSOAs near each CAZ against control areas. The results are published at
<https://itsleeds.github.io/CAZ-health-data-trends/>.

The site is a Quarto website: the pages are in `qmds_ghpages/`, and the
helper scripts (data downloads, parameters, maps) are at the project root.

## How to reproduce

Requirements: R (4.4 or later), Quarto, and network access for the first run.
Each page installs any R packages it needs that are missing.

Downloaded and processed data are cached in `data_raw/` (not tracked by git).
Pages read files that earlier pages write, so they must run in this order,
which is also the order of `project.render` in `_quarto.yml`:

1. **Data**: `CAZ_definition` (CAZ boundaries and buffers),
   `prescription_data` (NHSBSA prescribing), `practice_data` (practice
   locations and registered patients), `rural_urban_class` (towns and
   urban/rural classes), `fingertips_data`.
2. **Analysis**: `CAZ_practice_age_analysis`, `CAZ_prescription_trends`
   (writes the DiD inputs and figures), `Corr_analysis`,
   `lsoa_prescription_trends` (writes the LSOA series),
   `lsoa_allocation_example`, `fingertips_trends`.
3. **Per-CAZ pages** in `03_results/` and `03_results_lsoa/`, generated from
   their `template_*.qmd` by `generate_caz_pages.R`, which Quarto runs before
   every render.

To rebuild everything from the data:

```sh
Rscript reproduce.R            # all stages, then the site
Rscript reproduce.R analysis   # from the analysis stage onwards
Rscript reproduce.R results    # the per-CAZ pages only
```

A fresh clone takes several hours on the first run, mostly to download the
prescribing data. Later runs reuse `data_raw/`: delete a file or folder there
to fetch it again.

`quarto render` on its own is enough after editing a page. The site uses
`freeze: auto`, so it only re-executes pages whose source changed. A change
that affects the files a page writes (for example the control group in
`CAZ_prescription_trends`) needs the pages that read them to run again:
use `reproduce.R` from the matching stage.

Edit the templates rather than the generated pages, which are overwritten.
The CAZs are those in `data_raw/CAZ_boundaries.gpkg`; a new CAZ also needs
its pages added to the sidebars in `_quarto.yml`.

## Publishing

```sh
quarto publish gh-pages --no-render
```
