# Compare the EPD-based SABA counts (epd_saba.R) with the OpenPrescribing `saba`
# measure already downloaded to data_raw/all_saba.csv, for the months both cover.
#
# Run after qmds_ghpages/prescription_data.qmd has created data_raw/all_saba.csv.
# Prints, for the overlapping practice-months, how often numerator and
# denominator agree exactly, the relative difference in the national totals,
# and the practices with the largest differences, so any difference in the two
# counting rules can be seen before switching the analysis to the EPD.

library(tidyverse)
library(here)
source(file.path(here(), "epd_saba.R"))

op <- read_csv(file.path(here(), "data_raw", "all_saba.csv"), show_col_types = FALSE)
from <- format(min(op$date), "%Y-%m")
to <- format(max(op$date), "%Y-%m")
epd <- fetch_epd_saba(from = from, to = to)

both <- inner_join(
  op |> select(org_id, date, op_num = numerator, op_den = denominator),
  epd |> select(org_id, date, epd_num = numerator, epd_den = denominator),
  by = c("org_id", "date")
)

cat("Practice-months: OpenPrescribing", nrow(op), "| EPD", nrow(epd), "| both", nrow(both), "\n")
cat("Numerator equal:", mean(abs(both$op_num - both$epd_num) < 1e-9), "\n")
cat("Denominator equal:", mean(abs(both$op_den - both$epd_den) < 1e-9), "\n")
both |>
  summarise(
    op_num = sum(op_num), epd_num = sum(epd_num),
    op_den = sum(op_den), epd_den = sum(epd_den),
    .by = date
  ) |>
  mutate(num_diff_pct = 100 * (epd_num / op_num - 1), den_diff_pct = 100 * (epd_den / op_den - 1)) |>
  arrange(date) |>
  print(n = Inf)

both |>
  mutate(diff = abs(epd_den - op_den)) |>
  summarise(diff = sum(diff), op_den = sum(op_den), .by = org_id) |>
  arrange(desc(diff)) |>
  head(20) |>
  print()
