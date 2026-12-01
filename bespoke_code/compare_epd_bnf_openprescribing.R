# Compare the EPD prescribing by BNF group (epd_bnf.R, data_raw/epd_bnf/) with
# the files previously downloaded from the OpenPrescribing spending_by_org API
# (data_raw/bnf_all/CODE_YYYY-MM-DD.csv), for the groups and months both cover.
#
# Prints, for each BNF group, the share of practice-months with identical
# items and quantity, and the largest relative difference in national monthly
# items. Run after qmds_ghpages/prescription_data.qmd has downloaded the EPD
# data.

library(tidyverse)
library(data.table)
library(here)
source(file.path(here(), "epd_bnf.R"))

op_dir <- file.path(here(), "data_raw", "bnf_all")

# OpenPrescribing files for one code, matched exactly on "CODE_" so that, for
# example, "020505" does not also pick up the "0205051" files
read_op_code <- function(code) {
  files <- list.files(op_dir, pattern = paste0("^", code, "_\\d{4}-"), full.names = TRUE)
  if (length(files) == 0) return(NULL)
  rbindlist(lapply(files, \(f) fread(f, colClasses = "character")))[,
    .(items = sum(as.numeric(items)), quantity = sum(as.numeric(quantity))),
    by = .(date = as.Date(date), row_id)
  ][, bnf := code]
}

op <- rbindlist(lapply(epd_bnf_groups$bnf, read_op_code))
epd <- read_epd_bnf(unique(op$bnf))

# Keep the group-months covered by both sources
common <- merge(
  unique(op[, .(date, bnf)]),
  unique(epd[, .(date, bnf)]),
  by = c("date", "bnf")
)
op <- op[common, on = .(date, bnf), nomatch = 0]
epd <- epd[common, on = .(date, bnf), nomatch = 0]

both <- merge(op, epd, by = c("date", "row_id", "bnf"), suffixes = c("_op", "_epd"))

practice_agreement <- both[, .(
  practice_months = .N,
  items_identical = mean(items_op == items_epd),
  quantity_identical = mean(abs(quantity_op - quantity_epd) < 0.5)
), by = bnf]

national <- merge(
  op[, .(items_op = sum(items)), by = .(date, bnf)],
  epd[, .(items_epd = sum(items)), by = .(date, bnf)],
  by = c("date", "bnf")
)[, .(
  months = .N,
  max_abs_pct_diff = max(abs(100 * (items_epd / items_op - 1)))
), by = bnf]

# Practice-months in only one source (EPD-only rows are mostly prescribing
# not attributed to a GP practice, e.g. code "-")
coverage <- merge(
  op[!epd, on = .(date, row_id, bnf), .(op_only = .N), by = bnf],
  epd[!op, on = .(date, row_id, bnf), .(epd_only_items = sum(items)), by = bnf],
  by = "bnf",
  all = TRUE
)

result <- Reduce(\(x, y) merge(x, y, by = "bnf"), list(practice_agreement, national, coverage))
print(result[order(bnf)], digits = 4)
