# Compare the registered patients saved as Parquet by patients_data.R
# (data_raw/patients/) with the CSV files built by the previous version of
# qmds_ghpages/practice_data.qmd (data_raw/practice_patients.csv and
# data_raw/practice_patients_age.csv), for the months both cover.
#
# One-off check made when switching to Parquet (December 2026): totals were
# identical for all 520,010 practice-months in both. The old CSV files have
# since been deleted, so this script is kept as a record only.
#
# Totals should be identical. Age groups are not directly comparable: the old
# file grouped single years of age with cut(breaks = seq(0, 120, 10)), i.e.
# [0,10], (10,20], ..., while the new 10-year groups are 0-9, 10-19, ..., so
# they are compared through each practice's total and mean age.

library(tidyverse)
library(here)
source(file.path(here(), "patients_data.R"))

# Totals -----------------------------------------------------------------------
old <- read_csv(
  here("data_raw", "practice_patients.csv"),
  col_select = c(CODE, NUMBER_OF_PATIENTS, month, year),
  show_col_types = FALSE
) |>
  mutate(month = match(month, tolower(month.name)), year = as.integer(year))
new <- read_patients()

common <- inner_join(distinct(old, year, month), distinct(new, year, month), by = c("year", "month"))
cat("Months: old", nrow(distinct(old, year, month)), "| new", nrow(distinct(new, year, month)),
    "| both", nrow(common), "\n")

old_c <- semi_join(old, common, by = c("year", "month"))
new_c <- semi_join(new, common, by = c("year", "month"))
both <- inner_join(old_c, new_c, by = c("CODE", "year", "month"), suffix = c("_old", "_new"))
cat("Practice-months: old", nrow(old_c), "| new", nrow(new_c), "| both", nrow(both), "\n")
cat("Totals identical:", mean(both$NUMBER_OF_PATIENTS_old == both$NUMBER_OF_PATIENTS_new), "\n")
national <- inner_join(
  summarise(old_c, old = sum(NUMBER_OF_PATIENTS, na.rm = TRUE), .by = c(year, month)),
  summarise(new_c, new = sum(NUMBER_OF_PATIENTS, na.rm = TRUE), .by = c(year, month)),
  by = c("year", "month")
)
cat("National total, largest monthly difference (%):",
    round(max(abs(100 * (national$new / national$old - 1))), 4), "\n")
cat("Practice-months only in the old file:\n")
print(anti_join(old_c, new_c, by = c("CODE", "year", "month")))

# Age groups ---------------------------------------------------------------------
old_age <- read_csv(here("data_raw", "practice_patients_age.csv"), show_col_types = FALSE) |>
  mutate(
    month = match(month, tolower(month.name)),
    lower = as.numeric(str_extract(AGE_GROUP, "(?<=(\\(|\\[))\\d{1,3}")),
    upper = as.numeric(str_extract(AGE_GROUP, "\\d{2,3}(?=(\\)|\\]))"))
  ) |>
  summarise(
    total = sum(NUMBER_OF_PATIENTS),
    mean_age = weighted.mean((lower + upper) / 2, NUMBER_OF_PATIENTS),
    .by = c(ORG_CODE, year, month)
  )
new_age <- read_patients_age(10) |>
  summarise(
    total = sum(patients),
    mean_age = weighted.mean((age_lower + age_upper) / 2, patients),
    .by = c(code, year, month)
  )
age_both <- inner_join(old_age, new_age, by = c("ORG_CODE" = "code", "year", "month"), suffix = c("_old", "_new"))
cat("\nAge data, practice-months in both:", nrow(age_both), "\n")
cat("Patients over all ages identical:", mean(age_both$total_old == age_both$total_new), "\n")
cat("Mean age (from group midpoints), new - old: \n")
print(summary(age_both$mean_age_new - age_both$mean_age_old))
cat("Correlation of mean age:", round(cor(age_both$mean_age_old, age_both$mean_age_new), 4), "\n")
