## Description: Build the dataset with the proxy risk factors (age, sex and
## indicators from the predictors table), using the cohort, outcome and data
## split created by 00_2.
##
## Author: Adrian G. Zucco
## ------------------------------------

source("config.R")

library(arrow)
library(tidyverse)
library(lubridate)

# Load data ----

wide_data <- read_csv(predictors_file)

# Cohort, outcome and split from 00_2
cohort <- read_parquet(paste0(processed_dir, "data4ml.parquet"), col_select = c("Pid", "target", "subset"))

# Risk factors ----

# Sex follows the common data model: 0 = male (reference), 1 = female. Recode
# local values (e.g. "Male"/"Female" or 1/2) before this script.
if (!all(wide_data$sex %in% c(0, 1))) {
  stop("sex must be coded 0 = male, 1 = female (common data model)")
}

wide_data_selected <- wide_data %>%
  mutate(
    age_years = as.integer(interval(
      birth_date,
      outcome_start
    ) / years(1))
  ) |>
  select(-birth_date) |>
  mutate(sex = factor(sex, levels = c(0, 1))) |>
  select(Pid, age_years, sex, ends_with("_date"))

# Risk factor indicator: 1 if recorded by the start of the prediction window
wide_data_features <- wide_data_selected |>
  mutate(across(ends_with("_date"), ~ if_else(. > outcome_start, NA, .))) |>
  mutate(across(ends_with("_date"), ~ as.factor(if_else(!is.na(.), 1, 0)))) |>
  rename_with(~ gsub("_date", "", .x))

# Merge with cohort and save ----

variables4ml <- cohort %>%
  inner_join(wide_data_features, by = "Pid")

variables4ml %>%
  write_parquet(paste0(processed_dir, "variables4ml.parquet"))
