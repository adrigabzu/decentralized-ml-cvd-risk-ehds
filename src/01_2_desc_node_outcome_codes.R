## Description: ICD-10 codes of the CVD outcome, at 4 and 3 characters.
## Counts of min_cell or fewer are suppressed.
##
## Author: Rachel B. Forster
## ------------------------------------

source("config.R")

packages <- c("readr", "data.table", "dplyr", "lubridate", "labeling")
lapply(packages, library, character.only = TRUE)

# Parameters ----

# Endpoint label used in the output file names
endpoint_name <- "composite"

# Start and end of the follow-up
fu_start <- observation_start
fu_end <- outcome_end + 1

output_path <- paste0(output_dir, "descriptives/")
dir.create(output_path, recursive = TRUE, showWarnings = FALSE)

# Data ----

predictor_data <- read_csv(predictors_file)
endpoint_data <- read_csv(endpoints_file)

wide_data <- left_join(predictor_data, endpoint_data, by = "Pid")

# Age and study population ----

wide_data <- wide_data %>%
  mutate(
    age_years = interval(
      birth_date,
      fu_start
    ) / years(1),
    age_categ = cut(age_years,
      breaks = c(18, 30, 40, 50, 60, 70, 80, 85),
      labels = c("18-30", "30-40", "40-50", "50-60", "60-70", "70-80", "80-85"),
      right = FALSE
    )
  )

# Keep ages 18-85, alive and resident at follow-up start
wide_data <- wide_data |>
  filter(between(age_years, 18, 85) &
    (death_date >= fu_start | is.na(death_date)) &
    (emigration_date >= fu_start | is.na(emigration_date)))

# Drop event codes outside the follow-up period
wide_data <- wide_data %>%
  mutate(
    event_code = ifelse(event_date < fu_start | event_date > fu_end, NA, event_code),
    event_code_death = ifelse(death_date < fu_start | death_date > fu_end, NA, event_code_death)
  )

# Outcome codes ----

wide_data <- wide_data |>
  mutate(status = if_else((!is.na(event_code) | !is.na(event_code_death)), 1, 0))

# For cases, use the cause of death code when no event code is recorded

# 4-character ICD-10 codes
code_summary <- wide_data %>%
  filter(status == 1) %>%
  mutate(code = ifelse(is.na(event_code), event_code_death, event_code)) %>%
  mutate(code = substr(code, 1, 4)) %>%
  group_by(code) %>%
  summarise(
    num_cases = n(),
    proportion = round(num_cases / nrow(.), 3)
  )

# Suppress counts of min_cell or fewer
code_summary <- code_summary %>%
  mutate(num_cases = replace(num_cases, num_cases <= min_cell, NA)) %>%
  mutate(proportion = replace(proportion, is.na(num_cases), NA))

# 3-character ICD-10 codes, only needed for the composite outcome
code_summary_3digit <- wide_data %>%
  filter(status == 1) %>%
  mutate(code = ifelse(is.na(event_code), event_code_death, event_code)) %>%
  mutate(code_3dig = substr(code, 1, 3)) %>%
  group_by(code_3dig) %>%
  summarise(
    num_cases = n(),
    proportion = round(num_cases / nrow(.), 3)
  )


code_summary_3digit <- code_summary_3digit %>%
  mutate(num_cases = replace(num_cases, num_cases <= min_cell, NA)) %>%
  mutate(proportion = replace(proportion, is.na(num_cases), NA))

code_summary %>%
  write_csv(paste0(output_path, "ICD10_code_summary_", endpoint_name, "_", country, ".csv"))

code_summary_3digit %>%
  write_csv(paste0(output_path, "ICD10_3digit_code_summary_", endpoint_name, "_", country, ".csv"))
