## Description: Make the synthetic predictors and endpoints generated with the
## Common Data Model Builder more realistic (identifiers, sex, dates and
## missingness), for testing the pipeline.
##
## Author: Adrian G. Zucco
## ------------------------------------

library(tidyverse)
library(skimr)

# Parameters ----
synthetic_dir <- "../data/synthetic/"

num_patients <- 1000

# Load data ----
wide_data <- read_csv(paste0(synthetic_dir, "synthetic_predictors.csv"))
glimpse(wide_data)

endpoints <- read_csv(paste0(synthetic_dir, "synthetic_endpoints.csv"))
glimpse(endpoints)

# Adapt synthetic data ----
random_date <- function(start, end, n, replace = FALSE) {
  start_date <- as.Date(paste0(start, "-01-01"))
  end_date <- as.Date(paste0(end, "-12-31"))
  sample(seq(start_date, end_date, by = "day"), size = n, replace)
}

wide_data <- wide_data %>%
  mutate(
    # Same identifiers as the synthetic longitudinal data
    Pid = paste0("P", seq_len(num_patients)),
    sex = as.factor(sample(c(0, 1), nrow(wide_data), replace = TRUE)),
    education = as.integer(sample(c(0, 1, 2, 3), nrow(wide_data), replace = TRUE))
  ) %>%
  mutate_at(vars(ends_with("_date")), ~ random_date(2010, 2018, 1000)) %>%
  mutate(birth_date = random_date(1945, 1995, 1000))

wide_data %>% skim()

endpoints <- endpoints %>%
  mutate(event_date = random_date(2010, 2023, 1000)) %>%
  # Missingness, in some variables higher than in real data
  mutate(
    Pid = paste0("P", seq_len(num_patients)),
    emigration_date = if_else(runif(nrow(endpoints)) < 0.05, emigration_date, NA),
    death_date = if_else(runif(nrow(endpoints)) < 0.2, death_date, NA),
    event_date = if_else(runif(nrow(endpoints)) < 0.15, event_date, NA)
  ) %>%
  mutate(
    event_code_death = if_else(is.na(death_date), NA, event_code_death),
    event_code = if_else(is.na(event_date), NA, event_code)
  ) %>%
  # About one in five deaths due to CVD
  mutate(event_code_death = if_else(!is.na(event_code_death) & runif(nrow(endpoints)) < 0.8,
    NA, event_code_death
  ))
endpoints %>% skim()

# Save ----
wide_data %>%
  write_csv(paste0(synthetic_dir, "adapted_synthetic_predictors.csv"))

endpoints %>%
  write_csv(paste0(synthetic_dir, "adapted_synthetic_endpoints.csv"))
