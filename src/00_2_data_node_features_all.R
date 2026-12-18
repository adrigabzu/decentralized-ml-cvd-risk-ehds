## Description: Build the machine learning dataset with all features: cohort,
## exclusions, outcome, counts of diagnosis and medication codes, data split and
## feature filtering.
##
## Author: Adrian G. Zucco
## ------------------------------------

source("config.R")

library(arrow)
library(tidyverse)
library(data.table)
library(tidytable)
library(stringi)
library(lubridate)
library(tidymodels)

# Parameters ----

# Codes are truncated to this length (a higher level of the hierarchy)
diagnoses_length <- 3
meds_length <- 4

min_code_freq <- 0.01
corr_threshold <- 0.7
sample_fraction_correlation <- 0.3

# Training and validation proportions; the rest is the test set
train_set_pct <- 0.7
val_set_pct <- 0.15

output_path <- processed_dir
dir.create(output_path, recursive = TRUE, showWarnings = FALSE)

# Load data ----

long_data <- read_csv(longdata_file) %>% setDT()
wide_data <- read_csv(predictors_file)
endpoints <- read_csv(endpoints_file)

wide_data <- wide_data %>%
  # Age at the start of the prediction window
  mutate(age = as.period(interval(start = birth_date, end = outcome_start))$year)

# Sex follows the common data model: 0 = male, 1 = female. Recode local values
# (e.g. "Male"/"Female" or 1/2) beforehand so all countries use the same coding.
if (!all(wide_data$sex %in% c(0, 1))) {
  stop("sex must be coded 0 = male, 1 = female (common data model)")
}
wide_data <- wide_data %>%
  mutate(sex = factor(sex, levels = c(0, 1)))

# Exclusions ----

initial_n <- n_distinct(endpoints$Pid)

# Excluded PIDs by criterion, in the order the criteria are applied
exclusion_criteria <- list(
  "Age < 18 or age > 85" = wide_data %>% filter(!between(age, 18, 85)) %>% pull(Pid),
  "Emigration before outcome end" = endpoints %>% filter(emigration_date < outcome_end) %>% pull(Pid),
  "Death before prediction window" = endpoints %>% filter(death_date < outcome_start) %>% pull(Pid),
  "Prior CVD events" = endpoints %>% filter(event_date < outcome_start) %>% pull(Pid)
)

pid_exclusions <- tibble(
  Pid = unlist(exclusion_criteria, use.names = FALSE),
  exclusion_step = rep(names(exclusion_criteria), lengths(exclusion_criteria))
)

# Each PID is counted once, under the first criterion it meets
first_exclusion <- pid_exclusions %>% distinct(Pid, .keep_all = TRUE)
exclusions <- tibble(exclusion_step = c("Initial sample", names(exclusion_criteria))) %>%
  mutate(
    n_excluded = map_int(exclusion_step, ~ sum(first_exclusion$exclusion_step == .x)),
    n_remaining = initial_n - cumsum(n_excluded)
  )

print("Study Population Flowchart:")
print(exclusions)

write_csv(
  pid_exclusions,
  paste0(output_path, "excluded_PIDs.csv")
)

write_csv(exclusions, paste0(output_path, "exclusions_flowchart.csv"))

excluded_PID <- unique(pid_exclusions$Pid)

# Outcome ----

# Unlike the Cox models, the outcome is binary and ignores censoring. Selection
# bias is unlikely in nationwide registers, and this keeps the analysis simple.
target <- endpoints %>%
  filter(!Pid %in% excluded_PID) %>%
  # Only events up to the end of the prediction window count as cases
  mutate(target = as.factor(if_else(
    coalesce(!is.na(event_code) & event_date <= outcome_end, FALSE) |
      coalesce(!is.na(event_code_death) & death_date <= outcome_end, FALSE),
    1, 0
  ))) |>
  # 1 must be the first level, which tidymodels treats as the event
  mutate(target = factor(target, levels = c(1, 0)))

# Code filtering ----

long_data <- long_data[!Pid %in% excluded_PID]

# Codes recorded during the observation period
long_data_filtered <- long_data[medical_code_start > observation_start & medical_code_start < outcome_start]

long_data_trimmed <- long_data_filtered %>%
  mutate(medical_code = case_when(
    code_type == "ICD10" ~ substr(medical_code, 1, diagnoses_length),
    code_type == "ATC" ~ substr(medical_code, 1, meds_length)
  )) |>
  # Drop ICD-10 Z codes (factors influencing health status and services)
  filter(!(code_type == "ICD10" & grepl("^Z", medical_code))) |>
  distinct()

# Frequency cutoff per code type: min_code_freq times the number of individuals
# with the most common code of that type. Codes are then kept if their number
# of records is above the cutoff.
max_counts <- long_data_trimmed |>
  select(Pid, medical_code, code_type) |>
  distinct() |>
  group_by(medical_code, code_type) |>
  count(Pid) |>
  group_by(code_type) |>
  summarise(max = max(n)) |>
  mutate(cutoff = round(max * min_code_freq)) |>
  select(-max) |>
  # Named vector of cutoffs by code type
  deframe()

meds_filtered <- long_data_trimmed %>%
  filter(code_type == "ATC") |>
  group_by(medical_code) |>
  summarise(n = n()) %>%
  filter(n > max_counts[["ATC"]]) %>%
  pull(medical_code)

diags_filtered <- long_data_trimmed %>%
  filter(code_type == "ICD10") |>
  group_by(medical_code) |>
  summarise(n = n()) %>%
  filter(n > max_counts[["ICD10"]]) %>%
  pull(medical_code)

code_freq_filter <- stri_remove_empty(c(meds_filtered, diags_filtered))

long_data_filtered <- long_data_trimmed[medical_code %in% code_freq_filter]

rm(long_data_trimmed)
gc()

# Features ----

# Number of records of each code per individual
count_features <- long_data_filtered[, .(n = .N), by = c("Pid", "medical_code")]
count_features <- dcast(count_features, Pid ~ medical_code, value.var = "n", fill = 0)

total_codes <- long_data_filtered[, .(n = .N), by = c("Pid", "code_type")] %>%
  pivot_wider(names_from = code_type, values_from = n, values_fill = 0) %>%
  select(Pid, total_diagnoses = ICD10, total_meds = ATC)

data4ml <- target |>
  select(Pid, target) |>
  left_join(wide_data %>% select(Pid, age, sex), by = "Pid") %>%
  left_join(total_codes, by = "Pid") %>%
  left_join(count_features, by = "Pid") |>
  # Individuals without records get zero counts
  mutate(across(where(is.numeric), ~ replace_na(., 0)))

data4ml %>% glimpse()

rm(long_data, wide_data, endpoints, long_data_filtered, count_features, total_codes)
gc()

# Data split ----
set.seed(seed)

data_split <- initial_validation_split(data4ml %>% select(Pid, target),
  prop = c(train_set_pct, val_set_pct),
  strata = target
)

data_train <- training(data_split) %>%
  mutate(subset = "train")
data_val <- validation(data_split) %>%
  mutate(subset = "val")

# The test set is used only for the final evaluation of the Cox and ML models
data_test <- testing(data_split) %>%
  mutate(subset = "test")

data_split <- bind_rows(data_train, data_val, data_test)

data4ml <- data4ml %>%
  left_join(data_split %>% select(-target), by = "Pid")

# Saved before feature filtering and overwritten at the end
data4ml %>%
  write_parquet(paste0(output_path, "data4ml.parquet"))

# Feature filtering ----

# Only diagnosis and medication counts are filtered, using a random sample for
# speed. Spearman correlation allows for monotonic non-linear relationships.
data4ml_sample <- data4ml %>%
  sample_frac(sample_fraction_correlation) |>
  select(-(Pid:total_meds), -subset)

candidate_features <- names(data4ml_sample)

# Step 1: remove near-zero variance (rare) features. The formula ~. gives every
# column the predictor role used by all_predictors().
after_nzv_features <- recipe(~., data = data4ml_sample) |>
  step_nzv(all_predictors()) |>
  prep() |>
  juice() |>
  names()

nzv_removed <- setdiff(candidate_features, after_nzv_features)

# Step 2: remove highly correlated features from the remaining set
uncorrelated_features <- recipe(~., data = data4ml_sample |> select(all_of(after_nzv_features))) |>
  step_corr(all_predictors(), threshold = corr_threshold, method = "spearman") |>
  prep() |>
  juice() |>
  names()

corr_removed <- setdiff(after_nzv_features, uncorrelated_features)

# Removed variables and the reason for removal
removed_variables <- bind_rows(
  tibble(variable = nzv_removed, reason = "Low frequency (near-zero variance)"),
  tibble(variable = corr_removed, reason = paste0("Correlated (spearman > ", corr_threshold, ")"))
)

removed_variables

write_csv(removed_variables, paste0(output_path, "removed_variables.csv"))

data4ml <- data4ml %>% select(Pid, target, subset, age:total_meds, all_of(uncorrelated_features))

data4ml %>%
  write_parquet(paste0(output_path, "data4ml.parquet"))
