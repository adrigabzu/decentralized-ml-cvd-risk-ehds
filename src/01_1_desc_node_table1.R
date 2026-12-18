## Description: Table 1 descriptives for the full cohort, the CVD cases and the
## machine learning cohort. Tables are written only if no category has
## min_cell individuals or fewer.
##
## Author: Anna-Leena Vuorinen, Adrian G. Zucco
## ------------------------------------

source("config.R")

packages <- c("tidyverse", "tableone", "lubridate", "arrow")
lapply(packages, library, character.only = TRUE)

out_path <- paste0(output_dir, "descriptives/")
dir.create(out_path, recursive = TRUE, showWarnings = FALSE)

# Data ----

endpoint_data <- read_csv(endpoints_file)

predictor_data <- read_csv(predictors_file) %>%
  rename_with(~ str_replace(., "^glucose_lowering", "diabetes"), starts_with("glucose_lowering")) %>%
  rename(any_of(c(lipid_lowering_drug = "lipid_lowering")))

wide_data <- left_join(predictor_data, endpoint_data, by = "Pid")

# Age and study population ----

wide_data <- wide_data %>%
  mutate(
    age_years = interval(
      birth_date,
      observation_start
    ) / years(1),
    age_categ = cut(age_years,
      breaks = c(18, 30, 40, 50, 60, 70, 80, 85),
      labels = c("18-30", "30-40", "40-50", "50-60", "60-70", "70-80", "80-85"),
      right = FALSE
    ),
    age_categ2 = cut(age_years,
      breaks = c(18, 45, 65, 75, 85),
      labels = c("18-44", "45-64", "65-74", "75-85"),
      right = FALSE
    )
  )

# Keep ages 18-85, alive and resident at observation start
wide_data <- wide_data |>
  filter(between(age_years, 18, 85) &
    (death_date >= observation_start | is.na(death_date)) &
    (emigration_date >= observation_start | is.na(emigration_date)))

wide_data_corrected <- wide_data |>
  # Drop drug use and hospital diagnoses recorded after the CVD event
  mutate(across(
    matches("_drug$|_hosp$"),
    ~ if_else(!is.na(.) & !is.na(event_date) &
      get(paste0(cur_column(), "_date")) > event_date, NA_character_, .)
  )) |>
  mutate(across(
    matches("_drug_date$|_hosp_date$"),
    ~ if_else(!is.na(.) & !is.na(event_date) &
      . > event_date, as.Date(NA), .)
  )) |>
  mutate(
    emigrated = if_else(!is.na(emigration_date), 1, 0),
    dead = if_else(!is.na(death_date), 1, 0)
  ) %>%
  replace_na(list(emigrated = 0, dead = 0)) %>%
  mutate(across(all_of(c("emigrated", "dead", "smoking_status")), factor)) %>%
  mutate(across(starts_with("event_"), factor)) %>%
  # Recode drugs, hospital diagnoses, events and smoking as 0/1 factors
  mutate(across(matches(c("_drug$|_hosp$", "event_code", "event_code_death", "smoking_status")), ~ if_else(!is.na(.), 1, 0))) %>%
  mutate(across(matches(c("_drug$|_hosp$", "event_code", "event_code_death", "smoking_status")), factor))

# Full cohort ----

data_tbl1 <- wide_data_corrected %>%
  select(sex, age_years, age_categ, age_categ2, dead, emigrated, event_code, event_code_death, matches("_drug$|_hosp$"), smoking_status)

tbl1 <- CreateTableOne(vars = names(data_tbl1), data = data_tbl1, includeNA = TRUE)
tbl1

# TRUE for each variable with a category of 1 to min_cell individuals
check_low_freq <- function(cat_table, vars) {
  sapply(vars, function(var) {
    freq <- as.numeric(cat_table$CatTable$Overall[[var]]$freq)
    any(freq >= 1 & freq <= min_cell)
  })
}

vars <- names(tbl1$CatTable$Overall)
check_low_freq(tbl1, vars)

if (sum(check_low_freq(tbl1, vars)) == 0) {
  tbl1_print <- print(tbl1, printToggle = FALSE)
  write.csv(as.data.frame(tbl1_print), paste0(out_path, country, "_table1_descriptives.csv"))
}

# CVD cases ----

wide_data_corrected <- wide_data_corrected %>%
  mutate(status = case_when(
    (event_code == 1) ~ 1,
    (event_code_death == 1) ~ 1,
    TRUE ~ 0
  )) |>
  # No case if emigration or a non-CVD death came before the event
  mutate(status = case_when(
    emigration_date < event_date ~ 0,
    death_date < event_date & event_code_death == 0 ~ 0,
    TRUE ~ status
  )) |>
  mutate(status = factor(status, levels = (c(1, 0))))

data_tbl1_cvd <- wide_data_corrected %>%
  filter(status == 1) %>%
  select(sex, age_years, age_categ, age_categ2, dead, emigrated, event_code, event_code_death, matches("_drug$|_hosp$"), smoking_status)

tbl1_cvd <- CreateTableOne(vars = names(data_tbl1_cvd), data = data_tbl1_cvd, includeNA = TRUE)
tbl1_cvd

vars <- names(tbl1_cvd$CatTable$Overall)
check_low_freq(tbl1_cvd, vars)

if (sum(check_low_freq(tbl1_cvd, vars)) == 0) {
  tbl1_print <- print(tbl1_cvd, printToggle = FALSE)
  write.csv(as.data.frame(tbl1_print), paste0(out_path, country, "_table1_descriptives_cvd.csv"))
}

# Machine learning cohort ----

data4ml_id <- read_parquet(paste0(processed_dir, "data4ml.parquet"), col_select = "Pid")$Pid

data4ml_table <- wide_data_corrected %>%
  filter(Pid %in% data4ml_id) %>%
  select(sex, age_years, age_categ, age_categ2, dead, emigrated, event_code, event_code_death, matches("_drug$|_hosp$"), smoking_status)

tbl1_data4ml <- CreateTableOne(vars = names(data4ml_table), data = data4ml_table, includeNA = TRUE)
tbl1_data4ml

vars <- names(tbl1_data4ml$CatTable$Overall)
check_low_freq(tbl1_data4ml, vars)

if (sum(check_low_freq(tbl1_data4ml, vars)) == 0) {
  tbl1_print <- print(tbl1_data4ml, printToggle = FALSE)
  write.csv(as.data.frame(tbl1_print), paste0(out_path, country, "_table1_descriptives_data4ml.csv"))
}
