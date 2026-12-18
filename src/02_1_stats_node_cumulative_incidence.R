## Description: Cumulative incidence of CVD with death as a competing risk
## (Aalen-Johansen), overall, by sex and for 2014-2018, and incidence rates by
## sex and age. Counts of min_cell or fewer are suppressed.
##
## Author: Anna-Leena Vuorinen, Adrian G. Zucco
## ------------------------------------

source("config.R")

packages <- c("data.table", "tidyverse", "lubridate", "survival", "survminer", "tidytable")
lapply(packages, library, character.only = TRUE)

# Parameters ----

endpoint_name <- "composite_inpat"

# Start and end of the follow-up
fu_start <- observation_start
fu_end <- outcome_end + 1

# Time step in years of the exported cumulative incidence tables
year_interval <- 0.05

ci_path <- paste0(output_dir, "cumulative_incidence/")
dir.create(ci_path, recursive = TRUE, showWarnings = FALSE)

# Data ----

endpoint_data <- read_csv(endpoints_file)
predictor_data <- read_csv(predictors_file)

wide_data <- left_join(predictor_data, endpoint_data, by = "Pid")

# Age and study population ----

wide_data <- wide_data |>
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

# Follow-up time and status ----

surv_data <- wide_data %>%
  select(Pid, sex, age_years, age_categ, emigration_date, event_date, death_date, event_code, event_code_death) |>
  mutate(study_end = fu_end) |>
  # Follow-up ends at the first of CVD, death, emigration or study end
  mutate(min_date = pmin(event_date, death_date, emigration_date, study_end, na.rm = T)) |>
  mutate(fu_time = interval(fu_start, min_date) |> as.numeric("years")) |>
  # Death from other causes is a competing risk
  mutate(status = case_when(
    !is.na(event_date) & min_date == event_date ~ "cvd",
    !is.na(event_code_death) & min_date == death_date ~ "cvd",
    !is.na(death_date) & min_date == death_date ~ "death",
    TRUE ~ "censored"
  )) |>
  # Emigration or a non-CVD death before a recorded event ends follow-up
  mutate(status = case_when(
    emigration_date < event_date ~ "censored",
    death_date < event_date & is.na(event_code_death) ~ "death",
    TRUE ~ status
  )) |>
  mutate(status = factor(status, levels = c("censored", "cvd", "death")))

# Cumulative incidence ----

cum_fit <- survfit(Surv(fu_time, status) ~ 1, data = surv_data)

png(file = paste0(ci_path, "cum_fitAJ_", endpoint_name, "_", country, ".png"), width = 600)
ggcompetingrisks(cum_fit, conf.int = TRUE, ylim = c(0, 0.25))
dev.off()

cum_fit_obj <- summary(cum_fit, times = seq(0, 9, by = year_interval))

cvd_col <- which(cum_fit$states == "cvd")

surv_table <-
  data.frame(
    time = cum_fit_obj$time,
    n.risk = rowSums(cum_fit_obj$n.risk),
    n.event = cum_fit_obj$n.event[, cvd_col],
    n.censor = rowSums(cum_fit_obj$n.censor),
    estimate = cum_fit_obj$pstate[, cvd_col],
    std.error = cum_fit_obj$std.err[, cvd_col],
    conf.low = cum_fit_obj$lower[, cvd_col],
    conf.high = cum_fit_obj$upper[, cvd_col],
    strata = country
  )
# Suppress counts of min_cell or fewer
surv_table_na <- surv_table %>%
  mutate(
    n.risk = replace(n.risk, n.risk <= min_cell, NA),
    n.event = replace(n.event, (n.event <= min_cell | n.censor <= min_cell), NA),
    n.censor = replace(n.censor, (n.event <= min_cell | n.censor <= min_cell), NA)
  )

write_csv(surv_table_na, file = paste0(ci_path, "survfitAJ_", endpoint_name, "_", country, ".csv"))

# Cumulative incidence by sex ----

cum_fit_sex <- survfit(Surv(fu_time, status) ~ sex, data = surv_data)

cum_fit_sex_obj <- summary(cum_fit_sex, times = seq(0, 9, by = year_interval))

cvd_col <- which(cum_fit_sex$states == "cvd")

surv_table_sex <-
  data.frame(
    time = cum_fit_sex_obj$time,
    n.risk = rowSums(cum_fit_sex_obj$n.risk),
    n.event = cum_fit_sex_obj$n.event[, cvd_col],
    n.censor = rowSums(cum_fit_sex_obj$n.censor),
    estimate = cum_fit_sex_obj$pstate[, cvd_col],
    std.error = cum_fit_sex_obj$std.err[, cvd_col],
    conf.low = cum_fit_sex_obj$lower[, cvd_col],
    conf.high = cum_fit_sex_obj$upper[, cvd_col]
  )

# Sex is coded 0 = male, 1 = female
surv_table_sex <- surv_table_sex %>%
  mutate(strata = if_else(cum_fit_sex_obj$strata == "sex=0", "Male", "Female"))

surv_table_sex_na <- surv_table_sex %>%
  mutate(
    n.risk = replace(n.risk, n.risk <= min_cell, NA),
    n.event = replace(n.event, (n.event <= min_cell | n.censor <= min_cell), NA),
    n.censor = replace(n.censor, (n.event <= min_cell | n.censor <= min_cell), NA)
  )
write_csv(surv_table_sex_na, file = paste0(ci_path, "survfitAJ_", endpoint_name, "_sex", "_", country, ".csv"))

# Incidence rates by sex and age ----

events_sex_age <- surv_data %>%
  filter(!is.na(age_categ)) %>%
  group_by(sex, age_categ) |>
  summarise(
    no_of_cases = sum(status == "cvd"),
    person_years = sum(fu_time),
    .groups = "drop"
  ) |>
  mutate(incidence100000py = no_of_cases * 100000 / person_years)

# Whole cohort, as a row with missing sex and age
events_sex_age_all <- surv_data %>%
  filter(!is.na(age_categ)) %>%
  summarise(
    sex = NA,
    age_categ = NA,
    no_of_cases = sum(status == "cvd"),
    person_years = sum(fu_time)
  ) |>
  mutate(incidence100000py = no_of_cases * 100000 / person_years)

# Suppress counts of min_cell or fewer
events_sex_age <- rbind(events_sex_age, events_sex_age_all) |>
  mutate(
    no_of_cases = replace(no_of_cases, no_of_cases <= min_cell, NA),
    incidence100000py = replace(incidence100000py, is.na(no_of_cases), NA)
  )

write_csv(events_sex_age, file = paste0(ci_path, "sex_age_incidence_", endpoint_name, "_", country, ".csv"))

# Sensitivity analysis 2014-2018 ----

# Follow-up starts in 2014 for comparison with the French data
fu_start_2014 <- outcome_start

# Exclude people who emigrated, had a CVD event or died before 2014
excluded_PID <- wide_data %>%
  filter(emigration_date < fu_start_2014) %>%
  pull(Pid)

excluded_PID <- c(
  excluded_PID,
  wide_data %>%
    filter(event_date < fu_start_2014) %>%
    pull(Pid)
)

excluded_PID <- c(
  excluded_PID,
  wide_data %>%
    filter(death_date < fu_start_2014) %>%
    pull(Pid)
)

excluded_PID <- unique(excluded_PID)

wide_data_excluded <- wide_data %>%
  filter(!Pid %in% excluded_PID)

# Follow-up time and status from 2014 ----

surv_data_2014 <- wide_data_excluded %>%
  select(Pid, sex, age_years, age_categ, emigration_date, event_date, death_date, event_code, event_code_death) |>
  mutate(study_end = fu_end) |>
  mutate(min_date = pmin(event_date, death_date, emigration_date, study_end, na.rm = T)) |>
  mutate(fu_time = interval(fu_start_2014, min_date) |> as.numeric("years")) |>
  mutate(status = case_when(
    !is.na(event_date) & min_date == event_date ~ "cvd",
    !is.na(event_code_death) & min_date == death_date ~ "cvd",
    !is.na(death_date) & min_date == death_date ~ "death",
    TRUE ~ "censored"
  )) |>
  mutate(status = case_when(
    emigration_date < event_date ~ "censored",
    death_date < event_date & is.na(event_code_death) ~ "death",
    TRUE ~ status
  )) |>
  mutate(status = factor(status, levels = c("censored", "cvd", "death")))

# Cumulative incidence from 2014 ----

cum_fit14 <- survfit(Surv(fu_time, status) ~ 1, data = surv_data_2014)

cum_fit_obj_2014 <- summary(cum_fit14, times = seq(0, 9, by = year_interval))

cvd_col <- which(cum_fit14$states == "cvd")

surv_table_2014 <-
  data.frame(
    time = cum_fit_obj_2014$time,
    n.risk = rowSums(cum_fit_obj_2014$n.risk),
    n.event = cum_fit_obj_2014$n.event[, cvd_col],
    n.censor = rowSums(cum_fit_obj_2014$n.censor),
    estimate = cum_fit_obj_2014$pstate[, cvd_col],
    std.error = cum_fit_obj_2014$std.err[, cvd_col],
    conf.low = cum_fit_obj_2014$lower[, cvd_col],
    conf.high = cum_fit_obj_2014$upper[, cvd_col],
    strata = country
  )

surv_table_2014_na <- surv_table_2014 %>%
  mutate(
    n.risk = replace(n.risk, n.risk <= min_cell, NA),
    n.event = replace(n.event, (n.event <= min_cell | n.censor <= min_cell), NA),
    n.censor = replace(n.censor, (n.event <= min_cell | n.censor <= min_cell), NA)
  )

write_csv(surv_table_2014_na, file = paste0(ci_path, "survfitAJ_", endpoint_name, "_", country, "14_18.csv"))

# Incidence rates by sex and age from 2014
events_sex_age_14 <- surv_data_2014 %>%
  filter(!is.na(age_categ)) %>%
  group_by(sex, age_categ) |>
  summarise(
    no_of_cases = sum(status == "cvd"),
    person_years = sum(fu_time)
  ) |>
  mutate(incidence100000py = no_of_cases * 100000 / person_years)

events_sex_age_all <- surv_data_2014 %>%
  filter(!is.na(age_categ)) %>%
  summarise(
    sex = NA,
    age_categ = NA,
    no_of_cases = sum(status == "cvd"),
    person_years = sum(fu_time)
  ) |>
  mutate(incidence100000py = no_of_cases * 100000 / person_years)

events_sex_age_14 <- rbind(events_sex_age_14, events_sex_age_all) |>
  mutate(
    no_of_cases = replace(no_of_cases, no_of_cases <= min_cell, NA),
    incidence100000py = replace(incidence100000py, is.na(no_of_cases), NA)
  )
write_csv(events_sex_age_14, file = paste0(ci_path, "sex_age_incidence_", endpoint_name, "_", country, "14_18.csv"))
