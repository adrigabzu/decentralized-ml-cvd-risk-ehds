## Description: Cox model of CVD with the predefined risk factors, and the
## forest table (hazard ratios with counts and prevalences) for 02_3.
##
## Author: Rachel B. Forster, Anna-Leena Vuorinen
## ------------------------------------

source("config.R")

library(tidyverse)
library(survival)
library(tableone)
library(lubridate)

# Parameters ----

output_path <- paste0(output_dir, "cox/")
dir.create(output_path, recursive = TRUE, showWarnings = FALSE)

# Start and end of the follow-up
fu_start <- observation_start
fu_end <- outcome_end + 1

# Data ----

predictor <- read_csv(predictors_file)
endpoints <- read_csv(endpoints_file)

predictor <- predictor %>% rename(any_of(c(lipid_lowering_drug = "lipid_lowering")))

wide_data <- left_join(predictor, endpoints, by = "Pid") %>%
  mutate(sex = as.factor(sex))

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

wide_data_corrected <- wide_data |>
  # Drop drug use and hospital diagnoses recorded after the CVD event
  mutate(across(
    matches("_drug$|_hosp$"),
    ~ if_else(
      !is.na(.) & !is.na(event_date) &
        get(paste0(cur_column(), "_date")) > event_date, NA_character_, .
    )
  )) |>
  mutate(across(
    matches("_drug_date$|_hosp_date$"),
    ~ if_else(!is.na(.) & !is.na(event_date) &
      . > event_date, as.Date(NA), .)
  )) |>
  # 0/1 indicators for drugs, hospital diagnoses and smoking
  mutate(across(matches("_drug$|_hosp$|smoking_status$"), ~ if_else(!is.na(.), 1, 0))) %>%
  mutate(across(matches("_drug$|_hosp$|smoking_status"), factor)) |>
  select(Pid, sex, age_years, emigration_date, event_code, event_date, event_code_death, death_date, matches("_drug$|_hosp$"), smoking_status)

# Follow-up time and status ----

surv_data <- wide_data_corrected %>%
  mutate(study_end = fu_end) |>
  # Follow-up ends at the first of CVD, death, emigration or study end
  mutate(min_date = pmin(event_date, death_date, emigration_date, study_end, na.rm = T)) |>
  mutate(fu_time = interval(fu_start, min_date) |> as.numeric("years")) |>
  mutate(status = case_when(
    !is.na(event_code) & event_date < fu_end ~ 1,
    !is.na(event_code_death) & death_date < fu_end ~ 1,
    TRUE ~ 0
  )) |>
  # Censor at emigration or a non-CVD death before the recorded event
  mutate(status = case_when(
    emigration_date < event_date ~ 0,
    death_date < event_date & is.na(event_code_death) ~ 0,
    TRUE ~ status
  )) |>
  mutate(status = factor(status, levels = (c(1, 0))))

# Follow-up time and number of cases for Table 1
row1 <- c("fu_cvd", summary(filter(surv_data, status == 1)$fu_time), sd(filter(surv_data, status == 1)$fu_time))
row2 <- c("fu_all", summary(surv_data$fu_time), sd(surv_data$fu_time))
row3 <- c("number of cases", sum(surv_data$status == 1), rep(NA, length(row1) - 2))
fu_table1 <- rbind(row1, row2, row3)
colnames(fu_table1)[ncol(fu_table1)] <- "sd"
print(fu_table1) |> write.csv(paste0(output_path, "table1_fu_", country, ".csv"))

# Cox model ----

surv_data <- surv_data %>%
  mutate(status = as.numeric(as.character(status)))

# Main effects only, for a readable forest plot. Age is continuous because
# age categories give very large effect sizes.
coxfit <- coxph(
  Surv(fu_time, status) ~ sex + age_years +
    lipid_lowering_drug +
    diabetes_drug +
    bp_lowering_drug +
    anti_thromb_drug +
    smoking_status,
  data = surv_data
)
summary_cfit <- summary(coxfit)
summary_cfit$concordance

# Forest table ----

forest_table <- data.frame(
  variable = rownames(summary_cfit$coefficients),
  HR = summary_cfit$conf.int[, "exp(coef)"],
  lower = summary_cfit$conf.int[, "lower .95"],
  upper = summary_cfit$conf.int[, "upper .95"],
  country = country
) |>
  mutate(
    hr_CI = sprintf("%.2f(%.2f- %.2f)", HR, lower, upper)
  )

# Counts and prevalences of the risk factors, shown next to the forest plot
prev_data <- surv_data |> select(sex, age_years, lipid_lowering_drug, diabetes_drug, bp_lowering_drug, anti_thromb_drug, smoking_status)
tbl1 <- CreateTableOne(vars = names(prev_data), data = prev_data, includeNA = TRUE)

tbl1_df <- as.data.frame(print(tbl1, quote = FALSE, noSpaces = TRUE, test = FALSE))
tbl1_df <- tbl1_df %>%
  rownames_to_column(var = "Variable") %>%
  separate(Overall, into = c("Count", "Percentage"), sep = "\\(", convert = TRUE) %>%
  mutate(
    Percentage = gsub("\\)", "", Percentage)
  )

# Skip the first row (n) so the rows match the model terms
forest_table <- forest_table %>%
  mutate(
    count = tbl1_df[2:nrow(tbl1_df), "Count"],
    prevalence = tbl1_df[2:nrow(tbl1_df), "Percentage"]
  )
# Age is continuous, so it has no count or prevalence
forest_table["age_years", c("count", "prevalence")] <- NA

rownames(forest_table) <- NULL
write.csv(forest_table, file = paste0(output_path, "forest_table_", country, ".csv"))
