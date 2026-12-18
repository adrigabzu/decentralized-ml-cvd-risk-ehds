## Description: Minimum sample size to develop the 5-year CVD risk models in
## each country, with the criteria of Riley et al. (BMJ 2020) for binary
## outcomes (Supplementary Table 6).
##
## Author: Alex, Adrian G. Zucco
## ------------------------------------

source("config.R")

library(tidyverse)
library(pmsampsize)

output_path <- paste0(results_dir, "combined/")
dir.create(output_path, recursive = TRUE, showWarnings = FALSE)

# Inputs ----

# Candidate predictor parameters of the final model
n_parameters <- 25

# Cohort size, crude CVD incidence rate per 1000 person-years and validation
# ROC-AUC of the final 25-predictor model (Table 2) in each country
cohorts <- tribble(
  ~country,  ~cohort_size, ~crude_rate, ~auc,
  "Denmark",      4189421,        8.48, 0.829,
  "Finland",      4145550,        9.90, 0.868,
  "France",      11744558,        5.02, 0.833,
  "Norway",       3637535,        9.92, 0.856
)

# Sample size ----

# Risk of the outcome within the 5-year prediction window
cohorts <- cohorts |>
  mutate(prevalence = 1 - exp(-crude_rate / 1000 * 5))

sample_size <- cohorts |>
  mutate(result = pmap(list(prevalence, auc), function(prevalence, auc) {
    pmsampsize(
      type = "b",
      parameters = n_parameters,
      prevalence = prevalence,
      cstatistic = auc,
      shrinkage = 0.90,
      seed = 123456
    )
  })) |>
  mutate(
    cox_snell_r2 = map_dbl(result, "rsquared"),
    nagelkerke_r2 = map_dbl(result, "nag_r2"),
    min_sample_size = map_dbl(result, "sample_size"),
    min_events = map_dbl(result, "events"),
    epp = map_dbl(result, "EPP"),
    times_required = cohort_size / min_sample_size
  ) |>
  select(-result)

# Table as in the supplementary material
sample_size |>
  transmute(
    Country = country,
    `Cohort size` = format(cohort_size, big.mark = ",", trim = TRUE),
    `Target C-statistic` = auc,
    `5-year outcome proportion (%)` = round(prevalence * 100, 2),
    `Cox-Snell R2` = round(cox_snell_r2, 4),
    `Minimum sample size required` = format(min_sample_size, big.mark = ",", trim = TRUE),
    `Minimum events required` = round(min_events),
    EPP = round(epp, 2)
  ) |>
  print(width = Inf)

write_csv(sample_size, paste0(output_path, "sample_size.csv"))
