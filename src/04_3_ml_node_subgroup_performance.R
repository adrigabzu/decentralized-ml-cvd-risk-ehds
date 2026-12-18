## Description: Performance and calibration on the test set by age group and
## sex. Calibration bins with min_cell or fewer cases or non-cases are not
## exported.
##
## Author: Adrian G. Zucco
## ------------------------------------

source("config.R")

library(arrow)
library(tidyverse)
library(tidymodels)
library(bonsai)
library(lightgbm)

source("_useful_functions.R")

cal_bins <- 10

models_path <- paste0(output_dir, "models/")
output_path <- paste0(output_dir, "explained/")
dir.create(output_path, recursive = TRUE, showWarnings = FALSE)

# Load data ----
data4ml <- read_parquet(paste0(processed_dir, "data4ml.parquet")) |>
  mutate(
    # Event level (1) first, as yardstick expects by default
    target = factor(target, levels = c(1, 0)),
    age = as.integer(age),
    age_years = age,
    age_categ = factor(
      cut(
        age_years,
        breaks = c(18, 45, 65, 75, 120),
        labels = c("18-44", "45-64", "65-74", "75-85"),
        right = FALSE
      )
    ),
    sex = factor(sex, levels = c(0, 1))
  )

data_test <- data4ml %>%
  filter(subset == "test") %>%
  select(-Pid, -subset)

# Load models ----

all_fit_glm <- read_rds(paste0(models_path, "glm_agesex_trainedModel.rds"))
# all_fit_gbt <- read_rds(paste0(models_path, "gbt_allFeat_trainedModel.rds"))
all_fit_gbt <- read_rds(paste0(models_path, "gbt_commonFeat_trainedModel.rds"))

models <- list(
  glm_agesex = all_fit_glm,
  gbt_common = all_fit_gbt
)

# Test set predictions ----

performance_metrics <- metric_set(brier_class, roc_auc, pr_auc)

# Predict on the test set and print overall performance (NULL on error)
calculate_model_performance <- function(model_obj, test_data, model_name) {
  tryCatch(
    {
      predictions <- predict(model_obj, test_data, type = "prob") %>%
        mutate(.pred_class = if_else(.pred_1 >= 0.5, 1, 0)) %>%
        bind_cols(test_data %>% select(target, age_categ, sex))

      performance <- predictions %>%
        performance_metrics(
          truth = target,
          estimate = .pred_class,
          .pred_1
        )

      cat("Performance metrics for", model_name, ":\n")
      print(performance)

      return(predictions)
    },
    error = function(e) {
      cat("Error calculating performance for", model_name, ":", e$message, "\n")
      return(NULL)
    }
  )
}

predictions_list <- list()
for (model_tag in names(models)) {
  cat("\n====================================================\n")
  cat("Generating predictions for model:", model_tag, "\n")
  cat("====================================================\n")

  predictions_list[[model_tag]] <- calculate_model_performance(
    models[[model_tag]],
    data_test,
    model_tag
  )
}

predictions_list <- predictions_list[!sapply(predictions_list, is.null)]

# Performance by age group and sex ----

all_performance_results <- list()
groups_to_assess <- c("age_categ", "sex")

for (model_tag in names(predictions_list)) {
  cat("----------------------------------------------------\n")
  cat("Calculating performance for model:", model_tag, "\n")
  cat("----------------------------------------------------\n")

  model_predictions <- predictions_list[[model_tag]]

  for (group_var in groups_to_assess) {
    cat("  Assessing by group:", group_var, "\n")
    unique_categories <- unique(model_predictions[[group_var]])

    for (category in unique_categories) {
      cat("    -> Processing Category:", as.character(category), "\n")

      filtered_data <- model_predictions %>%
        filter(!!sym(group_var) == category)

      if (nrow(filtered_data) > 10) {
        metrics_df <- bootstrap_metrics(filtered_data)

        if (nrow(metrics_df) > 0) {
          result_with_metadata <- metrics_df %>%
            mutate(
              model_name = model_tag,
              group_assessed = group_var,
              group_category = as.character(category),
              .before = 1
            )
          all_performance_results <- append(all_performance_results, list(result_with_metadata))
        }
      }
    }
  }
}

final_performance_table <- bind_rows(all_performance_results) %>%
  select(
    model_name,
    group_assessed,
    group_category,
    .metric,
    estimate,
    conf.low,
    conf.high
  )

cat("\n\n####################################################\n")
cat("###   Consolidated Performance Metrics by Group  ###\n")
cat("####################################################\n\n")
print(final_performance_table, n = 50)

write_csv2(final_performance_table, paste0(output_path, "performance_by_group.csv"))

# Calibration by age group and sex ----

all_calibration_results <- list()

for (model_tag in names(predictions_list)) {
  model_predictions <- predictions_list[[model_tag]]

  for (group_var in groups_to_assess) {
    unique_categories <- unique(model_predictions[[group_var]])

    for (category in unique_categories) {
      filtered_data <- model_predictions %>%
        filter(!!sym(group_var) == category)

      if (nrow(filtered_data) > cal_bins) {
        calibration_summary <- calculate_calibration_data(
          data = filtered_data,
          truth_col = "target",
          estimate_col = ".pred_1",
          num_bins = cal_bins,
          event_level = 1,
          bin_style = "equal_width"
        )

        if (nrow(calibration_summary) > 0) {
          result_with_metadata <- calibration_summary %>%
            mutate(
              model_name = model_tag,
              group_assessed = group_var,
              group_category = as.character(category),
              .before = 1
            )
          all_calibration_results <- append(all_calibration_results, list(result_with_metadata))
        }
      }
    }
  }
}

final_calibration_table <- bind_rows(all_calibration_results)

cat("--- Generated Calibration Data ---\n")
print(final_calibration_table, n = 50)

# Do not export bins with min_cell or fewer cases or non-cases
final_calibration_table |>
  filter(n_obs * observed_prop > min_cell, n_obs * (1 - observed_prop) > min_cell) |>
  write_csv2(paste0(output_path, "calibration_by_group.csv"))
