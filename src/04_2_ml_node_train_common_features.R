## Description: Train the LightGBM model on the common features selected by
## 04_1. This is the model shared with the other countries for 04_4.
## Performance is assessed on the validation set.
##
## Author: Adrian G. Zucco
## ------------------------------------

source("config.R")

library(arrow)
library(tidyverse)
library(tidymodels)
library(bonsai)
library(finetune)
library(lightgbm)
library(future)

source("_useful_functions.R")

set.seed(seed)
plan(multisession, workers = n_cores)

output_path <- paste0(output_dir, "models/")
dir.create(output_path, recursive = TRUE, showWarnings = FALSE)

# Load data ----
common_top_features <- read_csv(paste0(results_dir, "combined/common_features.csv")) %>%
  pull(Feature) %>%
  unique()

data4ml <- read_parquet(paste0(processed_dir, "data4ml.parquet"))
# If sex is a factor, recode it to 0 = male, 1 = female
# data4ml <- data4ml |> mutate(sex = as.integer(as.character(sex)))

data_train <- data4ml %>%
  filter(subset == "train") %>%
  select(-Pid, -subset)

data_val <- data4ml %>%
  filter(subset == "val") %>%
  select(-Pid, -subset)

# Models ----
# LightGBM checks min_n (min_data_in_leaf) against a count estimated from the
# hessian, which for a rare binary outcome lets leaves with one individual
# through. Each individual adds a hessian of p(1 - p) <= 0.25, so a leaf with a
# hessian sum of at least 0.25 * N has at least N individuals. This holds only
# without case weights, scale_pos_weight or is_unbalance.
min_hessian_per_leaf <- 0.25 * min_leaf_size

# Hyperparameters: https://parsnip.tidymodels.org/reference/details_boost_tree_lightgbm.html
# To skip tuning, set tuned to TRUE and replace each tune() with a fixed value,
# such as those in *_BestHyperparameters.csv from an earlier run
tuned <- FALSE
model_gbt <- boost_tree(
  learn_rate = tune(),
  stop_iter = tune(),
  mtry = 1.0,
  tree_depth = tune(),
  trees = tune(),
  # For privacy, do not set below 5
  min_n = !!min_leaf_size
) %>%
  set_engine("lightgbm",
    quiet = TRUE,
    min_sum_hessian_in_leaf = !!min_hessian_per_leaf,
    num_threads = !!n_cores, counts = FALSE
  ) %>%
  set_mode("classification") %>%
  translate()

models <- list(gbt = model_gbt)

# Tuning optimizes the first metric of a metric set
metric2optimize <- metric_set(brier_class)
performance_metrics <- metric_set(brier_class, roc_auc, pr_auc)

# Hyperparameter tuning ----
model_results <- list()

model_name <- "commonFeat"
for (model_type in c("gbt")) {
  selected_train <- data_train |> select(target, all_of(common_top_features))
  rec_model <- recipe(target ~ ., data = selected_train)

  cat("Tuning and saving model:", model_type, "_", model_name, "\n")
  model_tag <- paste0(model_type, "_", model_name)
  model_results[[model_tag]] <- tune_and_save_model(
    models[[model_type]], model_type, model_name,
    rec_model, selected_train, output_path, tuned,
    # Warn if a node in the saved .txt has fewer than min_leaf_size individuals
    min_leaf_count = min_leaf_size
  )
}

# Validation set performance ----

for (model_tag in names(model_results)) {
  cat("Evaluating model:", model_tag, "on assessment set\n")

  all_fit <- model_results[[model_tag]]$all_fit

  predictions <- predict(all_fit, data_val) %>%
    bind_cols(predict(all_fit, data_val, type = "prob")) %>%
    bind_cols(data_val %>% select(target))

  # Bootstrap 95% confidence intervals
  performance_val <- predictions %>%
    bootstraps(times = 1000, apparent = FALSE) %>%
    mutate(
      metrics = map(splits, ~ performance_metrics(
        analysis(.x),
        truth = target,
        estimate = .pred_class,
        .pred_1
      ))
    ) %>%
    unnest(metrics) %>%
    group_by(.metric) %>%
    summarize(
      estimate = mean(.estimate),
      conf.low = quantile(.estimate, 0.025),
      conf.high = quantile(.estimate, 0.975)
    )

  cat("Performance metrics for", model_tag, ":\n")
  print(performance_val)
  write_csv(performance_val, paste0(output_path, model_tag, "_performanceValSet.csv"))
}
