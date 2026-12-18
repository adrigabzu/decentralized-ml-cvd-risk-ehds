## Description: Train the baseline models on the proxy risk factors: logistic
## regression on age and sex, and logistic regression and LightGBM on all
## proxy risk factors. Performance is assessed on the validation set.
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
variables4ml <- read_parquet(paste0(processed_dir, "variables4ml.parquet"))

var_train <- variables4ml %>%
  filter(subset == "train") %>%
  select(-Pid, -subset)

var_val <- variables4ml %>%
  filter(subset == "val") %>%
  select(-Pid, -subset)

# Models ----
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
    num_threads = !!n_cores, counts = FALSE
  ) %>%
  set_mode("classification") %>%
  translate()

model_glm <- logistic_reg() %>%
  set_engine("glm") %>%
  set_mode("classification") %>%
  translate()

models <- list(gbt = model_gbt, glm = model_glm)

# Tuning optimizes the first metric of a metric set
metric2optimize <- metric_set(brier_class)
performance_metrics <- metric_set(brier_class, roc_auc, pr_auc)

# Hyperparameter tuning ----
model_results <- list()

model_name <- "agesex"
for (model_type in c("glm")) {
  selected_train <- var_train |> select(age_years, sex, target)
  rec_model <- recipe(target ~ ., data = selected_train)

  cat("Tuning and saving model:", model_type, "_", model_name, "\n")
  model_tag <- paste0(model_type, "_", model_name)
  model_results[[model_tag]] <- tune_and_save_model(
    models[[model_type]], model_type, model_name,
    rec_model, selected_train, output_path, tuned
  )
}

model_name <- "selectedFeat"
for (model_type in c("glm", "gbt")) {
  rec_model <- recipe(target ~ ., data = var_train)

  cat("Tuning and saving model:", model_type, "_", model_name, "\n")
  model_tag <- paste0(model_type, "_", model_name)
  model_results[[model_tag]] <- tune_and_save_model(
    models[[model_type]], model_type, model_name,
    rec_model, var_train, output_path, tuned
  )
}

# Validation set performance ----

for (model_tag in names(model_results)) {
  cat("Evaluating model:", model_tag, "on assessment set\n")

  all_fit <- model_results[[model_tag]]$all_fit

  predictions <- predict(all_fit, var_val) %>%
    bind_cols(predict(all_fit, var_val, type = "prob")) %>%
    bind_cols(var_val %>% select(target))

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
