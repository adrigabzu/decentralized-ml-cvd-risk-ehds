## Description: Apply the four country models (shared LightGBM files in
## final_models/) to the local test set, alone and as an ensemble (mean of the
## predicted risks). Exports performance, calibration and confusion matrices
## without counts of min_cell or fewer.
##
## Author: Adrian G. Zucco
## ------------------------------------

source("config.R")

library(tidyverse)
library(tidymodels)
library(arrow)
library(lightgbm)
source("_useful_functions.R")

# The shared models predict P(CVD) and expect sex coded 0 = male, 1 = female
model_path <- models_dir
output_path <- paste0(output_dir, "models/")
dir.create(output_path, recursive = TRUE, showWarnings = FALSE)

pred_threshold <- 0.1 # Widely used in CVD prediction (Rao et al. 2025)

# Load models ----

# Model files are named <country>_<model>_trainedModel.<ext>
model_files <- list.files(
  path = model_path,
  pattern = "_gbt_commonFeat_trainedModel\\.txt$",
  full.names = TRUE
)

glm_model_files <- list.files(
  path = model_path,
  pattern = "_glm_.*_trainedModel\\.csv$",
  full.names = TRUE
)
cat("Found", length(glm_model_files), "GLM CSV model files to process.\n")
glm_model_files

glm_models <- list()
for (glm_file in glm_model_files) {
  glm_country <- str_extract(basename(glm_file), "^[^_]+")
  if (is.na(glm_country)) {
    warning(paste("Could not extract country from path:", glm_file))
    next
  }
  glm_model_df <- read_csv(glm_file, show_col_types = FALSE)
  glm_key <- paste0(glm_country, "_", glm_model_df$model_name)
  cat("Loaded GLM model:", glm_key, "\n")
  glm_models[[glm_key]] <- list(csv_path = glm_file, model_df = glm_model_df)
}

models <- list()
cat("Found", length(model_files), "model files to process.\n")

for (file_path in model_files) {
  model_country <- str_extract(basename(file_path), "^[^_]+")

  if (is.na(model_country)) {
    warning(paste("Could not extract country from path:", file_path))
    next
  }

  model_key <- basename(file_path) %>%
    str_remove("_trainedModel\\.txt$")
  cat("Processing model:", model_key, "\n")

  model <- lgb.load(file_path)

  # Feature names, in the order the model expects
  model_text <- readLines(file_path)
  feature_names_line <- model_text[grep("^feature_names=", model_text)]
  feature_names <- str_split(
    str_remove(feature_names_line, "feature_names="), " "
  )[[1]]

  models[[model_key]] <- list(
    "model" = model, "features" = feature_names
  )
}

# All models should use the same features
for (model_name in names(models)) {
  cat("\nModel:", model_name, "\n")
  print(models[[model_name]]$features)
}

# Load data ----
cat("\nLoading data for evaluation...\n")
data4ml <- read_parquet(paste0(processed_dir, "data4ml.parquet")) %>%
  mutate(
    age_years = age,
    sex = as.integer(as.character(sex))
  )

if (!all(data4ml$sex %in% c(0, 1))) {
  stop("sex must be coded 0 = male, 1 = female (common data model)")
}

data_test <- data4ml %>%
  filter(subset == "test") %>%
  # Event level (1) first, as yardstick expects by default
  mutate(target = factor(target, levels = c(1, 0))) %>%
  select(-subset) # Keep Pid for joining predictions
glimpse(data_test)

data_test_glm <- data_test %>%
  select(Pid, age_years, sex)

# Predictions ----

results <- list()
performance_metrics <- metric_set(brier_class, roc_auc, pr_auc)

all_predictions_for_joining <- list()

for (model_name in names(models)) {
  assessment_data <- data_test
  model <- models[[model_name]]$model
  feature_names <- models[[model_name]]$features

  cat("\n\n############# Generating predictions for model:", model_name, "on assessment set\n")

  assessment_matrix <- tryCatch(
    {
      as.matrix(assessment_data %>% select(all_of(feature_names)))
    },
    error = function(e) {
      cat("Error in creating assessment matrix for model:", model_name, "\n")
      cat("Error message:", e$message, "\n")
      NULL
    }
  )
  if (is.null(assessment_matrix)) next

  raw_predictions <- predict(model, assessment_matrix, type = "response")

  current_country <- str_extract(model_name, "^[^_]+")

  model_preds_df <- assessment_data %>%
    select(Pid) %>%
    mutate(!!sym(paste0("pred_", current_country)) := raw_predictions)

  all_predictions_for_joining[[model_name]] <- model_preds_df
}

# GLMs, for comparison only
glm_predictions_for_joining <- list()
for (glm_key in names(glm_models)) {
  glm_csv_path <- glm_models[[glm_key]]$csv_path
  glm_country <- str_extract(glm_key, "^[^_]+")
  glm_name <- glm_models[[glm_key]]$model_df$model_name

  cat("\n############# Generating GLM predictions for:", glm_key, "\n")
  glm_preds <- predict_from_glm_csv(glm_csv_path, data_test_glm)

  glm_pred_col <- paste0("pred_", glm_country, "_", glm_name)
  glm_preds_df <- data_test_glm %>%
    select(Pid) %>%
    mutate(!!sym(glm_pred_col) := glm_preds$.pred_1)
  glm_predictions_for_joining[[glm_key]] <- glm_preds_df
}

# Performance ----
cat("\n\n############# Evaluating Ensemble Model on assessment set\n")

final_predictions_df <- data_test %>% select(Pid, target)

for (model_name in names(all_predictions_for_joining)) {
  final_predictions_df <- final_predictions_df %>%
    left_join(all_predictions_for_joining[[model_name]], by = "Pid")
}

for (glm_key in names(glm_predictions_for_joining)) {
  final_predictions_df <- final_predictions_df %>%
    left_join(glm_predictions_for_joining[[glm_key]], by = "Pid")
}

# The ensemble is the mean of the GBDT models only
pred_cols_gbt <- names(final_predictions_df)[str_detect(names(final_predictions_df), "^pred_") & !str_detect(names(final_predictions_df), "_glm_")]
pred_cols_glm <- names(final_predictions_df)[str_detect(names(final_predictions_df), "_glm_")]
pred_cols <- c(pred_cols_gbt, pred_cols_glm)

final_predictions_df <- final_predictions_df %>%
  rowwise() %>%
  mutate(pred_mean = mean(c_across(all_of(pred_cols_gbt)), na.rm = TRUE)) %>%
  ungroup() %>%
  mutate(.pred_class_ensemble = factor(if_else(pred_mean >= pred_threshold, 1, 0), levels = c(1, 0)))

all_perf <- list()

# Set ci_all to FALSE to skip the bootstrap CIs for the single models
ci_all <- TRUE
for (col in pred_cols) {
  class_col <- paste0(".pred.class", col)
  final_predictions_df <- final_predictions_df %>%
    mutate(
      !!class_col := factor(if_else(.data[[col]] >= pred_threshold, 1, 0), levels = c(1, 0))
    )

  if (ci_all) {
    perf <- bootstrap_metrics(
      final_predictions_df,
      truth_col = "target",
      estimate_col = class_col,
      prob_col = col
    ) %>%
      mutate(model = col)

    all_perf[[col]] <- perf
  } else {
    perf <- performance_metrics(
      final_predictions_df,
      truth = target,
      estimate = .data[[class_col]],
      col
    ) %>%
      select(.metric, estimate = .estimate) %>%
      mutate(model = col)
  }

  all_perf[[col]] <- perf
}

all_perf[["pred_mean"]] <- bootstrap_metrics(
  final_predictions_df,
  truth_col = "target",
  estimate_col = ".pred_class_ensemble",
  prob_col = "pred_mean"
) %>%
  mutate(model = "ensemble_mean")

results_tbl <- bind_rows(all_perf)
results[["all_models"]] <- results_tbl
print(results_tbl)
write_csv(results_tbl, paste0(output_path, "performances_commonfeat_model.csv"))

# Confusion matrices of the GBDT models, counts of min_cell or fewer set to NA
pred_country <- paste0(".pred.class", pred_cols_gbt)
conf_list <- lapply(pred_country, function(col) {
  cm <- table(
    Predicted = final_predictions_df[[col]],
    Actual = final_predictions_df$target
  )
}) %>% set_names(pred_country)
print(conf_list)
conf_list_flat <- unlist(conf_list)
df <- data.frame(
  Names = names(conf_list_flat),
  value = if_else(conf_list_flat <= min_cell, NA, conf_list_flat)
)
write_csv(df, paste0(output_path, "confusion_matrices.csv"))

# Ensemble calibration ----

calibration_summary <- calculate_calibration_data(
  data = final_predictions_df,
  truth_col = "target",
  estimate_col = "pred_mean",
  num_bins = 20,
  event_level = 1,
  bin_style = "equal_width"
)

cat("--- Generated Calibration Data ---\n")
print(calibration_summary)

calibration_summary %>%
  mutate(test = country) %>%
  # Do not export bins with min_cell or fewer cases or non-cases
  filter(n_obs * observed_prop > min_cell, n_obs * (1 - observed_prop) > min_cell) %>%
  write_csv(paste0(output_path, "calibration_summary_commonfeat_model.csv"))

cat("\n--- Generating Plot ---\n")
ggplot(calibration_summary, aes(x = predicted_prob_mean, y = observed_prop)) +
  # Perfect calibration
  geom_abline(
    linetype = "dashed",
    color = "gray50"
  ) +
  geom_ribbon(
    aes(ymin = conf.low, ymax = conf.high),
    fill = "skyblue",
    alpha = 0.3
  ) +
  geom_line(
    color = "midnightblue",
    linewidth = 1
  ) +
  geom_point(
    aes(size = n_obs),
    color = "midnightblue",
    alpha = 0.8
  ) +
  coord_cartesian(
    xlim = c(0, 1),
    ylim = c(0, 1)
  ) +
  scale_size_continuous(range = c(2, 8), guide = "none") +
  labs(
    x = "Mean Predicted Probability",
    y = "Event rate"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    legend.position = "bottom",
    plot.title = element_text(face = "bold")
  )

# Distribution of the ensemble risk ----
final_predictions_df <- final_predictions_df %>% mutate(target = factor(target,
  levels = c("0", "1"),
  labels = c("non-CVD", "CVD")
))

violinp <- ggplot(final_predictions_df, aes(x = target, y = pred_mean)) +
  geom_violin(
    trim = FALSE,
    fill = country_colours[country],
    color = "grey40",
    linewidth = 0.6,
    alpha = 0.6
  ) +
  stat_summary(
    fun = median,
    geom = "crossbar",
    width = 0.005,
    fatten = 3,
    fill = "white",
    color = "black"
  ) +
  stat_summary(
    fun.data = function(x) {
      data.frame(
        ymin = quantile(x, 0.05),
        ymax = quantile(x, 0.95)
      )
    },
    geom = "errorbar",
    width = 0.01,
    linewidth = 0.5
  ) +
  scale_y_continuous(limits = c(0, 1), breaks = seq(0, 1, 0.2)) +
  labs(
    y = "Predicted risk of cardiovascular outcome",
  ) +
  theme_minimal()

violinp

ggsave(
  filename = paste0(output_path, "violinplot_", country, ".png"),
  plot = violinp, width = 7, height = 6, dpi = 300
)

# Mirrored density plot: CVD cases above y = 0, non-CVD cases below
density_df <- final_predictions_df %>%
  select(target, pred_mean)

density_pos <- density_df %>% filter(target == "CVD")
density_neg <- density_df %>% filter(target == "non-CVD")

densityp <- ggplot() +
  geom_density(
    data = density_pos,
    aes(x = pred_mean, y = after_stat(density)),
    fill = country_colours[country],
    color = "grey30",
    alpha = 0.7,
    linewidth = 0.4
  ) +
  geom_density(
    data = density_neg,
    aes(x = pred_mean, y = -after_stat(density)),
    fill = country_colours[country],
    color = "grey30",
    alpha = 0.3,
    linewidth = 0.4
  ) +
  geom_hline(yintercept = 0, color = "black", linewidth = 0.4) +
  geom_vline(xintercept = pred_threshold, linetype = "dashed", color = "grey20") +
  scale_x_continuous(limits = c(0, 1), breaks = seq(0, 1, 0.2)) +
  labs(
    x = "Predicted risk of cardiovascular outcome",
    y = "Density (CVD above 0, non-CVD below)"
  ) +
  theme_minimal() +
  theme(
    axis.text.y = element_blank(),
    axis.ticks.y = element_blank()
  )

densityp

ggsave(
  filename = paste0(output_path, "densityplot_", country, ".png"),
  plot = densityp, width = 7, height = 6, dpi = 300
)
