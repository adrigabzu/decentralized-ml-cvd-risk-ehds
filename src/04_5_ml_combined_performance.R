## Description: Combine the performance and calibration results exported by
## each country (validation set, subgroups, cross-country test set and
## ensemble) into tables and figures.
##
## Author: Adrian G. Zucco
## ------------------------------------

source("config.R")

library(tidyverse)
library(tidymodels)
library(writexl)
library(broom)
library(patchwork)

source("_useful_functions.R")

combined_path <- paste0(results_dir, "combined/")

# Setup ----
base_path <- results_dir

# Country of a file under results/<country>/
country_from_path <- function(path) str_extract(path, "(?<=results/).*?(?=/)")

# Scaled Brier = 1 - Brier/Bmax, where Bmax is the Brier score of a model that
# always predicts the prevalence. Bmax per country is the "Bmax" row of
# prevalences_calc.xlsx (FIN is renamed to FI).
prev_raw <- readxl::read_excel(paste0(combined_path, "prevalences_calc.xlsx"))
bmax_row <- prev_raw[prev_raw[[1]] == "Bmax", -1]
bmax_vec <- as.numeric(bmax_row)

bmax_df <- tibble(
  country = recode(colnames(bmax_row), FIN = "FI"),
  bmax = bmax_vec
)

# Performance on the validation set ----

performance_files <- list.files(
  path = base_path, pattern = "performanceValSet.csv$",
  recursive = TRUE, full.names = TRUE
)
performance_files

perf_datasets <- list()
for (file_path in performance_files) {
  country <- country_from_path(file_path)

  model_feat <- basename(file_path) %>%
    str_remove("_performanceValSet.csv") %>%
    str_split("_") %>%
    unlist()

  performance_data <- read_csv(file_path) %>%
    mutate(
      country = country,
      model = model_feat[1],
      features = model_feat[2]
    )

  # Keep only the columns shared with the other countries
  if (country == "FR") {
    performance_data <- performance_data %>%
      select(country, model, features, .metric, estimate, conf.low, conf.high)

    print(performance_data)
  }

  perf_datasets[[paste0(country, "_", model_feat[1], "_", model_feat[2])]] <- performance_data
}

# Denmark exported all validation results in one file
dk_val_file <- paste0(base_path, "DK/models/performancesValSet.csv")
if (file.exists(dk_val_file)) {
  perf_datasets[["DK"]] <- read_csv(dk_val_file) %>%
    mutate(country = "DK") %>%
    separate(filename, into = c("model", "features"), sep = "_")
}

# The validation-set files are not stored in results/; skip this table without them
if (length(perf_datasets) > 0) {
  performance_data_combined <- bind_rows(perf_datasets)

  scaled_brier_val <- performance_data_combined %>%
    filter(.metric == "brier_class") %>%
    left_join(bmax_df, by = "country") %>%
    mutate(
      .metric     = "brier_scaled",
      scaled_est  = 1 - estimate / bmax,
      scaled_low  = 1 - conf.high / bmax, # Bounds swap: lower Brier is better
      scaled_high = 1 - conf.low / bmax,
      estimate    = scaled_est,
      conf.low    = scaled_low,
      conf.high   = scaled_high
    ) %>%
    select(-bmax, -scaled_est, -scaled_low, -scaled_high)

  val_performance_table <- bind_rows(performance_data_combined, scaled_brier_val) %>%
    # Estimate (CI) as text, one column per country and metric
    mutate(
      performance = paste0(round(estimate, 3), " (", round(conf.low, 3), "-", round(conf.high, 3), ")"),
      country_metric = paste0(country, "_", .metric)
    ) %>%
    select(country_metric, model, features, performance) %>%
    pivot_wider(names_from = country_metric, values_from = performance) %>%
    arrange(DK_roc_auc) %>%
    filter(features != "lowermtry")

  val_performance_table |>
    write_xlsx(paste0(combined_path, "performancesValSet_combined.xlsx"))
}

# Performance by subgroup ----

fair_performance_files <- list.files(
  path = base_path, pattern = "performance_by_group.csv$",
  recursive = TRUE, full.names = TRUE
)
fair_performance_files

fair_perf_data <- list()
for (file_path in fair_performance_files) {
  country <- country_from_path(file_path)

  performance_data <- read_csv2(file_path) %>%
    mutate(country = country)

  fair_perf_data[[country]] <- performance_data
}

logreg_label <- "Logistic regression with age and sex"
gbdt_label <- "GBDT with common features"

fair_perf_data_raw <- bind_rows(fair_perf_data) |>
  mutate(
    group_category = case_when(
      group_category == "0" ~ "Male",
      group_category == "1" ~ "Female",
      group_category == "75+" ~ "75-85", # Older exports
      TRUE ~ group_category
    ),
    model_name = case_when(
      model_name == "glm_agesex" ~ logreg_label,
      model_name == "gbt_common" ~ gbdt_label,
      TRUE ~ model_name
    )
  )

# Scaled Brier by subgroup. It uses the country-level Bmax, as Bmax by subgroup
# is not available.
scaled_brier_fair <- fair_perf_data_raw |>
  filter(.metric == "brier_class") |>
  left_join(bmax_df, by = "country") |>
  mutate(
    .metric     = "brier_scaled",
    scaled_est  = 1 - estimate / bmax,
    scaled_low  = 1 - conf.high / bmax,
    scaled_high = 1 - conf.low / bmax,
    estimate    = scaled_est,
    conf.low    = scaled_low,
    conf.high   = scaled_high
  ) |>
  select(-bmax, -scaled_est, -scaled_low, -scaled_high)

fair_perf_data_processed <- bind_rows(
  fair_perf_data_raw |> filter(.metric != "brier_class"),
  scaled_brier_fair
) |>
  mutate(metric = case_when(
    .metric == "roc_auc" ~ "ROC-AUC",
    .metric == "pr_auc" ~ "PR-AUC",
    .metric == "brier_scaled" ~ "Scaled Brier",
    TRUE ~ .metric
  ))

# Plot of performance by subgroup ----

# Colorblind-friendly country colors
country_colors <- c(
  "DK" = "#D81B60",
  "FI" = "#1E88E5",
  "FR" = "#FFC107",
  "NO" = "#004D40"
)

# Full country names for legends
country_full_names <- c(
  "DK" = "Denmark",
  "FI" = "Finland",
  "FR" = "France",
  "NO" = "Norway"
)

# ROC-AUC on top, PR-AUC below
fair_perf_plot_roc <- fair_perf_data_processed %>%
  filter(metric == "ROC-AUC") %>%
  ggplot(aes(
    x = group_category,
    y = estimate,
    color = country,
    shape = model_name
  )) +
  geom_point(position = position_dodge(width = 0.8), size = 3) +
  geom_errorbar(
    aes(ymin = conf.low, ymax = conf.high),
    position = position_dodge(width = 0.8),
    width = 0.2,
    linewidth = 0.7
  ) +
  facet_grid(cols = vars(group_category), scales = "free_x") +
  scale_color_manual(values = country_colors, labels = country_full_names[names(country_colors)]) +
  scale_y_continuous(breaks = scales::pretty_breaks(n = 8)) +
  labs(
    x = NULL,
    y = "ROC-AUC",
    color = "Country",
    shape = "Model"
  ) +
  guides(shape = "none") +
  theme_minimal(base_size = 20) +
  theme(
    axis.text.x = element_blank(),
    axis.ticks.x = element_blank(),
    legend.position = "top",
    panel.spacing = unit(1.0, "lines"),
    strip.text = element_text(face = "bold"),
    panel.border = element_rect(fill = NA, color = "black"),
    strip.text.x = element_blank()
  )

fair_perf_plot_pr <- fair_perf_data_processed %>%
  filter(metric == "PR-AUC") %>%
  ggplot(aes(
    x = group_category,
    y = estimate,
    color = country,
    shape = model_name
  )) +
  geom_point(position = position_dodge(width = 0.8), size = 3) +
  geom_errorbar(
    aes(ymin = conf.low, ymax = conf.high),
    position = position_dodge(width = 0.8),
    width = 0.2,
    linewidth = 0.7
  ) +
  facet_grid(cols = vars(group_category), scales = "free_x") +
  scale_color_manual(values = country_colors, labels = country_full_names[names(country_colors)]) +
  scale_y_continuous(breaks = scales::pretty_breaks(n = 8)) +
  labs(
    x = "Population",
    y = "PR-AUC",
    color = "Country",
    shape = "Model"
  ) +
  guides(color = "none") +
  theme_minimal(base_size = 18) +
  theme(
    legend.position = "bottom",
    panel.spacing = unit(1.0, "lines"),
    strip.text = element_text(face = "bold"),
    panel.border = element_rect(fill = NA, color = "black"),
    strip.text.x = element_blank()
  )

# Country legend above the ROC-AUC panel, model legend below the PR-AUC panel
fair_perf_plot <- (fair_perf_plot_roc / fair_perf_plot_pr) +
  plot_layout(ncol = 1, heights = c(1, 1))

fair_perf_plot

ggsave(
  paste0(combined_path, "fair_performance_dot_plot.png"),
  plot = fair_perf_plot, width = 12, height = 8, dpi = 300
)

# GBDT versus logistic regression by subgroup ----
# Delta is GBDT minus logistic regression, so a positive delta favors GBDT
subgroup_model_comparison <- fair_perf_data_processed %>%
  filter(model_name %in% c(logreg_label, gbdt_label)) %>%
  mutate(model_short = if_else(model_name == gbdt_label, "gbdt", "logreg")) %>%
  select(
    country, group_assessed, group_category, metric, model_short,
    estimate, conf.low, conf.high
  ) %>%
  pivot_wider(
    names_from  = model_short,
    values_from = c(estimate, conf.low, conf.high)
  ) %>%
  mutate(
    delta = estimate_gbdt - estimate_logreg
  ) %>%
  arrange(metric, group_assessed, desc(delta))

# Delta summary across countries for each metric and subgroup
overall_delta_summary <- subgroup_model_comparison %>%
  group_by(metric, group_category) %>%
  summarize(
    mean_delta = mean(delta, na.rm = TRUE),
    median_delta = median(delta, na.rm = TRUE),
    min_delta = min(delta, na.rm = TRUE),
    max_delta = max(delta, na.rm = TRUE),
    n_subgroups = n()
  ) |>
  arrange(metric, desc(mean_delta))
overall_delta_summary

# Formatted table for the manuscript
subgroup_comparison_summary <- subgroup_model_comparison %>%
  mutate(
    logreg_fmt = sprintf(
      "%.3f [%.3f\u2013%.3f]",
      estimate_logreg, conf.low_logreg, conf.high_logreg
    ),
    gbdt_fmt = sprintf(
      "%.3f [%.3f\u2013%.3f]",
      estimate_gbdt, conf.low_gbdt, conf.high_gbdt
    ),
    delta_fmt = sprintf("%+.3f", delta)
  ) %>%
  select(
    country, group_assessed, group_category, metric,
    logreg_fmt, gbdt_fmt, delta_fmt
  )

subgroup_comparison_summary

write_csv(
  subgroup_comparison_summary,
  paste0(combined_path, "subgroup_model_comparison_summary.csv")
)

# Calibration by subgroup ----

fair_calib_files <- list.files(
  path = base_path, pattern = "calibration_by_group.csv$",
  recursive = TRUE, full.names = TRUE
)
fair_calib_files

fair_calib_data <- list()
for (file_path in fair_calib_files) {
  country <- country_from_path(file_path)

  performance_data <- read_csv2(file_path) %>%
    mutate(country = country)

  fair_calib_data[[country]] <- performance_data
}

fair_calib_data_processed <- bind_rows(fair_calib_data) |>
  mutate(
    group_category = case_when(
      group_category == "0" ~ "Male",
      group_category == "1" ~ "Female",
      group_category == "75+" ~ "75-85", # Older exports
      TRUE ~ group_category
    ),
    model_name = case_when(
      model_name == "glm_agesex" ~ "LogReg",
      model_name == "gbt_common" ~ "GBDT",
      TRUE ~ model_name
    ),
    group_assessed = case_when(
      group_assessed == "age_categ" ~ "by age groups",
      group_assessed == "sex" ~ "by sex",
      TRUE ~ group_assessed
    )
  ) |>
  filter(n_obs > 20)

calibration_plot <- fair_calib_data_processed %>%
  filter(!is.na(observed_prop)) %>%
  ggplot(aes(
    x = predicted_prob_mean,
    y = observed_prop,
    color = group_category,
    fill = group_category
  )) +
  geom_abline(
    intercept = 0, slope = 1, linetype = "dashed", color = "gray50"
  ) +
  geom_ribbon(
    aes(ymin = conf.low, ymax = conf.high),
    alpha = 0.2,
    color = NA
  ) +
  geom_line(linewidth = 0.8) +
  geom_point(size = 2) +
  facet_grid(
    cols = vars(country),
    rows = vars(model_name, group_assessed)
  ) +
  coord_equal(xlim = c(0, 1), ylim = c(0, 1)) +
  labs(
    x = "Mean Predicted Probability",
    y = "Observed Proportion",
    color = "Group",
    fill = "Group"
  ) +
  theme_minimal(base_size = 16) +
  theme(
    legend.position = "right",
    strip.text = element_text(face = "bold"),
    panel.spacing = unit(1.5, "lines"),
    axis.text.x = element_text(angle = 45, hjust = 1)
  )

calibration_plot

ggsave(
  paste0(combined_path, "calibration_by_group_plot.png"),
  plot = calibration_plot, width = 16, height = 12, dpi = 300
)

# Calibration slope by subgroup ----
# Linear regression of observed on predicted proportion across bins, weighted
# by n_obs. A slope near 1 and intercept near 0 mean good calibration.
calibration_slope_subgroup <- fair_calib_data_processed %>%
  as_tibble() %>%
  filter(!is.na(observed_prop), !is.na(predicted_prob_mean), n_obs > 20) %>%
  nest(.by = c(country, model_name, group_assessed)) %>%
  mutate(results = map(data, ~ {
    if (nrow(.x) < 2) {
      return(tibble(
        n_bins        = nrow(.x),
        intercept     = NA_real_,
        slope         = NA_real_,
        slope_p_value = NA_real_,
        r_squared     = NA_real_
      ))
    }

    fit <- tryCatch(
      lm(observed_prop ~ predicted_prob_mean, weights = n_obs, data = .x),
      error = function(e) NULL
    )

    if (is.null(fit)) {
      return(tibble(
        n_bins        = nrow(.x),
        intercept     = NA_real_,
        slope         = NA_real_,
        slope_p_value = NA_real_,
        r_squared     = NA_real_
      ))
    }

    coefs <- broom::tidy(fit)
    fit_stats <- broom::glance(fit)

    tibble(
      n_bins        = nrow(.x),
      intercept     = coefs$estimate[coefs$term == "(Intercept)"],
      slope         = coefs$estimate[coefs$term == "predicted_prob_mean"],
      slope_p_value = coefs$p.value[coefs$term == "predicted_prob_mean"],
      r_squared     = fit_stats$r.squared
    )
  })) %>%
  select(-data) %>%
  unnest(results) %>%
  arrange(country, model_name, group_assessed)

calibration_slope_subgroup

write_csv(
  calibration_slope_subgroup,
  paste0(combined_path, "calibration_slope_by_subgroup.csv")
)

# Cross-country performance on the test sets ----

perf_test_files <- list.files(
  path = base_path, pattern = "performances_commonfeat_model.csv$",
  recursive = TRUE, full.names = TRUE
)
perf_test_files

perf_test_datasets <- list()
for (file_path in perf_test_files) {
  country <- country_from_path(file_path)
  print(country)
  performance_data <- read_csv(file_path) |>
    mutate(test = country) |>
    # Older exports name the models pred_FIN and pred_NOR
    mutate(model = str_replace(model, "pred_NOR$", "pred_NO") |> str_replace("pred_FIN$", "pred_FI"))

  perf_test_datasets[[country]] <- performance_data
}

performance_test_data_combined <- bind_rows(perf_test_datasets)

# Training and test country of each result
perf_clean <- performance_test_data_combined %>%
  mutate(
    train = if_else(
      model == "ensemble_mean",
      "Ensemble",
      stringr::str_remove(model, "^pred_")
    ),
    self = train == test,
    metric_key = .metric,
    metric = recode(
      .metric,
      roc_auc = "ROC AUC",
      pr_auc = "PR AUC",
      brier_class = "Brier (lower better)"
    )
  )

# Countries in alphabetical order, without Ensemble
countries <- perf_clean %>%
  pull(train) %>%
  union(perf_clean$test) %>%
  setdiff("Ensemble") %>%
  sort()

# Ensemble as the last level so it is plotted at the top
train_levels_plot <- c(countries, "Ensemble")
test_levels_plot <- countries

perf_clean <- perf_clean %>%
  mutate(
    train_f = factor(train, levels = train_levels_plot),
    test_f = factor(test, levels = test_levels_plot)
  )

# Scaled Brier with the Bmax of the test country
scaled_brier_test <- perf_clean %>%
  filter(metric_key == "brier_class") %>%
  left_join(bmax_df, by = c("test" = "country")) %>%
  mutate(
    metric_key  = "brier_scaled",
    `.metric`   = "brier_scaled",
    metric      = "Scaled Brier",
    scaled_est  = 1 - estimate / bmax,
    scaled_low  = 1 - conf.high / bmax,
    scaled_high = 1 - conf.low / bmax,
    estimate    = scaled_est,
    conf.low    = scaled_low,
    conf.high   = scaled_high
  ) %>%
  select(-bmax, -scaled_est, -scaled_low, -scaled_high)

perf_clean <- bind_rows(perf_clean, scaled_brier_test) %>%
  mutate(
    train_f = factor(train, levels = train_levels_plot),
    test_f  = factor(test, levels = test_levels_plot)
  )

perf_clean %>%
  select(train, test, metric_key, metric, estimate, conf.low, conf.high) %>%
  write_xlsx(paste0(combined_path, "performancesTestSet_combined.xlsx"))

# Estimates with CIs by test country, colored by the training country
metrics_to_plot <- c("roc_auc", "pr_auc", "brier_scaled")
cols_kind <- c(
  "Self" = "#1b9e77",
  "Cross-country" = "#7f7f7f",
  "Ensemble" = "#d95f02"
)

cols_models <- c(
  "DK" = "#D81B60",
  "FI" = "#1E88E5",
  "FR" = "#FFC107",
  "NO" = "#004D40",
  "Ensemble" = "#6A1B9A"
)

# Legend labels, including Ensemble
cols_models_full_names <- c(country_full_names, "Ensemble" = "Ensemble")

p_dot <- perf_clean %>%
  filter(metric_key %in% metrics_to_plot) %>%
  mutate(
    kind = case_when(
      train == "Ensemble" ~ "Ensemble",
      self ~ "Self",
      TRUE ~ "Cross-country"
    ),
    metric = recode(
      metric_key,
      roc_auc = "ROC AUC",
      pr_auc = "PR AUC",
      brier_scaled = "Scaled Brier"
    ),
    metric = factor(metric, levels = c("PR AUC", "Scaled Brier", "ROC AUC"))
  ) %>%
  ggplot(aes(x = test_f, y = estimate, color = train_f)) +
  geom_errorbar(aes(ymin = conf.low, ymax = conf.high), position = position_dodge(width = 0.5), width = 0.2, linewidth = 0.5) +
  geom_point(position = position_dodge(width = 0.5), size = 3) +
  coord_flip() +
  facet_grid(test_f ~ metric, scales = "free") +
  scale_color_manual(values = cols_models, labels = cols_models_full_names[names(cols_models)]) +
  scale_x_discrete(labels = country_full_names) +
  scale_y_continuous(
    breaks = scales::pretty_breaks(n = 6)
  ) +
  labs(
    x = "Test data country",
    y = "Estimate (95% CI)",
    color = "Model"
  ) +
  theme_minimal(base_size = 20) +
  theme(
    panel.grid.minor = element_blank(),
    panel.spacing = unit(0.5, "lines"),
    legend.position = "top",
    axis.text.x = element_text(angle = 45, hjust = 1),
    strip.text.y = element_blank(),
    panel.border = element_rect(fill = NA, color = "black")
  )

p_dot
ggsave(
  paste0(combined_path, "cross_country_performances.png"),
  plot = p_dot, width = 12, height = 8, dpi = 300
)

# Calibration of the ensemble model ----
country_colors <- c(
  "DK" = "#D81B60",
  "FI" = "#1E88E5",
  "FR" = "#FFC107",
  "NO" = "#004D40"
)

calib_test_files <- list.files(
  path = base_path, pattern = "calibration_summary_commonfeat_model.csv$",
  recursive = TRUE, full.names = TRUE
)
calib_test_files

calib_test_datasets <- list()
for (file_path in calib_test_files) {
  country <- country_from_path(file_path)
  print(country)
  calib_data <- read_csv(file_path) |>
    mutate(test = country)

  calib_test_datasets[[country]] <- calib_data
}

calib_test_data_combined <- bind_rows(calib_test_datasets)

calibration_test_plot <- calib_test_data_combined %>%
  filter(!is.na(observed_prop)) %>%
  filter(n_obs > 20) |>
  ggplot(aes(
    x = predicted_prob_mean,
    y = observed_prop,
    color = test,
    fill = test
  )) +
  geom_abline(
    intercept = 0, slope = 1, linetype = "dashed", color = "gray50"
  ) +
  geom_ribbon(
    aes(ymin = conf.low, ymax = conf.high),
    alpha = 0.2,
    color = NA
  ) +
  geom_line(linewidth = 0.8) +
  geom_point(size = 2) +
  coord_equal(xlim = c(0, 1), ylim = c(0, 1)) +
  labs(
    x = "Mean Predicted Probability",
    y = "Observed Proportion",
    color = "Country",
    fill = "Country"
  ) +
  theme_minimal(base_size = 20) +
  scale_color_manual(values = country_colors, labels = country_full_names[names(country_colors)]) +
  scale_fill_manual(values = country_colors, labels = country_full_names[names(country_colors)]) +
  theme(
    legend.position = "bottom",
    strip.text = element_text(face = "bold"),
    panel.spacing = unit(1.5, "lines"),
    axis.text.x = element_text(angle = 45, hjust = 1),
    panel.border = element_rect(fill = NA, color = "black")
  )

calibration_test_plot

ggsave(
  paste0(combined_path, "calibration_ensemble_plot.png"),
  plot = calibration_test_plot, width = 16, height = 12, dpi = 300
)

# Cross-country performance (A) and ensemble calibration (B) side by side
cross_country_calibration_plot <- (p_dot | calibration_test_plot) +
  plot_layout(widths = c(1.4, 1)) +
  plot_annotation(tag_levels = "A") &
  theme(plot.tag = element_text(size = 24, face = "bold"))

ggsave(
  paste0(combined_path, "cross_country_calibration_combined.png"),
  plot = cross_country_calibration_plot, width = 22, height = 9, dpi = 300
)

# Calibration slope of the ensemble model ----
# Same regression as for the subgroups, per test country
calibration_slope_ensemble <- calib_test_data_combined %>%
  as_tibble() %>%
  filter(n_obs > min_cell) %>%
  nest(.by = test) %>%
  mutate(results = map(data, ~ {
    if (nrow(.x) < 2) {
      return(tibble(
        n_bins        = nrow(.x),
        intercept     = NA_real_,
        slope         = NA_real_,
        slope_p_value = NA_real_,
        r_squared     = NA_real_
      ))
    }

    fit <- tryCatch(
      lm(observed_prop ~ predicted_prob_mean, weights = n_obs, data = .x),
      error = function(e) NULL
    )

    if (is.null(fit)) {
      return(tibble(
        n_bins        = nrow(.x),
        intercept     = NA_real_,
        slope         = NA_real_,
        slope_p_value = NA_real_,
        r_squared     = NA_real_
      ))
    }

    coefs <- broom::tidy(fit)
    fit_stats <- broom::glance(fit)

    tibble(
      n_bins        = nrow(.x),
      intercept     = coefs$estimate[coefs$term == "(Intercept)"],
      slope         = coefs$estimate[coefs$term == "predicted_prob_mean"],
      slope_p_value = coefs$p.value[coefs$term == "predicted_prob_mean"],
      r_squared     = fit_stats$r.squared
    )
  })) %>%
  select(-data) %>%
  unnest(results)

calibration_slope_ensemble

writexl::write_xlsx(
  calibration_slope_ensemble,
  paste0(combined_path, "calibration_slope_ensemble.xlsx")
)
