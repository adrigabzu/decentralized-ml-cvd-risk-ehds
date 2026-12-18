## Description: Packages and functions shared by the model scripts: tuning and
## saving models, checks of LightGBM node counts, GLM export and prediction,
## bootstrapped metrics and calibration tables.
##
## Author: Adrian G. Zucco
## ------------------------------------

# Packages ----
required_packages <- c(
  "tidyverse",
  "tidymodels",
  "tidypredict",
  "yaml",
  "lightgbm",
  "glmnet",
  "skimr",
  "bonsai",
  "probably",
  "finetune",
  "arrow",
  "data.table",
  "tidytable",
  "stringi",
  "future",
  "lubridate",
  "labeling",
  "vip",
  "shapviz",
  "progress"
)

# Install missing packages, then load all of them
installed_packages <- installed.packages()[, "Package"]
missing_packages <- setdiff(required_packages, installed_packages)

if (length(missing_packages) > 0) {
  message("Installing missing packages: ", paste(missing_packages, collapse = ", "))
  install.packages(missing_packages)
} else {
  message("All required packages are already installed.")
}

invisible(lapply(required_packages, function(pkg) {
  suppressPackageStartupMessages(library(pkg, character.only = TRUE))
}))

message("All packages loaded successfully.")

# Functions ----

# Tune (unless tuned = TRUE), fit on all training data and save the model.
# With min_leaf_count (gbt only), warn if the saved LightGBM .txt has leaves or
# internal nodes with fewer individuals (see check_lgb_min_counts).
tune_and_save_model <- function(model_spec, model_type, model_name, recipe, data, output_path, tuned = FALSE,
                                min_leaf_count = NULL) {
  # LightGBM (via bonsai) and glm() model the second factor level, so "1" goes
  # second for the exported engines to give P(target == 1). Tidymodels still
  # returns .pred_1, and the Brier score used for tuning ignores level order.
  data <- data %>% mutate(target = factor(target, levels = c(0, 1)))
  # recipes checks factor levels against the data it was built on, so the
  # recipe is rebuilt here. This drops any steps in the recipe passed in.
  recipe <- recipe(target ~ ., data = data)

  wkflow <- workflow() %>%
    add_model(model_spec) %>%
    add_recipe(recipe)

  if (!tuned) {
    cv <- vfold_cv(data, v = 3, strata = target)

    if (model_type == "gbt") {
      hyper_grid <- expand.grid(
        stop_iter = c(100, 500, 1000),
        trees = c(100, 500, 1000),
        tree_depth = seq(4, 8),
        learn_rate = c(0.05, 0.1, 0.25)
      )
    } else if (model_type == "elastic") {
      hyper_grid <- expand.grid(
        penalty = 10^seq(-4, -1, length.out = 5),
        mixture = c(0.1, 0.5, 0.9)
      )
    } else {
      hyper_grid <- data.frame()
    }

    if (nrow(hyper_grid) > 0) {
      tune_results <- tune_race_anova(
        wkflow,
        cv,
        grid = hyper_grid,
        metrics = metric2optimize,
        control = control_race(
          verbose = TRUE,
          verbose_elim = TRUE,
          save_pred = TRUE,
          burn_in = 2,
          parallel_over = "everything",
          allow_par = TRUE
        )
      )

      best_model <- tune_results %>%
        select_best(metric = "brier_class")

      best_model |>
        write_csv(paste0(output_path, model_type, "_", model_name, "_BestHyperparameters.csv"))

      final_wkflow <- wkflow %>%
        finalize_workflow(best_model)
    } else {
      cat("No need for tunning... training on the whole training set instead")
      tune_results <- NA
      final_wkflow <- wkflow
    }
  } else {
    # Pre-tuned model: use the workflow as given
    tune_results <- NA
    final_wkflow <- wkflow
  }

  # Fit on all training data
  all_fit <- final_wkflow %>%
    fit(data = data)

  saveRDS(all_fit, paste0(output_path, model_type, "_", model_name, "_trainedModel.rds"))

  # Engine-specific model files
  if (model_type == "gbt") {
    txt_path <- paste0(output_path, model_type, "_", model_name, "_trainedModel.txt")
    all_fit %>%
      extract_fit_engine() %>%
      lgb.save(txt_path)
    if (!is.null(min_leaf_count)) check_lgb_min_counts(txt_path, min_leaf_count)

    all_fit %>%
      extract_fit_engine() %>%
      lgb.importance(percentage = TRUE) %>%
      write_csv(paste0(output_path, model_type, "_", model_name, "_featImportance.csv"))
  } else if (model_type == "glm") {
    parsed <- all_fit %>%
      extract_fit_engine() %>%
      tidypredict::parse_model()

    write_yaml(parsed, paste0(output_path, model_type, "_", model_name, "_trainedModel.txt"))

    # Also save as CSV to share without the .rds. Binary variables use 0/1
    # (sex: 0 = male, 1 = female), and trailing digits of factor levels are
    # stripped (sex1 -> sex) so column names match the data.
    glm_engine <- all_fit %>% extract_fit_engine()
    glm_coefs <- coef(glm_engine)
    glm_family <- family(glm_engine)
    coef_df <- tibble(
      model_name = paste0(model_type, "_", model_name),
      family = glm_family$family,
      link = glm_family$link,
      intercept = unname(glm_coefs["(Intercept)"])
    )
    feature_coefs <- glm_coefs[names(glm_coefs) != "(Intercept)"]
    names(feature_coefs) <- str_remove(names(feature_coefs), "\\d+$")
    for (fn in names(feature_coefs)) {
      coef_df[[fn]] <- unname(feature_coefs[fn])
    }
    write_csv(coef_df, paste0(output_path, model_type, "_", model_name, "_trainedModel.csv"))
  } else if (model_type == "elastic") {
    all_fit |>
      extract_fit_engine() |>
      tidy() |>
      write_csv(paste0(output_path, model_type, "_", model_name, "_trainedModel.txt"))
  }

  return(list(tune_results = tune_results, all_fit = all_fit))
}

# Read all values of a "<key>=1 2 3" line type from a LightGBM .txt model
read_lgb_values <- function(lines, key) {
  values <- sub(paste0(key, "="), "", lines[startsWith(lines, paste0(key, "="))], fixed = TRUE)
  as.numeric(unlist(strsplit(values, " ", fixed = TRUE)))
}

# Warn if a saved LightGBM model (.txt) has leaves or internal nodes with fewer
# than min_count individuals. Returns TRUE if all counts are >= min_count.
check_lgb_min_counts <- function(model_txt_path, min_count = 20) {
  lines <- readLines(model_txt_path)
  counts <- c(read_lgb_values(lines, "leaf_count"), read_lgb_values(lines, "internal_count"))
  n_small <- sum(counts < min_count)
  if (n_small > 0) {
    warning(n_small, " tree nodes in ", basename(model_txt_path), " have fewer than ",
      min_count, " individuals (smallest = ", min(counts), ")",
      call. = FALSE
    )
  }
  n_small == 0
}

# Hide the size of every node in a LightGBM model (.txt) before sharing it.
# Removes leaf_count and internal_count (number of individuals per node) and
# leaf_weight and internal_weight (hessian sums, which approximate counts).
# Internal counts must go too: a leaf's count = parent count - sibling count.
# tree_sizes (each tree's length in bytes) is removed because it is wrong
# after editing; LightGBM loads the model without it.
# Predictions are unchanged; SHAP (predict(type = "contrib")) no longer works.
redact_lgb_node_sizes <- function(model_txt_path, output_path = model_txt_path) {
  lines <- readLines(model_txt_path)
  drop <- "^(leaf_count|internal_count|leaf_weight|internal_weight|tree_sizes)="
  writeLines(lines[!grepl(drop, lines)], output_path)
}

# Export a GLM model from an .rds tidymodels workflow to a one-row CSV
export_glm_rds_to_csv <- function(rds_path, output_csv_path, model_name = NULL) {
  wf <- readRDS(rds_path)
  glm_engine <- wf %>% extract_fit_engine()
  glm_coefs <- coef(glm_engine)
  glm_family <- family(glm_engine)

  if (is.null(model_name)) {
    model_name <- basename(rds_path) %>%
      str_remove("_trainedModel\\.rds$")
  }

  coef_df <- tibble(
    model_name = model_name,
    family = glm_family$family,
    link = glm_family$link,
    intercept = unname(glm_coefs["(Intercept)"])
  )
  feature_coefs <- glm_coefs[names(glm_coefs) != "(Intercept)"]
  # Strip factor level digits (sex1 -> sex) to match the data columns
  names(feature_coefs) <- str_remove(names(feature_coefs), "\\d+$")
  for (fn in names(feature_coefs)) {
    coef_df[[fn]] <- unname(feature_coefs[fn])
  }
  write_csv(coef_df, output_csv_path)
  cat("Exported GLM model to:", output_csv_path, "\n")
  return(coef_df)
}

# Predict from a logistic regression saved as CSV (one row per model).
# new_data needs columns named as in the CSV, with binary variables coded 0/1
# (sex: 0 = male, 1 = female). model_name selects a row if there are several.
predict_from_glm_csv <- function(csv_path, new_data, model_name = NULL) {
  model_df <- read_csv(csv_path, show_col_types = FALSE)

  if (!is.null(model_name)) {
    model_df <- model_df %>% filter(.data$model_name == !!model_name)
  }
  if (nrow(model_df) != 1) {
    stop("Expected exactly one model row, got ", nrow(model_df), call. = FALSE)
  }

  intercept_val <- model_df$intercept
  # Features are all columns except model_name, family, link and intercept
  feat_cols <- setdiff(names(model_df), c("model_name", "family", "link", "intercept"))
  feat_cols <- feat_cols[!is.na(model_df[1, feat_cols])]

  # Linear predictor: intercept + sum(coef_i * x_i)
  linear_pred <- rep(intercept_val, nrow(new_data))
  for (fc in feat_cols) {
    if (fc %in% names(new_data)) {
      linear_pred <- linear_pred + model_df[[fc]] * new_data[[fc]]
    } else {
      warning("Feature '", fc, "' not found in new_data, skipping.", call. = FALSE)
    }
  }

  # Inverse logit
  prob <- 1 / (1 + exp(-linear_pred))
  tibble(.pred_1 = prob)
}

# Bootstrap mean and 95% percentile interval of performance_metrics()
bootstrap_metrics <- function(df,
                              truth_col = "target",
                              estimate_col = ".pred_class",
                              prob_col = ".pred_1",
                              n_boot = 1000) {
  if (nrow(df) == 0) {
    warning("Input data frame is empty, returning an empty tibble.")
    return(tibble())
  }

  # Scaled Brier score, with the prevalence as the baseline prediction
  brier_scaled <- function(target, predictions) {
    bs_model <- mean((predictions - target)^2)

    prevalence <- mean(target)

    bs_baseline <- mean((prevalence - target)^2)

    return(1 - bs_model / bs_baseline)
  }

  pb <- progress::progress_bar$new(
    format = "Bootstrapping [:bar] :percent | ETA: :eta | Elapsed: :elapsed",
    total = n_boot,
    width = 80,
    clear = FALSE
  )

  boot_res <- bootstraps(df, times = n_boot, apparent = FALSE) %>%
    mutate(
      metrics = map(
        splits,
        ~ {
          pb$tick()

          performance_metrics(
            analysis(.x),
            truth = !!sym(truth_col),
            estimate = !!sym(estimate_col),
            !!sym(prob_col),
            event_level = "first"
          )
        }
      )
    ) %>%
    unnest(metrics) %>%
    group_by(.metric) %>%
    summarize(
      estimate = mean(.estimate, na.rm = TRUE),
      conf.low = quantile(.estimate, 0.025, na.rm = TRUE),
      conf.high = quantile(.estimate, 0.975, na.rm = TRUE),
      .groups = "drop"
    )

  return(boot_res)
}

# Observed event rate (exact binomial CI) per bin of predicted probability
calculate_calibration_data <- function(data,
                                       truth_col,
                                       estimate_col,
                                       num_bins = 10,
                                       event_level = 1,
                                       bin_style = "equal_width") {
  # Accept quoted or unquoted column names
  truth_col <- rlang::ensym(truth_col)
  estimate_col <- rlang::ensym(estimate_col)

  required_cols <- c(
    rlang::as_string(truth_col),
    rlang::as_string(estimate_col)
  )

  if (!all(required_cols %in% names(data))) {
    stop("One or both of the specified columns are not in the data frame.",
      call. = FALSE
    )
  }
  if (!is.numeric(data[[required_cols[2]]])) {
    stop("The estimate column must be numeric.", call. = FALSE)
  }
  if (any(data[[required_cols[2]]] < 0 | data[[required_cols[2]]] > 1,
    na.rm = TRUE
  )) {
    warning("Some estimates are outside the [0, 1] interval.", call. = FALSE)
  }
  if (!is.numeric(num_bins) || num_bins <= 0 || num_bins %% 1 != 0) {
    stop("`num_bins` must be a positive integer.", call. = FALSE)
  }
  if (!bin_style %in% c("equal_width", "quantile")) {
    stop("`bin_style` must be 'equal_width' or 'quantile'.", call. = FALSE)
  }

  binned_data <- data %>%
    dplyr::mutate(
      prob_bin = if (bin_style == "equal_width") {
        cut(
          {{ estimate_col }},
          breaks = seq(0, 1, length.out = num_bins + 1),
          include.lowest = TRUE,
          dig.lab = 3
        )
      } else {
        cut(
          {{ estimate_col }},
          breaks = stats::quantile(
            {{ estimate_col }},
            probs = seq(0, 1, length.out = num_bins + 1),
            na.rm = TRUE
          ),
          include.lowest = TRUE,
          dig.lab = 3
        )
      }
    )

  cal_data <- binned_data %>%
    dplyr::group_by(.data$prob_bin) %>%
    dplyr::summarize(
      n_obs = dplyr::n(),
      predicted_prob_mean = mean({{ estimate_col }}, na.rm = TRUE),
      n_events = sum(as.character({{ truth_col }}) == as.character(event_level),
        na.rm = TRUE
      ),
      .groups = "drop"
    ) %>%
    dplyr::filter(.data$n_obs > 0) %>%
    dplyr::rowwise() %>%
    dplyr::mutate(
      ci_info = list(
        broom::tidy(stats::binom.test(x = .data$n_events, n = .data$n_obs))
      )
    ) %>%
    tidyr::unnest(.data$ci_info) %>%
    dplyr::select(
      bin_label = .data$prob_bin,
      predicted_prob_mean,
      observed_prop = .data$estimate,
      conf.low,
      conf.high,
      .data$n_obs
    ) %>%
    dplyr::ungroup()

  return(cal_data)
}
