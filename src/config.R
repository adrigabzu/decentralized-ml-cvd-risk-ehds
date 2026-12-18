## Description: Sets up R for this project. Every script sources this file,
## which installs any missing package and defines the settings shared by all
## scripts. Edit it once per environment, then run each script with src/ as
## the working directory.
##
## Author: Adrian G. Zucco
## ------------------------------------

# Packages used by the scripts. Missing ones are installed from the default
# repository; in an environment without internet access, install them first.
packages <- c(
  # Data handling
  "tidyverse", "arrow", "data.table", "tidytable", "lubridate", "stringi",
  "readxl", "writexl", "skimr",
  # Descriptives, incidence and Cox models
  "survival", "survminer", "tableone", "meta", "broom", "pmsampsize",
  # Machine learning
  "tidymodels", "bonsai", "lightgbm", "finetune", "future", "probably",
  "glmnet", "tidypredict", "yaml", "vip", "shapviz", "progress",
  # Figures
  "patchwork", "labeling"
)
missing_packages <- setdiff(packages, rownames(installed.packages()))
if (length(missing_packages) > 0) install.packages(missing_packages)

# Country running the node scripts: DK, FI, FR or NO
country <- "DK"

# Input data in the common data model (synthetic data by default)
data_dir <- "../data/synthetic/"
predictors_file <- paste0(data_dir, "adapted_synthetic_predictors.csv")
endpoints_file <- paste0(data_dir, "adapted_synthetic_endpoints.csv")
longdata_file <- paste0(data_dir, "adapted_synthetic_longdata.csv")

# Individual-level data prepared by the node scripts. Never leaves the node.
processed_dir <- "../data/processed/"
# Aggregated outputs of the node scripts, to be checked before export
output_dir <- "../outputs/"
# Exported results, one folder per country plus combined/
results_dir <- "../results/"
models_dir <- "../final_models/"

# Study periods
observation_start <- as.Date("2010-01-01")
outcome_start <- as.Date("2014-01-01")
outcome_end <- as.Date("2018-12-31")

seed <- 2024
n_cores <- 6

# Counts of min_cell individuals or fewer are not exported
min_cell <- 5
# Minimum number of individuals in any node of a LightGBM tree
min_leaf_size <- 20

country_names <- c(DK = "Denmark", FI = "Finland", FR = "France", NO = "Norway")
country_colours <- c(DK = "#D81B60", FI = "#1E88E5", FR = "#FFC107", NO = "#004D40")
