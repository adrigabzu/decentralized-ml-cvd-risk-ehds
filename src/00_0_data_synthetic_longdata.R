## Description: Generate the synthetic longitudinal data (diagnoses and
## medications) used to test the pipeline. Codes are sampled from
## data/synthetic/medical_codes.tsv.
##
## Author: Adrian G. Zucco
## ------------------------------------

library(tidyverse)
library(skimr)

# ATC and ICD-10 codes to sample from
synthetic_dir <- "../data/synthetic/"
codes_to_sample <- read_tsv(paste0(synthetic_dir, "medical_codes.tsv"))

# Parameters ----
set.seed(123)
num_patients <- 1000
min_obs <- 1
max_obs <- 25

# Generate records ----
df <- tibble(
  Pid = character(),
  medical_code = character(),
  code_type = character(),
  medical_code_start = character(),
  medical_code_end = character()
)

patients <- paste0("P", seq_len(num_patients))

for (patient in patients) {
  num_observations <- sample(min_obs:max_obs, 1)

  for (i in seq_len(num_observations)) {
    sample_code <- codes_to_sample %>% sample_n(1)

    start_date <- as.POSIXct(sample(seq(
      from = as.POSIXct("2010-01-01"),
      to = as.POSIXct("2018-12-31"),
      by = "days"
    ), 1))

    # Each record lasts 3 to 48 hours
    end_date <- start_date + sample(3:48, 1) * 60 * 60

    df <- df %>%
      add_row(
        Pid = patient,
        medical_code = sample_code$medical_code,
        code_type = sample_code$code_type,
        medical_code_start = format(start_date, "%Y-%m-%d %H:%M"),
        medical_code_end = format(end_date, "%Y-%m-%d %H:%M")
      )
  }
}

# Check data ----
df %>% skim()

df %>%
  count(Pid) %>%
  ggplot(aes(x = n)) +
  geom_histogram(binwidth = 1, fill = "skyblue", color = "black") +
  labs(
    title = "Number of Observations per Patient",
    x = "Number of Observations",
    y = "Count"
  ) +
  theme_minimal()

# Save ----
write_csv(df, paste0(synthetic_dir, "adapted_synthetic_longdata.csv"))
