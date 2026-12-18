## Description: Counts of individuals with incident CVD by ICD-10 and ATC
## chapter, using the 50 most common codes recorded during the observation
## period. Produces the tables for the combined figure (00_5 combined).
##
## Author: Rachel B. Forster
## ------------------------------------

source("config.R")

library(tidyverse)
library(data.table)
library(arrow)

# Parameters ----

# Codes are truncated to this length (a higher level of the hierarchy)
diagnoses_length <- 3
meds_length <- 4

output_path <- paste0(output_dir, "descriptives/")
dir.create(output_path, recursive = TRUE, showWarnings = FALSE)

# Load data ----

long_data <- read_csv(longdata_file) %>% setDT()

# Individuals with incident CVD in the ML cohort (from 00_2)
cvd_cases <- read_parquet(paste0(processed_dir, "data4ml.parquet"), col_select = c("Pid", "target")) %>%
  filter(target == 1) %>%
  pull(Pid)

# Code filtering ----

long_data <- long_data[Pid %in% cvd_cases]

# Codes recorded during the observation period
long_data_filtered <- long_data[medical_code_start > observation_start & medical_code_start < outcome_start]

long_data_trimmed <- long_data_filtered %>%
  mutate(medical_code = case_when(
    code_type == "ICD10" ~ substr(medical_code, 1, diagnoses_length),
    code_type == "ATC" ~ substr(medical_code, 1, meds_length)
  )) |>
  # Drop ICD-10 Z codes, as in 00_2
  filter(!(code_type == "ICD10" & grepl("^Z", medical_code))) |>
  distinct()

remove(long_data, long_data_filtered)
gc()

# Unique medical codes per individual
data4descfig <- long_data_trimmed %>%
  select(Pid, medical_code, code_type) %>%
  filter(!is.na(medical_code)) %>%
  distinct(Pid, code_type, medical_code)

num_unique_Pids <- length(unique(data4descfig$Pid))
cat("Number of unique Pids:", num_unique_Pids)

# Chapters ----

# ICD-10 chapter by first letter
icd10_chapter_map <- c(
  "A" = "I",
  "B" = "I",
  "C" = "II",
  "D1" = "II",
  "D2" = "II",
  "D3" = "II",
  "D4" = "II",
  "D5" = "III",
  "D6" = "III",
  "D7" = "III",
  "D8" = "III",
  "E" = "IV",
  "F" = "V",
  "G" = "VI",
  "H1" = "VII",
  "H2" = "VII",
  "H3" = "VII",
  "H4" = "VII",
  "H5" = "VII",
  "H6" = "VIII",
  "H7" = "VIII",
  "H8" = "VIII",
  "H9" = "VIII",
  "I" = "IX",
  "J" = "X",
  "K" = "XI",
  "L" = "XII",
  "M" = "XIII",
  "N" = "XIV",
  "O" = "XV",
  "P" = "XVI",
  "Q" = "XVII",
  "R" = "XVIII",
  "S" = "XIX",
  "T" = "XIX",
  "U" = "XXII",
  "V" = "XX",
  "W" = "XX",
  "X" = "XX",
  "Y" = "XX",
  "Z" = "XXI"
)

data4descfig <- data4descfig %>%
  mutate(
    chapter_id = case_when(
      # D and H codes span two chapters each
      code_type == "ICD10" & str_detect(medical_code, "^D[5-8][0-9]$") ~ "III",
      code_type == "ICD10" & str_detect(medical_code, "^D[0-4][0-9]$") ~ "II",
      code_type == "ICD10" & str_detect(medical_code, "^H[6-9][0-9]$") ~ "VIII",
      code_type == "ICD10" & str_detect(medical_code, "^H[0-5][0-9]$") ~ "VII",
      code_type == "ICD10" ~ icd10_chapter_map[substr(medical_code, 1, 1)],
      # The ATC anatomical main group is the first letter
      code_type == "ATC" ~ substr(medical_code, 1, 1),
      TRUE ~ NA_character_
    )
  )

# Top 50 codes ----

# 50 most common codes of each type
top_50 <- data4descfig %>%
  group_by(code_type, medical_code) %>%
  summarise(count = n(), .groups = "drop") %>%
  arrange(code_type, desc(count)) %>%
  group_by(code_type) %>%
  slice_head(n = 50) %>%
  ungroup()

# Individuals per chapter, each counted once. Chapters with fewer than 20
# individuals are not exported, for privacy.
icd10_aggregated_top50 <- data4descfig %>%
  filter(medical_code %in% top_50$medical_code) %>%
  filter(code_type == "ICD10") %>%
  group_by(chapter_id) %>%
  summarise(count = n_distinct(Pid)) %>%
  filter(count >= 20) %>%
  arrange(chapter_id) %>%
  ungroup()

atc_aggregated_top50 <- data4descfig %>%
  filter(medical_code %in% top_50$medical_code) %>%
  filter(code_type == "ATC") %>%
  group_by(chapter_id) %>%
  summarise(count = n_distinct(Pid)) %>%
  filter(count >= 20) %>%
  arrange(chapter_id) %>%
  ungroup()

write_csv(icd10_aggregated_top50, paste0(output_path, "icd10_aggregated_top50.csv"))
write_csv(atc_aggregated_top50, paste0(output_path, "atc_aggregated_top50.csv"))
