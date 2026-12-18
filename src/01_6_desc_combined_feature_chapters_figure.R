## Description: Figure of the number of ICD-10 and ATC codes per chapter used
## by the all-features LightGBM model of each country, from the exported
## feature importance files.
##
## Author: Rachel B. Forster
## ------------------------------------

source("config.R")

library(tidyverse)
library(patchwork)

output_path <- paste0(results_dir, "combined/")
dir.create(output_path, recursive = TRUE, showWarnings = FALSE)

# Chapter titles (as in 00_5) ----

icd_chapter_titles <- data.frame(
  id = c(
    "I", "II", "III", "IV", "V", "VI", "VII", "VIII", "IX", "X", "XI", "XII",
    "XIII", "XIV", "XV", "XVI", "XVII", "XVIII", "XIX", "XX", "XXI", "XXII"
  ),
  title = c(
    "Infectious and parasitic diseases", "Neoplasms",
    "Blood and blood-forming organs",
    "Endocrine, nutritional and metabolic diseases",
    "Mental and behavioural disorders", "Nervous system", "Eye",
    "Ear and mastoid process", "Circulatory system", "Respiratory system",
    "Digestive system", "Skin and subcutaneous tissue",
    "Musculoskeletal system and connective tissue", "Genitourinary system",
    "Pregnancy, childbirth and the puerperium",
    "Originating in the perinatal period", "Congenital malformations",
    "Abnormal clinical and laboratory findings",
    "Injury, poisoning and external causes",
    "External causes of morbidity and mortality",
    "Factors influencing health status and services",
    "Codes for special purposes"
  )
)

atc_chapter_titles <- data.frame(
  id = c("A", "B", "C", "D", "G", "H", "J", "L", "M", "N", "P", "R", "S", "V"),
  title = c(
    "Alimentary tract and metabolism", "Blood and blood-forming organs",
    "Cardiovascular system", "Dermatologicals",
    "Genitourinary system and sex hormones", "Systemic hormonal preparations",
    "Antiinfectives for systemic use", "Antineoplastic and immunomodulating",
    "Musculo-skeletal system", "Nervous system",
    "Antiparasitic products, insecticides and repellents",
    "Respiratory system", "Sensory organs", "Various"
  )
)

icd_chapter_titles$title <- str_wrap(icd_chapter_titles$title, width = 23)
atc_chapter_titles$title <- str_wrap(atc_chapter_titles$title, width = 23)

# Chapter (roman numeral) of a 3-character ICD-10 code
map_icd10_chapter <- function(code) {
  letter <- substr(code, 1, 1)
  num <- suppressWarnings(as.numeric(substr(code, 2, 3)))
  case_when(
    letter %in% c("A", "B") ~ "I",
    letter == "C" | (letter == "D" & num <= 48) ~ "II",
    letter == "D" & num >= 50 ~ "III",
    letter == "E" ~ "IV",
    letter == "F" ~ "V",
    letter == "G" ~ "VI",
    letter == "H" & num <= 59 ~ "VII",
    letter == "H" & num >= 60 ~ "VIII",
    letter == "I" ~ "IX",
    letter == "J" ~ "X",
    letter == "K" ~ "XI",
    letter == "L" ~ "XII",
    letter == "M" ~ "XIII",
    letter == "N" ~ "XIV",
    letter == "O" ~ "XV",
    letter == "P" ~ "XVI",
    letter == "Q" ~ "XVII",
    letter == "R" ~ "XVIII",
    letter %in% c("S", "T") ~ "XIX",
    letter %in% c("V", "W", "X", "Y") ~ "XX",
    letter == "Z" ~ "XXI",
    letter == "U" ~ "XXII",
    TRUE ~ NA_character_
  )
}

# Features by country ----

# Columns are renamed by position, since headers differ between countries
read_Features <- function(path, country) {
  df <- if (grepl(";", readLines(path, n = 1))) read.csv2(path) else read.csv(path)
  names(df)[1:4] <- c("Feature", "Gain", "Cover", "Frequency")
  df %>%
    select(Feature) %>%
    mutate(
      Feature = toupper(trimws(Feature)),
      country = country
    )
}

all_Features <- map_dfr(names(country_names), ~ read_Features(
  paste0(results_dir, .x, "/models/gbt_allFeat_featImportance.csv"),
  country = country_names[[.x]]
))

# Classify features as ICD-10 (3 characters) or ATC (4 characters) codes
all_Features <- all_Features %>%
  mutate(code_type = case_when(
    str_detect(Feature, "^[A-Z][0-9]{2}$") ~ "ICD10",
    str_detect(Feature, "^[A-Z][0-9]{2}[A-Z]$") ~ "ATC",
    TRUE ~ "other" # Age, sex and any unrecognised feature
  ))

# Check the features that are neither ICD-10 nor ATC codes
all_Features %>%
  dplyr::filter(code_type == "other") %>%
  dplyr::count(Feature, sort = TRUE) %>%
  head(20)

# Codes per chapter ----

icd10_counts <- all_Features %>%
  filter(code_type == "ICD10") %>%
  mutate(chapter_id = map_icd10_chapter(Feature)) %>%
  filter(!is.na(chapter_id)) %>%
  count(country, chapter_id, name = "n_codes") %>%
  left_join(icd_chapter_titles, by = c("chapter_id" = "id"))

atc_counts <- all_Features %>%
  filter(code_type == "ATC") %>%
  mutate(chapter_id = substr(Feature, 1, 1)) %>%
  count(country, chapter_id, name = "n_codes") %>%
  left_join(atc_chapter_titles, by = c("chapter_id" = "id"))

# Figure ----

icd10_count_plot <- ggplot(icd10_counts, aes(x = title, y = n_codes, fill = country)) +
  geom_bar(stat = "identity", position = position_dodge(preserve = "single")) +
  coord_flip() +
  labs(
    title = "ICD-10 chapters",
    x = "", y = "Number of codes", fill = "Country"
  ) +
  scale_fill_manual(values = setNames(country_colours, country_names)) +
  theme_minimal(base_size = 16) +
  theme(axis.text.y = element_text(hjust = 1), legend.position = "")

atc_count_plot <- ggplot(atc_counts, aes(x = title, y = n_codes, fill = country)) +
  geom_bar(stat = "identity", position = position_dodge(preserve = "single")) +
  coord_flip() +
  labs(
    title = "ATC chapters",
    x = "", y = "Number of codes", fill = "Country"
  ) +
  scale_fill_manual(values = setNames(country_colours, country_names)) +
  theme_minimal(base_size = 16) +
  theme(axis.text.y = element_text(hjust = 1), legend.position = "bottom")

combined_Feature_plot <- icd10_count_plot + atc_count_plot +
  plot_layout(ncol = 2, guides = "collect") &
  theme(legend.position = "bottom")

combined_Feature_plot

ggsave(paste0(output_path, "AllFeature_descriptive_chapters_combined.png"),
  combined_Feature_plot,
  width = 16, height = 12, dpi = 300
)
