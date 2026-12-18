## Description: Figure of ICD-10 and ATC chapters recorded before incident CVD,
## by country, from the tables exported by 00_5 (node).
##
## Author: Rachel B. Forster
## ------------------------------------

source("config.R")

library(tidyverse)
library(patchwork)

output_path <- paste0(results_dir, "combined/")
dir.create(output_path, recursive = TRUE, showWarnings = FALSE)

# Number of individuals with incident CVD in each ML cohort (target == 1)
country_targets <- c(Norway = 137886, Finland = 158949, Denmark = 178313, France = 296538)

# Chapter counts exported by each country (some files use ";" as separator)
read_chapter_counts <- function(code_type) {
  map_dfr(names(country_names), function(cc) {
    path <- paste0(results_dir, cc, "/descriptives/", code_type, "_aggregated_top50.csv")
    counts <- if (grepl(";", readLines(path, n = 1))) read.csv2(path) else read.csv(path)
    counts %>%
      select(chapter_id, count) %>%
      mutate(country = country_names[[cc]])
  })
}

fill_colours <- setNames(country_colours, country_names)

# Chapter titles ----
icd_chapter_titles <- data.frame(
  id = c(
    "I", "II", "III", "IV", "V", "VI", "VII", "VIII",
    "IX", "X", "XI", "XII", "XIII", "XIV", "XV",
    "XVI", "XVII", "XVIII", "XIX", "XX", "XXI", "XXII"
  ),
  title = c(
    "Infectious and parasitic diseases",
    "Neoplasms",
    "Blood and blood-forming organs",
    "Endocrine, nutritional and metabolic diseases",
    "Mental and behavioural disorders",
    "Nervous system",
    "Eye",
    "Ear and mastoid process",
    "Circulatory system",
    "Respiratory system",
    "Digestive system",
    "Skin and subcutaneous tissue",
    "Musculoskeletal system and connective tissue",
    "Genitourinary system",
    "Pregnancy, childbirth and the puerperium",
    "Originating in the perinatal period",
    "Congenital malformations",
    "Abnormal clinical and laboratory findings",
    "Injury, poisoning and external causes",
    "External causes of morbidity and mortality",
    "Factors influencing health status and services",
    "Codes for special purposes"
  )
)

atc_chapter_titles <- data.frame(
  id = c(
    "A", "B", "C", "D", "G", "H", "J", "L",
    "M", "N", "P", "R", "S", "V"
  ),
  title = c(
    "Alimentary tract and metabolism",
    "Blood and blood-forming organs",
    "Cardiovascular system",
    "Dermatologicals",
    "Genitourinary system and sex hormones",
    "Systemic hormonal preparations",
    "Antiinfectives for systemic use",
    "Antineoplastic and immunomodulating",
    "Musculo-skeletal system",
    "Nervous system",
    "Antiparasitic products, insecticides and repellents",
    "Respiratory system",
    "Sensory organs",
    "Various"
  )
)

icd_chapter_titles$title <- str_wrap(icd_chapter_titles$title, width = 23)
atc_chapter_titles$title <- str_wrap(atc_chapter_titles$title, width = 23)

# ICD-10 chapters ----

all_countries_icd10 <- read_chapter_counts("icd10")
all_countries_icd10 <- all_countries_icd10 %>%
  group_by(country, chapter_id) %>%
  summarise(count = sum(count), .groups = "drop")

# Proportion of individuals with incident CVD in each country
all_countries_icd10 <- all_countries_icd10 %>%
  mutate(country_total = country_targets[country])

all_countries_icd10 <- all_countries_icd10 %>%
  mutate(proportion = count / country_total)

all_countries_icd10 <- all_countries_icd10 %>%
  left_join(icd_chapter_titles, by = c("chapter_id" = "id"))

# Reversed levels so chapters read from top to bottom in the horizontal plots
all_countries_icd10 <- all_countries_icd10 %>%
  mutate(title = factor(title, levels = rev(icd_chapter_titles$title)))

icd10_plot <- ggplot(all_countries_icd10, aes(x = title, y = proportion, fill = country)) +
  geom_bar(stat = "identity", position = position_dodge(preserve = "single")) +
  labs(
    title = "ICD-10 chapter diagnoses",
    x = "",
    y = "Proportion",
    fill = "Country",
  ) +
  scale_y_continuous(labels = scales::percent) +
  scale_fill_manual(values = fill_colours) +
  theme_minimal(base_size = 16) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = ""
  )


icd10_plot
ggsave(paste0(output_path, "top50_icd.png"), icd10_plot,
  width = 14, height = 8, dpi = 300
)

# Horizontal layout, used in the combined figure
icd10_plot_horz <- ggplot(all_countries_icd10, aes(x = title, y = proportion, fill = country)) +
  geom_bar(stat = "identity", position = position_dodge(preserve = "single")) +
  coord_flip() +
  labs(
    title = "ICD-10 chapter diagnoses",
    x = "",
    y = "Proportion",
    fill = "Country",
  ) +
  scale_y_continuous(labels = scales::percent) +
  scale_fill_manual(values = fill_colours) +
  theme_minimal(base_size = 16) +
  theme(
    axis.text.y = element_text(hjust = 1),
    legend.position = "bottom"
  )

icd10_plot_horz
ggsave(paste0(output_path, "top50_icd_horz.png"), icd10_plot_horz,
  width = 10, height = 12, dpi = 300
)

# ATC chapters ----

all_countries_atc <- read_chapter_counts("atc")
all_countries_atc <- all_countries_atc %>%
  group_by(country, chapter_id) %>%
  summarise(count = sum(count), .groups = "drop")

all_countries_atc <- all_countries_atc %>%
  mutate(country_total = country_targets[country])

all_countries_atc <- all_countries_atc %>%
  mutate(proportion = count / country_total)

all_countries_atc <- all_countries_atc %>%
  left_join(atc_chapter_titles, by = c("chapter_id" = "id"))

all_countries_atc <- all_countries_atc %>%
  mutate(title = factor(title, levels = rev(atc_chapter_titles$title)))

atc_plot <- ggplot(all_countries_atc, aes(x = title, y = proportion, fill = country)) +
  geom_bar(stat = "identity", position = position_dodge(preserve = "single")) +
  labs(
    title = "ATC chapter medications",
    x = "",
    y = "Proportion",
    fill = "Country",
  ) +
  scale_y_continuous(labels = scales::percent) +
  scale_fill_manual(values = fill_colours) +
  theme_minimal(base_size = 16) +
  theme(
    axis.text.x = element_text(angle = 40, hjust = 1),
    legend.position = "bottom"
  )

atc_plot

ggsave(paste0(output_path, "top50_atc.png"), atc_plot,
  width = 14, height = 8, dpi = 300
)

# Horizontal layout, used in the combined figure
atc_plot_horz <- ggplot(all_countries_atc, aes(x = title, y = proportion, fill = country)) +
  geom_bar(stat = "identity", position = position_dodge(preserve = "single")) +
  coord_flip() +
  labs(
    title = "ATC chapter medications",
    x = "",
    y = "Proportion",
    fill = "Country",
  ) +
  scale_y_continuous(labels = scales::percent) +
  scale_fill_manual(values = fill_colours) +
  theme_minimal(base_size = 16) +
  theme(
    axis.text.y = element_text(hjust = 1),
    legend.position = "bottom"
  )

atc_plot_horz

ggsave(paste0(output_path, "top50_atc_horz.png"), atc_plot_horz,
  width = 14, height = 8, dpi = 300
)

# Combined figure ----
combined_plot <- icd10_plot_horz + atc_plot_horz +
  plot_layout(ncol = 2, guides = "collect") &
  theme(legend.position = "bottom")

combined_plot

ggsave(paste0(output_path, "top50_icd_atc_combined.png"), combined_plot,
  width = 16, height = 12, dpi = 300
)
