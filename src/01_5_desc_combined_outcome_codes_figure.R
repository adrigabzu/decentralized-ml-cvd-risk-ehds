## Description: Figure of the ICD-10 codes recorded for the CVD outcome by
## country, from the tables exported by 01_2.
##
## Author: Rachel B. Forster
## ------------------------------------

source("config.R")

library(tidyverse)

output_path <- paste0(results_dir, "combined/")
dir.create(output_path, recursive = TRUE, showWarnings = FALSE)

# Code summaries exported by each country
data <- map_dfr(names(country_names), function(cc) {
  read_csv(paste0(results_dir, cc, "/descriptives/ICD10_code_summary_composite_", cc, ".csv")) %>%
    mutate(country = country_names[[cc]])
}) %>%
  select(code, num_cases, country) %>%
  # Drop suppressed counts and recode 3-character codes as unspecified (.9)
  filter(!is.na(num_cases)) %>%
  mutate(code = recode(code,
    "I25" = "I259",
    "I20" = "I209",
    "I21" = "I219",
    "I23" = "I239",
    "I63" = "I639",
    "I64" = "I649"
  )) %>%
  group_by(country, code) %>%
  summarise(num_cases = sum(num_cases, na.rm = TRUE)) %>%
  ungroup()

# ICD-10 codes of each disease group
i25 <- "I25"
i20 <- "I20"
mi_code <- c("I21", "I22")
stroke_code <- c("I63", "I64")
complication_mi <- "I23"
other_cihd <- "I24"

data_4digit <- data %>%
  mutate(disease_group = case_when(
    substr(code, 1, 3) %in% i20 ~ "Angina",
    substr(code, 1, 3) %in% i25 ~ "Chronic ischemic heart disease",
    substr(code, 1, 3) %in% mi_code ~ "Myocardial infarction",
    substr(code, 1, 3) %in% stroke_code ~ "Ischemic stroke",
    substr(code, 1, 3) %in% other_cihd ~ "Other acute ischemic heart disease",
    substr(code, 1, 3) %in% complication_mi ~ "Complications following acute myocardial infarction",
  )) %>%
  filter(!is.na(disease_group)) %>%
  group_by(country, disease_group, code) %>%
  summarise(num_cases_4digit = sum(num_cases), .groups = "drop") %>%
  group_by(country, disease_group) %>%
  mutate(proportion = num_cases_4digit / sum(num_cases_4digit)) %>%
  ungroup()

data_3digit <- data %>%
  mutate(code = substr(code, 1, 3)) %>%
  group_by(country, code) %>%
  summarise(num_cases_3digit = sum(num_cases), .groups = "drop") %>%
  group_by(country) %>% # Proportion of all codes in the country
  mutate(proportion = num_cases_3digit / sum(num_cases_3digit)) %>%
  ungroup() %>%
  mutate(disease_group = case_when(
    substr(code, 1, 3) %in% i20 ~ "Angina",
    substr(code, 1, 3) %in% i25 ~ "Chronic ischemic heart disease",
    substr(code, 1, 3) %in% mi_code ~ "Myocardial infarction",
    substr(code, 1, 3) %in% stroke_code ~ "Ischemic stroke",
    substr(code, 1, 3) %in% other_cihd ~ "Other acute ischemic heart disease",
    substr(code, 1, 3) %in% complication_mi ~ "Complications following acute myocardial infarction",
  )) %>%
  filter(!is.na(disease_group))

combined_data <- rbind(data_3digit[, c(1, 2, 4, 5)], data_4digit[, c(1, 3, 5, 2)])
# Drop codes with a proportion below 3% in all countries
codes_to_remove <- combined_data %>%
  group_by(code) %>%
  summarise(all_low = all(proportion < 0.03), .groups = "drop") %>%
  filter(all_low) %>%
  pull(code)

filtered_data <- combined_data %>%
  filter(!code %in% codes_to_remove) %>%
  filter(!substr(code, 1, 3) %in% c("I22", "I23", "I24"))

removed_codes_description <- combined_data %>%
  filter(code %in% codes_to_remove) %>%
  distinct(code, disease_group) %>%
  mutate(description = paste(
    "Code", code, "in the group", disease_group,
    "was removed because it showed a proportion below 0.03 in all countries."
  ))

print(removed_codes_description)

# Order of the disease groups in the figure
facet_order <- c("Angina", "Myocardial infarction", "Chronic ischemic heart disease", "Ischemic stroke")
filtered_data <- filtered_data %>%
  mutate(disease_group = factor(disease_group, levels = facet_order)) %>%
  arrange(disease_group, code, country)

# Bars of the 3-character codes get a black outline
first_codes <- c("I20", "I21", "I25", "I63", "I64")

filtered_data <- filtered_data %>%
  mutate(is_first_code = code %in% first_codes)

# Axis order by disease group and code, reversed for coord_flip()
code_order <- unique(filtered_data$code)

filtered_data <- filtered_data %>%
  mutate(code = factor(code, levels = rev(code_order)))

# Axis span of each disease group, for the shaded bands and group labels
group_bounds <- filtered_data %>%
  distinct(disease_group, code) %>%
  mutate(pos = as.numeric(code)) %>%
  group_by(disease_group) %>%
  summarise(xmin = min(pos) - 0.5, xmax = max(pos) + 0.5, xmid = mean(pos), .groups = "drop") %>%
  mutate(
    shade = rep(c("grey93", "white"), length.out = n()),
    label_wrapped = str_wrap(disease_group, width = 18)
  )

# One panel, with disease groups shown as shaded bands
combined_plot <- ggplot(filtered_data, aes(x = code, y = proportion, fill = country)) +
  # Drawn first so the bands sit under the bars
  geom_rect(
    data = group_bounds, inherit.aes = FALSE,
    aes(xmin = xmin, xmax = xmax, ymin = -Inf, ymax = Inf, fill = NULL),
    fill = group_bounds$shade
  ) +
  geom_bar(stat = "identity", position = position_dodge(), aes(color = is_first_code)) +
  geom_text(
    data = group_bounds, inherit.aes = FALSE,
    aes(x = xmid, y = 0.80, label = label_wrapped),
    hjust = 0, fontface = "bold", size = 4.5, lineheight = 0.9
  ) +
  coord_flip() +
  guides(color = "none", fill = guide_legend(title = "Country")) +
  scale_color_manual(values = c(`TRUE` = "black", `FALSE` = NA)) +
  scale_y_continuous(labels = scales::percent_format(), limits = c(0, 1), breaks = seq(0, 0.75, 0.25)) +
  scale_fill_manual(values = setNames(country_colours, country_names)) +
  labs(
    y = "Proportion",
    x = "ICD-10 code",
    fill = "Country",
    title = "Proportion of ICD-10 codes (3- and 4-digit) by disease group and country"
  ) +
  theme_minimal(base_size = 16) +
  theme(
    plot.title = element_text(hjust = 0.5, size = 18),
    axis.text.y = element_text(hjust = 1),
    legend.position = "bottom",
    panel.grid.major.y = element_blank()
  )

combined_plot
ggsave(paste0(output_path, "combined_ICD10.png"), plot = combined_plot, width = 11, height = 15, dpi = 600)
