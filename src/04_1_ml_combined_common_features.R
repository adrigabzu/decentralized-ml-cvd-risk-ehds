## Description: Select the features shared by all countries from the feature
## importance of the all-features LightGBM models (03_2): the top 20% by gain
## in each country, intersected across countries. Also draws the rank figure.
##
## Author: Adrian G. Zucco
## ------------------------------------

source("config.R")

library(tidyverse)

output_path <- paste0(results_dir, "combined/")
dir.create(output_path, recursive = TRUE, showWarnings = FALSE)

anno <- read_csv("../data/feature_labels.csv") %>% select(Feature = term, Description = short_desc, type)

# Common features ----

# Feature importance exported by each country
data_list <- map(names(country_names), function(cc) {
  read_csv(paste0(results_dir, cc, "/models/gbt_allFeat_featImportance.csv")) %>%
    mutate(country = cc)
}) %>%
  set_names(names(country_names))

bind_rows(data_list) |>
  count(country, name = "n_features") |>
  print()

combined_data <- bind_rows(data_list) %>%
  left_join(anno, by = "Feature") %>%
  mutate(FeatureDesc = ifelse(!is.na(Description),
    paste0(str_to_sentence(Description), " [", Feature, "]"),
    Feature
  )) %>%
  group_by(country) %>%
  mutate(
    combined_score_country = Gain + Cover,
    rank_in_country = rank(-combined_score_country, ties.method = "min")
  ) %>%
  ungroup()

# Top features by gain in each country
gain_percentile <- 0.2
country_top_features <- map(data_list, function(df) {
  df %>%
    filter(Gain >= quantile(Gain, 1 - gain_percentile)) %>%
    pull(Feature)
})
iwalk(country_top_features, ~ cat("Country", .y, "has", length(.x), "features in the top", gain_percentile * 100, "% by gain\n"))

# Features in the top set of every country
common_features <- Reduce(intersect, country_top_features)
cat(paste0("Number of common features across all countries: ", length(common_features), "\n"))
print(common_features)

# Order the common features by mean Gain + Cover across countries
top_features <- combined_data %>%
  filter(Feature %in% common_features) %>%
  group_by(Feature) %>%
  summarize(
    avg_gain = mean(Gain),
    avg_cover = mean(Cover)
  ) %>%
  mutate(combined_score = avg_gain + avg_cover) %>%
  arrange(desc(combined_score))

top_features_data <- inner_join(top_features, combined_data, by = "Feature")

# Rank figure ----
rankplot <- top_features_data %>%
  mutate(
    country_label = factor(country, levels = names(country_names), labels = country_names),
    rank_value = rank_in_country
  ) %>%
  ggplot(aes(x = rank_value, y = reorder(FeatureDesc, desc(combined_score)), colour = country_label)) +
  geom_point(size = 4, alpha = 0.7, position = position_dodge(width = 0.8)) +
  scale_colour_manual(values = setNames(country_colours, country_names)) +
  # Reversed x-axis with ordinal rank labels, so rank 1 is on the right
  scale_x_continuous(
    trans = "reverse",
    breaks = function(limits) sort(unique(c(1, pretty(limits)[pretty(limits) >= 1 & pretty(limits) <= max(limits)]))),
    labels = scales::label_ordinal()
  ) +
  labs(
    x = "Country specific rank",
    y = "",
    colour = "Country"
  ) +
  theme_minimal(base_size = 20) +
  facet_grid(reorder(FeatureDesc, desc(combined_score)) ~ ., scales = "free_y", space = "free_y") +
  theme(
    strip.text.y = element_blank(),
    panel.grid = element_blank(),
    panel.spacing.y = unit(0.1, "cm"),
    panel.border = element_rect(color = "gray80", fill = NA, linewidth = 0.5),
    legend.position = "bottom",
    legend.title = element_text(face = "bold")
  ) +
  guides(colour = guide_legend(title = "Country"))
rankplot
ggsave(paste0(output_path, "top_feature_importances_rank.png"), rankplot, width = 15, height = 12)

# Common features and their importance in each country, used by 04_2
write_csv(top_features_data, paste0(output_path, "common_features.csv"))
