## Description: Forest plot of the hazard ratios of the predefined risk factors
## in each country, random-effects meta-analysis, and prevalence table, from
## the forest tables exported by 02_2.
##
## Author: Anna-Leena Vuorinen
## ------------------------------------

source("config.R")

library(tidyverse)
library(meta)

output_path <- paste0(results_dir, "combined/")
dir.create(output_path, recursive = TRUE, showWarnings = FALSE)

# Data ----

# Risk factor labels, in plot order
variable_labels <- c(
  sex1 = "Sex",
  age_years = "Age",
  lipid_lowering_drug1 = "Lipid-lowering drug",
  diabetes_drug1 = "Glucose-lowering drug",
  bp_lowering_drug1 = "Blood pressure-lowering drug",
  anti_thromb_drug1 = "Antithrombotic drug",
  smoking_status1 = "Smoking cessation drug or COPD"
)

# Forest tables exported by each country, in the order used in the plot
combined_forest_table <- map_dfr(c("FI", "DK", "NO", "FR"), function(cc) {
  read_csv(paste0(results_dir, cc, "/cox/forest_table_", cc, ".csv")) %>%
    mutate(country = cc)
})

unknown_variables <- setdiff(combined_forest_table$variable, names(variable_labels))
if (length(unknown_variables) > 0) {
  stop("Variable names differ from 02_2: ", paste(unknown_variables, collapse = ", "))
}

combined_forest_table <- combined_forest_table %>%
  mutate(country = factor(country, levels = rev(unique(country))))

combined_forest_table <- combined_forest_table |>
  mutate(risk_factors = factor(variable,
    levels = names(variable_labels),
    labels = variable_labels
  )) |>
  arrange(variable, country) |>
  group_by(variable) |>
  mutate(group_order = row_number() + (as.numeric(as.factor(variable)) - 1) * 10) |>
  ungroup() |>
  mutate(hr_label = sprintf("%.2f (%.2f–%.2f)", HR, lower, upper))

# Forest plot ----

forest_plot <- ggplot(
  combined_forest_table,
  aes(
    x = country,
    y = HR,
    ymin = lower,
    ymax = upper,
    color = country
  )
) +
  geom_pointrange(position = position_dodge(width = 0.7), size = 0.5) +
  geom_hline(yintercept = 1, linetype = "solid") +
  scale_y_continuous(
    limits = c(0, max(combined_forest_table$upper, na.rm = TRUE) + 0.5),
    expand = expansion(mult = c(0, 0.05))
  ) +
  coord_flip() +
  facet_wrap(~risk_factors,
    scales = "free_y",
    ncol = 1
  ) +
  labs(
    y = "Hazard ratio",
    x = NULL,
    colour = "Country"
  ) +
  theme_minimal() +
  theme(
    legend.position = "bottom",
    panel.grid.major.x = element_line(color = "grey", linetype = "dashed"),
    panel.grid.minor.y = element_blank(),
    strip.text = element_text(face = "bold"),
    strip.background = element_blank()
  ) +
  scale_color_manual(values = country_colours, labels = country_names)


forest_plot

ggsave(filename = paste0(output_path, "forest_plot_DK_FI_NO_FR.png"), forest_plot, bg = "White")

# Random-effects meta-analysis ----

# Log hazard ratios, with standard errors derived from the 95% CIs
meta_table <- combined_forest_table %>%
  mutate(
    logHR = log(HR),
    SE = (log(upper) - log(lower)) / (2 * 1.96)
  ) %>%
  select(country, logHR, SE, risk_factors, HR)

meta_results <- meta_table %>%
  group_by(risk_factors) %>%
  group_modify(~ {
    m <- metagen(
      TE = .x$logHR,
      seTE = .x$SE,
      sm = "HR",
      method.tau = "REML",
      common = FALSE,
      random = TRUE
    )

    tibble(
      HR = exp(m$TE.random),
      lower_CI = exp(m$lower.random),
      upper_CI = exp(m$upper.random),
      I2 = m$I2,
      tau2 = m$tau^2
    )
  }) %>%
  ungroup()

write_csv(meta_results, paste0(output_path, "meta_results.csv"))

# Prevalences ----

counts_prevalences <- combined_forest_table %>%
  select(country, risk_factors, count, prevalence)

write_csv(counts_prevalences, paste0(output_path, "riskfactor_prevalence_all.csv"))
