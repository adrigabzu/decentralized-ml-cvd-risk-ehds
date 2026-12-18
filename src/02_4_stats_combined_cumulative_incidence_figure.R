## Description: Figure of the cumulative incidence of CVD in all countries
## (2010-2018 and 2014-2018) with numbers at risk, from the Aalen-Johansen
## tables exported by 02_1.
##
## Author: Anna-Leena Vuorinen, Adrian G. Zucco
## ------------------------------------

source("config.R")

packages <- c("tidyverse", "patchwork")
lapply(packages, library, character.only = TRUE)

output_path <- paste0(results_dir, "combined/")
dir.create(output_path, recursive = TRUE, showWarnings = FALSE)

# Plot parameters ----

minx <- 0
maxx <- 9
miny <- 0
maxy <- 15
stepx <- 2

country_full_names <- country_names

# Data ----

# Some countries export with ";" as separator
read_survtable <- function(cc, suffix = "") {
  path <- paste0(results_dir, cc, "/cumulative_incidence/survfitAJ_composite_inpat_", cc, suffix, ".csv")
  sep <- if (grepl(";", readLines(path, n = 1))) ";" else ","
  read.csv(path, sep = sep) %>%
    mutate(strata = cc, across(c(time, estimate, conf.low, conf.high), as.numeric))
}

plot_countries <- c("FI", "DK", "NO", "FR")

surv_table_all <- map_dfr(plot_countries, read_survtable)

# Cumulative incidence 2010-2018 ----

p <- surv_table_all %>%
  ggplot(aes(x = time, y = (estimate * 100), color = strata, fill = strata)) +
  geom_ribbon(
    aes(ymin = conf.low * 100, ymax = conf.high * 100),
    alpha = 0.15,
    linetype = 1
  ) +
  geom_step(linewidth = 1) +
  scale_color_manual(values = country_colours, labels = country_full_names[names(country_colours)]) +
  scale_fill_manual(values = country_colours, labels = country_full_names[names(country_colours)]) +
  theme_classic() +
  scale_x_continuous(
    limits = c(minx, maxx),
    breaks = seq(minx, maxx, by = stepx),
    labels = c(2010, 2012, 2014, 2016, 2018)
  ) +
  scale_y_continuous(limits = c(miny, maxy)) +
  labs(
    x = NULL,
    y = "Cumulative incidence (%)",
    title = "",
    color = NULL,
    fill = NULL
  ) +
  theme(
    axis.title.y = element_text(size = 18),
    axis.text.x = element_text(size = 14),
    axis.text.y = element_text(size = 16),
    legend.text = element_text(size = 16),
    axis.ticks = element_line(linewidth = 1.2),
    legend.position = "top"
  )
p

# Number at risk at each x-axis break
risk_data <- surv_table_all %>%
  filter(
    round(time, 2) %in% seq(minx, maxx, stepx)
  )

t <- ggplot(risk_data, aes(x = time, y = fct_rev(strata))) +
  geom_text(aes(label = n.risk)) +
  scale_y_discrete(
    labels =
      country_full_names
  ) +
  scale_x_continuous(
    breaks = seq(minx, maxx, by = stepx),
    limits = c(minx, maxx),
    labels = c(2010, 2012, 2014, 2016, 2018)
  ) +
  ggtitle("Number at risk") +
  theme_void() +
  theme(
    axis.text.y     = element_text(size = 12, face = "bold", hjust = 0.5),
    plot.title      = element_text(size = 12, face = "bold"),
    plot.margin     = margin(0, 5, 5, 5)
  )

km <- (p / t) + plot_layout(heights = c(1, 0.25))
km

ggsave(
  filename = paste0(output_path, "cumulative_incidence_DK_FI_NO_FR.png"), km,
  bg = "White", width = 10, height = 8
)

# Cumulative incidence 2014-2018 ----

surv_table_all2 <- map_dfr(plot_countries, read_survtable, suffix = "14_18")

minx <- 0
maxx <- 5
miny <- 0
maxy <- 15
stepx <- 1

p2 <- surv_table_all2 %>%
  ggplot(aes(x = time, y = (estimate * 100), color = strata, fill = strata)) +
  geom_ribbon(
    aes(ymin = conf.low * 100, ymax = conf.high * 100),
    alpha = 0.15,
    linetype = 1
  ) +
  geom_step(linewidth = 1) +
  scale_color_manual(values = country_colours, labels = country_full_names[names(country_colours)]) +
  scale_fill_manual(values = country_colours, labels = country_full_names[names(country_colours)]) +
  theme_classic() +
  scale_x_continuous(
    limits = c(minx, maxx),
    breaks = seq(minx, maxx, by = stepx),
    labels = 2014:2019
  ) +
  scale_y_continuous(limits = c(miny, maxy)) +
  labs(
    x = NULL,
    y = "Cumulative incidence (%)",
    title = "",
    color = NULL,
    fill = NULL
  ) +
  theme(
    axis.title.y = element_text(size = 18),
    axis.text.x = element_text(size = 14),
    axis.text.y = element_text(size = 16),
    legend.text = element_text(size = 16),
    axis.ticks = element_line(linewidth = 1.2),
    legend.position = "top"
  )
p2

risk_data2 <- surv_table_all2 %>%
  filter(
    round(time, 2) %in% seq(minx, maxx, stepx)
  )

t2 <- ggplot(risk_data2, aes(x = time, y = fct_rev(strata))) +
  geom_text(aes(label = n.risk)) +
  scale_x_continuous(
    breaks = seq(minx, maxx, by = stepx),
    limits = c(minx, maxx),
    labels = 2014:2019
  ) +
  ggtitle("Number at risk") +
  theme_void() +
  theme(
    axis.text.y     = element_text(size = 12, face = "bold", hjust = 0.5),
    plot.title      = element_text(size = 12, face = "bold"),
    plot.margin     = margin(0, 5, 5, 5)
  )

km2 <- (p2 / t2) + plot_layout(heights = c(1, 0.25))
km2

ggsave(
  filename = paste0(output_path, "cumulative_incidence_14-18_DK_FI_NO_FR.png"), km2,
  bg = "White", width = 10, height = 8
)
