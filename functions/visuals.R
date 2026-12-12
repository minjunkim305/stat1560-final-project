library(dplyr)
library(ggplot2)

#' Plot delay rates by food security
#'
#' @param factor_summary data.frame Output of analyze_factors() (Part 1)
#' @return ggplot bar chart of weighted delay rates with 95% intervals
plot_delay_rates <- function(factor_summary) {
  plot_data <- factor_summary %>%
    filter(factor == "food_security") %>%
    mutate(level = reorder(level, delay_rate))

  ggplot(plot_data, aes(x = level, y = delay_rate)) +
    geom_col(width = 0.6, fill = "#257de0") +
    geom_errorbar(aes(ymin = delay_rate - 1.96 * se,
                      ymax = delay_rate + 1.96 * se),
                  width = 0.15) +
    geom_text(aes(y = delay_rate + 1.96 * se,
                  label = sprintf("%.0f%%", 100 * delay_rate)),
              vjust = -0.6) +
    scale_y_continuous(labels = scales::percent,
                       expand = expansion(mult = c(0, 0.12))) +
    labs(title = "Delayed care rises as food security falls",
         subtitle = "Adults, survey-weighted, 2021-2024",
         x = NULL, y = "Delayed care because of cost") +
    theme_minimal(base_size = 13) +
    theme(panel.grid.major.x = element_blank())
}

#' Plot gains curves for the targeting models
#'
#' @param gains_curves data.frame gains_curves from budget_targeting() (Part 3)
#' @param budget_prop numeric budget to mark with a vertical line, default set
#' @return ggplot One line per model, plus random selection
plot_gains <- function(gains_curves, budget_prop = 0.1) {
  models <- c("Insurance", "Financial strain", "Combined", "Random")
  plot_data <- gains_curves %>%
    mutate(model = factor(model, levels = models))

  ggplot(plot_data, aes(x = population_prop, y = cases_reached,
                        color = model, linetype = model)) +
    geom_vline(xintercept = budget_prop, color = "grey70") +
    geom_line(linewidth = 0.9) +
    annotate("text", x = budget_prop + 0.01, y = 0.97, hjust = 0,
             color = "grey40",
             label = paste0(100 * budget_prop, "% budget")) +
    scale_color_manual(values = c("#257de0", "#f47230", "#00b894", "grey50")) +
    scale_linetype_manual(values = c("solid", "solid", "longdash", "dotted")) +
    scale_x_continuous(labels = scales::percent) +
    scale_y_continuous(labels = scales::percent) +
    labs(title = "Targeting by financial strain reaches far more delayers",
         subtitle = "Insured adults in the held-out test set",
         x = "Share of adults helped (highest risk first)",
         y = "Share of delayers reached",
         color = NULL, linetype = NULL) +
    theme_minimal(base_size = 13) +
    theme(legend.position = "bottom")
}
