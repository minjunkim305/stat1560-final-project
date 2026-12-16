library(dplyr)
library(ggplot2)
library(tidyr)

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

#' Plot odds ratios, insurance-only vs combined model
#'
#' @description Shows how the insurance odds ratios change once financial
#' strain is in the model. Intercepts are dropped.
#' @param odds_ratios list odds_ratios from prediction_model() (Part 2)
#' @return ggplot odds ratios with 95% CIs on a log scale
plot_odds_ratios <- function(odds_ratios) {
  plot_data <- bind_rows(
    mutate(odds_ratios$insurance, model = "Insurance only"),
    mutate(odds_ratios$both, model = "Combined")
  ) %>%
    filter(term != "(Intercept)") %>%
    mutate(
      # "insurance_typeMedicaid" -> "Medicaid (vs private)" etc
      label = case_when(
        startsWith(term, "insurance_type") ~
          paste(sub("insurance_type", "", term), "(vs private)"),
        startsWith(term, "food_security") ~
          paste(sub("food_security", "", term), "(vs food secure)"),
        startsWith(term, "poverty_group") ~
          paste("Poverty ratio", sub("poverty_group", "", term), "(vs 4.0+)")
      ),
      label = factor(label, levels = rev(unique(label))),
      model = factor(model, levels = c("Insurance only", "Combined"))
    )

  ggplot(plot_data, aes(x = odds_ratio, y = label, color = model)) +
    geom_vline(xintercept = 1, color = "grey60") +
    geom_pointrange(aes(xmin = lower, xmax = upper),
                    position = position_dodge(width = 0.5)) +
    scale_x_log10() +
    scale_color_manual(values = c("grey50", "#257de0")) +
    labs(title = "Medicaid looks no different until strain is controlled for",
         subtitle = "Odds ratios for delaying care, insured adults (training set)",
         x = "Odds ratio (log scale)", y = NULL, color = NULL) +
    theme_minimal(base_size = 13) +
    theme(legend.position = "bottom")
}

#' Part 1's delay rates across two factors, heatmap style
#'
#' @param two_factor_table data.frame output of delay_by_two_factors()
#' @param row_factor character factor on the y axis, default poverty_group
#' @param col_factor character factor on the x axis, default insurance_type
#' 
#' @return tiles shaded by weighted delay rate, labeled with rate
plot_two_factor_heatmap <- function(two_factor_table,
                                    row_factor = "poverty_group",
                                    col_factor = "insurance_type") {
  plot_data <- two_factor_table %>%
    mutate(
      row = .data[[row_factor]],
      col = .data[[col_factor]],
      # dark tiles get white text so the label stays readable
      text_color = ifelse(delay_rate > 0.75 * max(delay_rate),
                          "white", "black")
    )

  ggplot(plot_data, aes(x = col, y = row, fill = delay_rate)) +
    geom_tile(color = "white", linewidth = 1) +
    geom_text(aes(label = sprintf("%.1f%%", 100 * delay_rate),
                  color = text_color), size = 5) +
    scale_color_identity() +
    scale_fill_gradient(low = "#eef4fc", high = "#1c5fae",
                        labels = scales::percent) +
    labs(title = "Near-poor adults on private plans delay care most",
         subtitle = "Insured adults, survey-weighted, 2021-2024",
         x = NULL, y = "Income vs poverty line",
         fill = "Delayed care\nbecause of cost") +
    theme_minimal(base_size = 13) +
    theme(panel.grid = element_blank())
}

#' Plot budget targeting results
#'
#' @param budget_results data.frame Output of Part 3
#' @return Bar chart comparing reach before and after dropout

plot_budget_results <- function(budget_results) {

  # selecting the needed columns to compare targeting strategies  
  plot_data <- budget_results %>%
    select( model,
      cases_reached,
      expected_cases_receiving_assistance
    ) %>%
  
  # converting to long format here so that both outcomes can be plotted
   pivot_longer(
      cols = -model,
      names_to = "outcome",
      values_to = "proportion"
    ) %>%
    # renaming the outcomes for readibility for the legend 
    mutate(
      outcome = case_when(
        outcome == "cases_reached" ~ "Cases reached",
        TRUE ~ "Cases receiving assistance"
      ),
      model = factor(
        model,
        levels = c("Insurance", "Financial strain", "Combined", "Random")
      )
    )
  
  # creating a bar chart graph to compare outcomes across the four models 
  ggplot(plot_data, aes(x = model, y = proportion,
                        fill = outcome)) +
    # placing the before + after dropout rates right next to each other 
    geom_col(position = "dodge", width = 0.7) +
    scale_y_continuous(labels = scales::percent) +
    scale_fill_manual(values = c("#257de0", "#f47230")) +
    # adding the labels and the titles 
    labs(
      title = "Effectiveness of budget targeting strategies",
      subtitle = "Before and after accounting for dropout",
      x = NULL,
      y = "Share of delayed-care cases",
      fill = NULL
    ) +
    # setting the overall appearence and legend placement 
    theme_minimal(base_size = 13) +
    theme(legend.position = "bottom")
}