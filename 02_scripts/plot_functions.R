# =============================================================================
# plot_functions.R -- the two main figures, drawn from the results CSV files
#
# Used in two places, so the figures are always identical:
#   * 02_scripts/08_figures.R, in the SRW, to check the figures before download
#   * manuscript/paper.qmd, on a laptop, from the downloaded CSV files
# Each function draws on the current graphics device (a PNG file, or a
# figure chunk in the manuscript). Needs `stage_order` from 02_scripts/labels.R.
# =============================================================================

library(dplyr)
library(ggplot2)
library(grid)

# --- Group order and colours -------------------------------------------------
# All participants first, then race and ethnicity groups in alphabetical order.
group_levels <- function(group) {
  c("All participants", sort(setdiff(unique(group), "All participants")))
}

group_colours <- function(groups) {
  setNames(c("black", "#1b9e77", "#d95f02", "#7570b3", "#e7298a",
             "#66a61e", "#e6ab02", "#a6761d")[seq_along(groups)], groups)
}

# --- Figure 1: weighted mean cognition by race and ethnicity -----------------
# cognition: rows of cognition_by_group.csv
# Composite on top, the four tests in a 2 x 2 grid below, same x-axis.
draw_cognition_figure <- function(cognition) {
  groups  <- group_levels(cognition$group)
  colours <- group_colours(groups)
  z_rows  <- cognition |> filter(measure_key != "low_cog")
  measure_order <- unique(z_rows$measure)          # file order = display order
  x_range <- range(c(z_rows$lower_95, z_rows$upper_95, 0), na.rm = TRUE)

  outcome_panel <- function(measures, n_columns) {
    z_rows |>
      filter(measure %in% measures) |>
      mutate(measure = factor(measure, levels = measure_order),
             group   = factor(group, levels = rev(groups))) |>   # top to bottom
      ggplot(aes(x = estimate, y = group, colour = group)) +
      geom_vline(xintercept = 0, colour = "grey60") +
      geom_pointrange(aes(xmin = lower_95, xmax = upper_95), size = 0.3,
                      na.rm = TRUE) +
      facet_wrap(~ measure, ncol = n_columns, labeller = label_wrap_gen(width = 35)) +
      coord_cartesian(xlim = x_range) +
      scale_colour_manual(values = colours, guide = "none") +
      labs(x = NULL, y = NULL) +
      theme_minimal(base_size = 10) +
      theme(strip.text = element_text(face = "bold", hjust = 0),
            panel.border = element_rect(colour = "grey80", fill = NA))
  }
  composite_plot  <- outcome_panel(measure_order[1], 1)
  components_plot <- outcome_panel(measure_order[-1], 2)

  grid.newpage()
  pushViewport(viewport(layout = grid.layout(
    3, 1, heights = unit(c(1, 2, 0.4), c("null", "null", "in")))))
  pushViewport(viewport(layout.pos.row = 1)); print(composite_plot, newpage = FALSE); popViewport()
  pushViewport(viewport(layout.pos.row = 2)); print(components_plot, newpage = FALSE); popViewport()
  pushViewport(viewport(layout.pos.row = 3))
  grid.text("Weighted mean z-score (95% CI); higher = better performance",
            gp = gpar(fontsize = 10))
  popViewport(2)
}

# --- Figure 2: attributable estimates by life-course stage -------------------
# estimates: rows of attributable_estimates.csv for ONE outcome, statistic
#            "attributable", main risk factors only
# Left column: pooled, ACEs, education. Middle column: midlife risk factors.
# Legend on the right. base_size changes the text size.
draw_attributable_figure <- function(estimates, x_label, base_size = 9) {
  groups  <- group_levels(estimates$group)
  colours <- group_colours(groups)
  plot_data <- estimates |>
    mutate(group = factor(group, levels = rev(groups)),           # top to bottom
           risk_factor = reorder(risk_factor, -label_order))
  x_limits <- range(c(plot_data$lower_95, plot_data$upper_95, 0), na.rm = TRUE)

  stage_panel <- function(which_stage) {
    plot_data |>
      filter(stage == which_stage) |>
      ggplot(aes(x = estimate, y = risk_factor, colour = group)) +
      geom_vline(xintercept = 0, colour = "grey60") +
      geom_pointrange(aes(xmin = lower_95, xmax = upper_95),
                      position = position_dodge(width = 0.8), size = 0.2) +
      scale_y_discrete(labels = function(x) stringr::str_wrap(x, 32)) +
      scale_colour_manual(values = colours, breaks = groups, name = NULL,
                          drop = FALSE, labels = function(x) stringr::str_wrap(x, 18)) +
      coord_cartesian(xlim = x_limits) +
      labs(title = stringr::str_wrap(which_stage, 45), x = NULL, y = NULL) +
      theme_minimal(base_size = base_size) +
      theme(plot.title = element_text(face = "bold", size = base_size),
            panel.border = element_rect(colour = "grey80", fill = NA),
            legend.position = "none")
  }

  # Stack panels in one column, aligned, with heights proportional to the
  # number of risk factors in each stage
  stack_panels <- function(stages) {
    grobs <- lapply(stages, function(s) {
      g <- ggplotGrob(stage_panel(s))
      panel_row <- g$layout$t[g$layout$name == "panel"]
      g$heights[panel_row] <- unit(n_distinct(plot_data$key[plot_data$stage == s]), "null")
      g
    })
    do.call(rbind, c(grobs, size = "max"))
  }
  left  <- stack_panels(stage_order[1:3])
  right <- stack_panels(stage_order[4])

  # Shared legend, taken from a full plot, in one column on the right
  # (tight margins and wrapped labels so the plots get the width)
  legend_plot <- stage_panel(stage_order[4]) +
    theme(legend.position   = "right",
          legend.margin     = margin(0, 0, 0, 0),
          legend.box.spacing = unit(0, "pt"),
          legend.key.width  = unit(0.8, "lines")) +
    guides(colour = guide_legend(ncol = 1))
  legend <- gtable::gtable_filter(ggplotGrob(legend_plot), "guide-box")
  legend_width <- sum(legend$widths) + unit(6, "pt")

  grid.newpage()
  pushViewport(viewport(layout = grid.layout(
    2, 3,
    widths  = unit.c(unit(1, "null"), unit(1, "null"), legend_width),
    heights = unit(c(1, 0.4), c("null", "in")))))
  draw_at <- function(g, row, col) {
    pushViewport(viewport(layout.pos.row = row, layout.pos.col = col))
    grid.draw(g)
    popViewport()
  }
  draw_at(left, 1, 1)
  draw_at(right, 1, 2)
  draw_at(legend, 1, 3)
  pushViewport(viewport(layout.pos.row = 2, layout.pos.col = 1:2))
  grid.text(x_label, gp = gpar(fontsize = base_size + 1))
  popViewport()
  popViewport()
}
