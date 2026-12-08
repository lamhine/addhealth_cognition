# =============================================================================
# 07_tables.R -- write aggregate results (CSV and PNG only)
#
# Everything written here is an aggregate: weighted percentages, means and
# model estimates, for all participants and for each race and ethnicity group.
# Unweighted counts below `min_cell` are suppressed, along with the
# percentage they belong to.
# Before requesting download from the SRW, check every file by eye.
# =============================================================================

library(dplyr)
library(tidyr)
library(survey)
library(ggplot2)
library(grid)

dir.create(out_dir, showWarnings = FALSE)

# --- Table 1: prevalence of each risk factor, overall and by race/ethnicity --
# Counts and weighted percentages come from imputation 1, among people with
# all four TestMyBrain tests. The exam measures are not imputed, so their
# percentages are among exam participants with that measure.
d1 <- imputed[[1]]
design1 <- svydesign(ids = ~cluster, strata = ~strata, weights = ~weight,
                     nest = TRUE, data = d1)
design1 <- subset(design1, has_all_four)

factors_to_describe <- c("ace_4plus", "less_educ", midlife_factors,
                         isolation_sensitivity, exam_measures, descriptive_only)

prevalence <- function(v, group) {
  rows <- d1$has_all_four & (group == "All participants" | d1$race_eth == group)
  design_g <- if (group == "All participants") design1 else
    subset(design1, race_eth == group)
  n_exposed   <- sum(d1[[v]][rows] == 1, na.rm = TRUE)
  n_unexposed <- sum(d1[[v]][rows] == 0, na.rm = TRUE)
  pct <- svymean(reformulate(v), design_g, na.rm = TRUE)
  tibble(
    key          = v,
    race_eth     = group,
    n_exposed    = suppress_small(n_exposed, min_cell),
    n_unexposed  = suppress_small(n_unexposed, min_cell),
    weighted_pct = round(100 * as.numeric(coef(pct)), 1)
  )
}

# All participants first, then groups in alphabetical order
groups <- c("All participants", levels(d1$race_eth))

table1 <- expand_grid(key = factors_to_describe, race_eth = groups) |>
  rowwise() |>
  reframe(prevalence(key, race_eth)) |>
  # if either count is suppressed, suppress the percentage too
  mutate(weighted_pct = ifelse(is.na(n_exposed) | is.na(n_unexposed), NA, weighted_pct)) |>
  add_labels() |>
  mutate(race_eth = factor(race_eth, levels = groups)) |>
  arrange(stage, label_order, race_eth) |>
  select(stage, risk_factor = label, race_eth, n_exposed, n_unexposed, weighted_pct)

write.csv(table1, file.path(out_dir, "table1_prevalence_by_race_ethnicity.csv"),
          row.names = FALSE)

# Same percentages, one column per group (easier to read)
table1_wide <- table1 |>
  select(stage, risk_factor, race_eth, weighted_pct) |>
  pivot_wider(names_from = race_eth, values_from = weighted_pct)
write.csv(table1_wide, file.path(out_dir, "table1_prevalence_by_race_ethnicity_wide.csv"),
          row.names = FALSE)

# Missing data before imputation, all participants with the outcome
missing_table <- tibble(key = intersect(factors_to_describe, names(analysis_data))) |>
  rowwise() |>
  mutate(pct_missing_before_imputation =
           round(100 * mean(is.na(analysis_data[[key]][analysis_data$has_all_four])), 1)) |>
  ungroup() |>
  add_labels() |>
  arrange(stage, label_order) |>
  select(stage, risk_factor = label, pct_missing_before_imputation)
write.csv(missing_table, file.path(out_dir, "table_missing_data.csv"), row.names = FALSE)

group_colours <- setNames(
  c("black", "#1b9e77", "#d95f02", "#7570b3", "#e7298a", "#66a61e", "#e6ab02"),
  groups)

# --- Table 3 and figure: the outcome, overall and by race/ethnicity --------
# Weighted means (95% CI) of the composite and of each test (z-scores, higher
# = better), and the weighted percentage scoring in the lowest 20%. Means and
# percentages only: no distributions, which are closer to individual data.
outcome_vars <- c(
  "cog_composite" = "TestMyBrain composite",
  "z_vpa"         = "Verbal paired associates (accuracy)",
  "z_dsm"         = "Digit symbol matching (speed, reversed)",
  "z_gcpt"        = "Gradual-onset continuous performance test (d-prime)",
  "z_bds"         = "Backward digit span (span)",
  "low_cog"       = "Lowest 20% of the composite (%)"
)

outcome_summary <- function(v, group) {
  design_g <- if (group == "All participants") design1 else
    subset(design1, race_eth == group)
  n <- sum(design_g$variables$has_all_four)
  m <- svymean(reformulate(v), design_g, na.rm = TRUE)
  ci <- confint(m)
  scale <- if (v == "low_cog") 100 else 1
  tibble(measure = outcome_vars[[v]], race_eth = group,
         n = suppress_small(n, min_cell),
         mean = round(scale * as.numeric(coef(m)), 2),
         lower_95 = round(scale * ci[1], 2), upper_95 = round(scale * ci[2], 2))
}

table3 <- expand_grid(v = names(outcome_vars), race_eth = groups) |>
  rowwise() |>
  reframe(outcome_summary(v, race_eth)) |>
  mutate(across(c(mean, lower_95, upper_95), ~ ifelse(is.na(n), NA, .x)),
         measure  = factor(measure, levels = outcome_vars),
         race_eth = factor(race_eth, levels = groups)) |>
  arrange(measure, race_eth)
write.csv(table3, file.path(out_dir, "table3_cognition_by_race_ethnicity.csv"),
          row.names = FALSE)

# Composite on top, the four component tests in a 2 x 2 grid below, all on
# the same x-axis so they can be compared
z_rows  <- table3 |> filter(measure != outcome_vars[["low_cog"]])
x_range <- range(c(z_rows$lower_95, z_rows$upper_95, 0), na.rm = TRUE)
outcome_panel <- function(measures, n_columns) {
  table3 |>
    filter(measure %in% measures) |>
    mutate(race_eth = factor(race_eth, levels = rev(groups))) |>
    ggplot(aes(x = mean, y = race_eth, colour = race_eth)) +
    geom_vline(xintercept = 0, colour = "grey60") +
    geom_pointrange(aes(xmin = lower_95, xmax = upper_95), size = 0.3) +
    facet_wrap(~ measure, ncol = n_columns) +
    coord_cartesian(xlim = x_range) +
    scale_colour_manual(values = group_colours, guide = "none") +
    labs(x = NULL, y = NULL) +
    theme_minimal(base_size = 10) +
    theme(strip.text = element_text(face = "bold", hjust = 0),
          panel.border = element_rect(colour = "grey80", fill = NA))
}
composite_plot  <- outcome_panel(outcome_vars[["cog_composite"]], 1)
components_plot <- outcome_panel(outcome_vars[c("z_vpa", "z_dsm", "z_gcpt", "z_bds")], 2)

png(file.path(out_dir, "figure_cognition_by_race_ethnicity.png"),
    width = 10, height = 9, units = "in", res = 300)
grid.newpage()
pushViewport(viewport(layout = grid.layout(
  3, 1, heights = unit(c(1, 2, 0.4), c("null", "null", "in")))))
pushViewport(viewport(layout.pos.row = 1)); print(composite_plot, newpage = FALSE); popViewport()
pushViewport(viewport(layout.pos.row = 2)); print(components_plot, newpage = FALSE); popViewport()
pushViewport(viewport(layout.pos.row = 3))
grid.text("Weighted mean z-score (95% CI); higher = better performance", gp = gpar(fontsize = 10))
popViewport()
dev.off()

# --- Table 2: attributable effects, overall and by race/ethnicity -----------
outcome_labels <- c(
  "cog_composite" = "Attributable mean difference in the composite (SD units)",
  "low_cog"       = "PAF for scoring in the lowest 20% of the composite",
  "cog_composite (no quality flags, adjusted for sample)" =
    "Sensitivity: no TestMyBrain quality flags, adjusted for sample",
  "cog_composite (Wave V home exam subsample)" =
    "Sensitivity: Wave V home exam subsample (measured values)"
)

table2 <- results |>
  add_labels() |>
  mutate(outcome  = outcome_labels[outcome],
         race_eth = factor(race_eth, levels = groups),
         across(c(estimate, se, lower_95, upper_95), ~ round(.x, 3))) |>
  arrange(outcome, statistic, stage, label_order, race_eth) |>
  select(outcome, statistic, stage, risk_factor = label, race_eth,
         estimate, se, lower_95, upper_95)
write.csv(table2, file.path(out_dir, "table2_attributable_effects.csv"),
          row.names = FALSE)

# --- Figures: estimates by life-course stage and race/ethnicity -------------
# One figure per outcome. Left column: the pooled estimate (top), childhood
# and early life. Right column: midlife. Within each risk factor, all
# participants (black) come first, then each group in alphabetical order.
# Sensitivity analyses (AHPVT-adjusted ACEs, Wave VI, home exam) are in
# Table 2 only.

plot_keys <- c("all_factors", "ace_4plus", "ace_count", "less_educ", midlife_factors)


# One panel (a small ggplot) per life-course stage
stage_panel <- function(plot_data, which_stage, x_limits) {
  d <- plot_data |> filter(stage == which_stage)
  ggplot(d, aes(x = estimate, y = label, colour = race_eth)) +
    geom_vline(xintercept = 0, colour = "grey60") +
    geom_pointrange(aes(xmin = lower_95, xmax = upper_95),
                    position = position_dodge(width = 0.8), size = 0.2) +
    scale_y_discrete(labels = function(x) stringr::str_wrap(x, 32)) +
    scale_colour_manual(values = group_colours, breaks = groups, name = NULL,
                        drop = FALSE) +
    coord_cartesian(xlim = x_limits) +
    labs(title = which_stage, x = NULL, y = NULL) +
    theme_minimal(base_size = 9) +
    theme(plot.title = element_text(face = "bold", size = 9),
          panel.border = element_rect(colour = "grey80", fill = NA),
          legend.position = "none")
}

# Stack panels in one column, aligned, with panel heights proportional to
# the number of risk factors in each stage
stack_panels <- function(panels, n_rows) {
  grobs <- lapply(seq_along(panels), function(i) {
    g <- ggplotGrob(panels[[i]])
    panel_row <- g$layout$t[g$layout$name == "panel"]
    g$heights[panel_row] <- unit(n_rows[i], "null")
    g
  })
  do.call(rbind, c(grobs, size = "max"))
}

make_figure <- function(which_outcome, x_label, file_name) {
  plot_data <- results |>
    filter(outcome == which_outcome, statistic == "attributable",
           key %in% plot_keys) |>
    add_labels() |>
    mutate(race_eth = factor(race_eth, levels = rev(groups)),   # top to bottom
           label    = reorder(label, -label_order))
  x_limits <- range(c(plot_data$lower_95, plot_data$upper_95, 0), na.rm = TRUE)

  left_stages  <- stage_order[1:3]
  right_stages <- stage_order[4]
  n_rows <- function(st) sapply(st, function(s) n_distinct(plot_data$key[plot_data$stage == s]))

  left  <- stack_panels(lapply(left_stages,  function(s) stage_panel(plot_data, s, x_limits)),
                        n_rows(left_stages))
  right <- stack_panels(lapply(right_stages, function(s) stage_panel(plot_data, s, x_limits)),
                        n_rows(right_stages))

  # Shared legend, taken from a full plot
  legend_plot <- stage_panel(plot_data, right_stages, x_limits) +
    theme(legend.position = "bottom") +
    guides(colour = guide_legend(nrow = 1, reverse = FALSE))
  legend <- gtable::gtable_filter(ggplotGrob(legend_plot), "guide-box")

  png(file.path(out_dir, file_name), width = 12, height = 8, units = "in", res = 300)
  grid.newpage()
  pushViewport(viewport(layout = grid.layout(
    3, 2, heights = unit(c(1, 0.6, 0.5), c("null", "in", "in")))))
  print_at <- function(g, row, col) {
    pushViewport(viewport(layout.pos.row = row, layout.pos.col = col))
    grid.draw(g)
    popViewport()
  }
  print_at(left, 1, 1)
  print_at(right, 1, 2)
  pushViewport(viewport(layout.pos.row = 2, layout.pos.col = 1:2))
  grid.text(x_label, gp = gpar(fontsize = 10))
  popViewport()
  print_at(legend, 3, 1:2)
  dev.off()
}

make_figure("cog_composite",
            "Attributable mean difference in the TestMyBrain composite (SD units); negative = removing the risk factor would raise mean cognition",
            "figure_attributable_mean_difference.png")
make_figure("low_cog",
            "Population attributable fraction: share of participants scoring in the lowest 20% of the composite that is attributable to the risk factor",
            "figure_paf_lowest_20pct.png")

message("Wrote tables and figures to ", out_dir, "/")
