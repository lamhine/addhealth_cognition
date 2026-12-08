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

groups <- c("All participants", levels(d1$race_eth))

table1 <- expand_grid(key = factors_to_describe, race_eth = groups) |>
  rowwise() |>
  reframe(prevalence(key, race_eth)) |>
  # if either count is suppressed, suppress the percentage too
  mutate(weighted_pct = ifelse(is.na(n_exposed) | is.na(n_unexposed), NA, weighted_pct)) |>
  add_labels() |>
  mutate(race_eth = factor(race_eth, levels = groups)) |>
  arrange(stage, label, race_eth) |>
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
  select(stage, risk_factor = label, pct_missing_before_imputation)
write.csv(missing_table, file.path(out_dir, "table_missing_data.csv"), row.names = FALSE)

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
  arrange(outcome, statistic, stage, label, race_eth) |>
  select(outcome, statistic, stage, risk_factor = label, race_eth,
         estimate, se, lower_95, upper_95)
write.csv(table2, file.path(out_dir, "table2_attributable_effects.csv"),
          row.names = FALSE)

# --- Figures: estimates by life-course stage and race/ethnicity -------------
# One figure per outcome. Rows are grouped by life-course stage; colours are
# race and ethnicity groups, with all participants in black. Sensitivity
# analyses (AHPVT-adjusted ACEs, Wave VI measures) are in Table 2 only.
plot_keys <- c("ace_4plus", "ace_count", "less_educ", midlife_factors, "all_factors")

group_colours <- setNames(
  c("black", "#1b9e77", "#d95f02", "#7570b3", "#e7298a", "#66a61e", "#e6ab02"),
  groups)

make_figure <- function(which_outcome, x_label, file_name) {
  plot_data <- results |>
    filter(outcome == which_outcome, statistic == "attributable",
           key %in% plot_keys) |>
    add_labels() |>
    mutate(race_eth = factor(race_eth, levels = rev(groups)),
           label    = factor(label, levels = rev(variable_labels$label)))

  figure <- ggplot(plot_data, aes(x = estimate, y = label, colour = race_eth)) +
    geom_vline(xintercept = 0, colour = "grey60") +
    geom_pointrange(aes(xmin = lower_95, xmax = upper_95),
                    position = position_dodge(width = 0.75), size = 0.25) +
    facet_grid(stage ~ ., scales = "free_y", space = "free_y",
               labeller = label_wrap_gen(width = 18)) +
    scale_colour_manual(values = group_colours, breaks = groups, name = NULL) +
    labs(x = x_label, y = NULL) +
    theme_minimal(base_size = 10) +
    theme(strip.text.y = element_text(angle = 0, hjust = 0),
          legend.position = "bottom") +
    guides(colour = guide_legend(nrow = 2))

  ggsave(file.path(out_dir, file_name), figure, width = 9, height = 10, dpi = 300)
}

make_figure("cog_composite",
            "Attributable mean difference in the TestMyBrain composite (SD units)\nnegative = removing the factor would raise mean cognition",
            "figure_attributable_mean_difference.png")
make_figure("low_cog",
            "Population attributable fraction: share of people scoring in the lowest 20%\nof the composite attributable to the factor",
            "figure_paf_lowest_20pct.png")

message("Wrote tables and figures to ", out_dir, "/")
