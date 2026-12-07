# =============================================================================
# 07_tables.R -- write aggregate results (CSV and PNG only)
#
# Everything written here is an aggregate: weighted percentages, means and
# model estimates. Unweighted counts below `min_cell` are suppressed.
# Before requesting download from the SRW, check every file by eye.
# =============================================================================

library(dplyr)
library(survey)
library(ggplot2)

dir.create(out_dir, showWarnings = FALSE)

# --- Table 1: prevalence of each risk factor (first imputed data set) ------
# Counts and weighted percentages come from imputation 1, in the analytic
# sample (all four TestMyBrain tests). Missingness before imputation is
# reported alongside.
d1 <- imputed[[1]]
design1 <- svydesign(ids = ~cluster, strata = ~strata, weights = ~weight,
                     nest = TRUE, data = d1)
design1 <- subset(design1, has_all_four)

factors_to_describe <- c("ace_4plus", "less_educ", midlife_factors,
                         isolation_sensitivity, exam_measures, descriptive_only)

table1 <- bind_rows(lapply(factors_to_describe, function(v) {
  in_sample <- d1$has_all_four
  n_exposed   <- sum(d1[[v]][in_sample] == 1, na.rm = TRUE)
  n_unexposed <- sum(d1[[v]][in_sample] == 0, na.rm = TRUE)
  pct <- svymean(reformulate(v), design1, na.rm = TRUE)
  tibble(
    risk_factor       = v,
    n_exposed         = suppress_small(n_exposed, min_cell),
    n_unexposed       = suppress_small(n_unexposed, min_cell),
    weighted_pct      = round(100 * as.numeric(coef(pct)), 1),
    # (NA for ace_4plus, which is built after imputing its ten components)
    pct_missing_before_imputation = if (v %in% names(analysis_data))
      round(100 * mean(is.na(analysis_data[[v]][analysis_data$has_all_four])), 1) else NA
  )
})) |>
  # if either count is suppressed, suppress the percentage too
  mutate(weighted_pct = ifelse(is.na(n_exposed) | is.na(n_unexposed), NA, weighted_pct))

write.csv(table1, file.path(out_dir, "table1_risk_factor_prevalence.csv"),
          row.names = FALSE)

# --- Table 2: attributable effects ---------------------------------------------
table2 <- results |>
  mutate(across(c(estimate, se, lower_95, upper_95), ~ round(.x, 3)))
write.csv(table2, file.path(out_dir, "table2_attributable_effects.csv"),
          row.names = FALSE)

# --- Figure: attributable mean difference, main analysis -----------------------
plot_data <- results |>
  filter(outcome == "cog_composite", statistic == "attributable") |>
  mutate(analysis = reorder(analysis, estimate))

figure <- ggplot(plot_data, aes(x = estimate, y = analysis)) +
  geom_vline(xintercept = 0, colour = "grey60") +
  geom_pointrange(aes(xmin = lower_95, xmax = upper_95)) +
  labs(x = "Attributable mean difference in the TestMyBrain composite (SD units)\nnegative = removing the factor would raise mean cognition",
       y = NULL) +
  theme_minimal(base_size = 11)

ggsave(file.path(out_dir, "figure_attributable_mean_difference.png"),
       figure, width = 8, height = 5, dpi = 300)

message("Wrote tables and figure to ", out_dir, "/")
