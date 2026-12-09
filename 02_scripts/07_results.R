# =============================================================================
# 07_results.R -- write the aggregate results as CSV files
#
# These CSV files are the ONLY thing that needs to leave the SRW. The
# manuscript (manuscript/paper.qmd) builds every table and figure from them,
# so a new run in the SRW only needs a new download and a re-render.
#
# Every file is an aggregate: weighted percentages, means and model
# estimates, for all participants and for each race and ethnicity group.
# Unweighted counts below `min_cell` are suppressed (NA), together with the
# estimate they belong to. Numbers are rounded to 4 decimals here; the
# manuscript rounds them for display.
# Before requesting download from the SRW, check every file by eye.
#
# Files written to 03_results/<data_mode>/:
#   run_info.csv                 date, settings and sample size of this run
#   sample_characteristics.csv   Table 1
#   risk_factor_prevalence.csv   Table 2 (and supplement)
#   cognition_by_group.csv       Figure 1 (exact numbers in the supplement)
#   attributable_estimates.csv   Figure 2 (exact numbers, PAF and
#                                sensitivity analyses in the supplement)
#   missing_data.csv             supplement
# =============================================================================

library(dplyr)
library(tidyr)
library(survey)

dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

write_result <- function(d, file_name) {
  d <- d |> mutate(across(where(is.numeric), ~ round(.x, 4)))
  write.csv(d, file.path(out_dir, file_name), row.names = FALSE, na = "")
}

# Descriptive tables use imputation 1, among people with all four
# TestMyBrain tests. The exam measures are not imputed, so their percentages
# are among exam participants with that measure.
d1 <- imputed[[1]]
design1 <- svydesign(ids = ~cluster, strata = ~strata, weights = ~weight,
                     nest = TRUE, data = d1)
design1 <- subset(design1, has_all_four)

# All participants first, then groups in alphabetical order
groups <- c("All participants", levels(d1$race_eth))

# The design and the rows for one group
group_design <- function(group) {
  if (group == "All participants") design1 else subset(design1, race_eth == group)
}
group_rows <- function(group) {
  d1$has_all_four & (group == "All participants" | d1$race_eth %in% group)
}

# Which analyses go in the main figure, and which are sensitivity analyses
main_keys        <- c("all_factors", "ace_4plus", "ace_count", "less_educ", midlife_factors)
sensitivity_keys <- c("ace_4plus_ahpvt", "ace_count_ahpvt", isolation_sensitivity, exam_measures)
measure_set <- function(key) {
  case_when(key %in% main_keys        ~ "main",
            key %in% sensitivity_keys ~ "sensitivity",
            TRUE                      ~ "descriptive")
}

# --- Run information ---------------------------------------------------------
git_commit <- tryCatch(
  system("git rev-parse --short HEAD", intern = TRUE, ignore.stderr = TRUE),
  error = function(e) NA_character_, warning = function(w) NA_character_)
run_info <- tibble(
  setting = c("date", "data_mode", "code_version", "n_imputations", "n_bootstrap",
              "low_cog_cutoff", "min_cell", "n_with_all_four_tests", "R_version"),
  value   = c(format(Sys.Date()), data_mode,
              if (length(git_commit) == 1) git_commit else NA_character_,
              n_imputations, n_bootstrap, low_cog_cutoff, min_cell,
              suppress_small(sum(d1$has_all_four), min_cell),
              R.version$version.string)
)
write.csv(run_info, file.path(out_dir, "run_info.csv"), row.names = FALSE, na = "")

# --- Table 1: sample characteristics -----------------------------------------
# Weighted % for categories, weighted mean (SD) for age and AHPVT, weighted
# median (IQR) for household income. n is unweighted.
# Indicator columns for each category, and income back from the log scale
add_indicators <- function(d) {
  d |> mutate(sex_female        = as.numeric(sex == "Female"),
              sex_male          = as.numeric(sex == "Male"),
              parent_no_college = 1 - parent_college,
              income_1000s      = expm1(log_income))
}
d1 <- add_indicators(d1)
design1$variables <- add_indicators(design1$variables)

characteristic_rows <- function(group) {
  des  <- group_design(group)
  rows <- group_rows(group)

  pct_row <- function(characteristic, level, indicator) {
    est <- svymean(reformulate(indicator), des, na.rm = TRUE)
    tibble(characteristic, level, summary = "pct",
           n = sum(d1[[indicator]][rows] == 1, na.rm = TRUE),
           estimate = 100 * as.numeric(coef(est)))
  }
  mean_row <- function(characteristic, v) {
    m <- svymean(reformulate(v), des, na.rm = TRUE)
    s <- svyvar(reformulate(v), des, na.rm = TRUE)
    tibble(characteristic, level = NA_character_, summary = "mean_sd",
           n = sum(!is.na(d1[[v]][rows])),
           estimate = as.numeric(coef(m)), sd = sqrt(as.numeric(coef(s))))
  }
  median_row <- function(characteristic, v) {
    q <- svyquantile(reformulate(v), des, quantiles = c(0.25, 0.5, 0.75),
                     na.rm = TRUE, ci = FALSE)
    q <- as.numeric(coef(q))
    tibble(characteristic, level = NA_character_, summary = "median_iqr",
           n = sum(!is.na(d1[[v]][rows])),
           estimate = q[2], p25 = q[1], p75 = q[3])
  }

  # share of all participants in this group (weighted)
  share <- if (group == "All participants") 100 else
    100 * as.numeric(coef(svymean(~ I(race_eth == group), design1)))[2]

  bind_rows(
    tibble(characteristic = "Participants", level = NA_character_, summary = "pct",
           n = sum(rows), estimate = share),
    mean_row("Age at Wave VI (years)", "age_w6"),
    pct_row("Sex", "Female", "sex_female"),
    pct_row("Sex", "Male",   "sex_male"),
    pct_row("Parent education", "College degree or more", "parent_college"),
    pct_row("Parent education", "Less than a college degree", "parent_no_college"),
    median_row("Household income at Wave I ($1000s)", "income_1000s"),
    mean_row("Adolescent vocabulary (AHPVT, Wave I)", "ahpvt")
  ) |>
    mutate(group = group)
}

sample_characteristics <- bind_rows(lapply(groups, characteristic_rows)) |>
  mutate(across(any_of(c("estimate", "sd", "p25", "p75")), ~ ifelse(n < min_cell, NA, .x)),
         n = suppress_small(n, min_cell)) |>
  select(group, characteristic, level, summary, n, estimate, any_of(c("sd", "p25", "p75")))
write_result(sample_characteristics, "sample_characteristics.csv")

# --- Table 2: prevalence of each risk factor ---------------------------------
factors_to_describe <- c("ace_4plus", "less_educ", midlife_factors,
                         isolation_sensitivity, exam_measures, descriptive_only)

prevalence <- function(v, group) {
  rows <- group_rows(group)
  n_exposed   <- sum(d1[[v]][rows] == 1, na.rm = TRUE)
  n_unexposed <- sum(d1[[v]][rows] == 0, na.rm = TRUE)
  pct <- svymean(reformulate(v), group_design(group), na.rm = TRUE)
  ci  <- confint(pct)
  tibble(key = v, group = group,
         n_exposed = n_exposed, n_unexposed = n_unexposed,
         weighted_pct = 100 * as.numeric(coef(pct)),
         lower_95 = 100 * ci[1], upper_95 = 100 * ci[2])
}

risk_factor_prevalence <- expand_grid(key = factors_to_describe, group = groups) |>
  rowwise() |>
  reframe(prevalence(key, group)) |>
  # if either count is small, suppress both counts and the percentage
  mutate(too_small = n_exposed < min_cell | n_unexposed < min_cell,
         across(c(n_exposed, n_unexposed, weighted_pct, lower_95, upper_95),
                ~ ifelse(too_small, NA, .x))) |>
  add_labels() |>
  mutate(measure_set = measure_set(key),
         group = factor(group, levels = groups)) |>
  arrange(stage, label_order, group) |>
  select(measure_set, stage, key, risk_factor = label, label_order, group,
         n_exposed, n_unexposed, weighted_pct, lower_95, upper_95)
write_result(risk_factor_prevalence, "risk_factor_prevalence.csv")

# --- Missing data before imputation ------------------------------------------
missing_data <- tibble(key = intersect(factors_to_describe, names(analysis_data))) |>
  rowwise() |>
  mutate(pct_missing = 100 * mean(is.na(analysis_data[[key]][analysis_data$has_all_four]))) |>
  ungroup() |>
  add_labels() |>
  mutate(measure_set = measure_set(key)) |>
  arrange(stage, label_order) |>
  select(measure_set, stage, key, risk_factor = label, label_order, pct_missing)
write_result(missing_data, "missing_data.csv")

# --- Figure 1: the outcome, overall and by race and ethnicity ----------------
# Weighted means (95% CI) of the composite and of each test (z-scores,
# higher = better), and the weighted percentage scoring in the lowest 20%.
# Means and percentages only: no distributions, which are closer to
# individual data.
outcome_vars <- c(
  "cog_composite" = "TestMyBrain composite",
  "z_vpa"         = "Verbal paired associates (accuracy)",
  "z_dsm"         = "Digit symbol matching (speed, reversed)",
  "z_gcpt"        = "Gradual-onset continuous performance test (d-prime)",
  "z_bds"         = "Backward digit span (span)",
  "low_cog"       = "Lowest 20% of the composite (%)"
)

outcome_summary <- function(v, group) {
  m  <- svymean(reformulate(v), group_design(group), na.rm = TRUE)
  ci <- confint(m)
  scale <- if (v == "low_cog") 100 else 1
  tibble(measure_key = v, measure = outcome_vars[[v]], group = group,
         n = sum(group_rows(group)),
         estimate = scale * as.numeric(coef(m)),
         lower_95 = scale * ci[1], upper_95 = scale * ci[2])
}

cognition_by_group <- expand_grid(v = names(outcome_vars), group = groups) |>
  rowwise() |>
  reframe(outcome_summary(v, group)) |>
  mutate(across(c(estimate, lower_95, upper_95), ~ ifelse(n < min_cell, NA, .x)),
         n = suppress_small(n, min_cell))
write_result(cognition_by_group, "cognition_by_group.csv")

# --- Figure 2: attributable effects, overall and by race and ethnicity -------
analysis_labels <- c(
  "cog_composite" = "Main: attributable mean difference in the composite (SD units)",
  "low_cog"       = "Secondary: PAF for scoring in the lowest 20% of the composite",
  "cog_composite (no quality flags, adjusted for sample)" =
    "Sensitivity: no TestMyBrain quality flags, adjusted for sample",
  "cog_composite (Wave V home exam subsample)" =
    "Sensitivity: Wave V home exam subsample (measured values)"
)

attributable_estimates <- results |>
  add_labels() |>
  mutate(analysis    = analysis_labels[outcome],
         measure_set = ifelse(outcome %in% c("cog_composite", "low_cog"),
                              measure_set(key), "sensitivity"),
         group       = factor(race_eth, levels = groups)) |>
  arrange(match(outcome, names(analysis_labels)), statistic, stage, label_order, group) |>
  select(outcome, analysis, statistic, measure_set, stage, key,
         risk_factor = label, label_order, group,
         estimate, se, lower_95, upper_95)
write_result(attributable_estimates, "attributable_estimates.csv")

message("Wrote result CSV files to ", out_dir, "/")
