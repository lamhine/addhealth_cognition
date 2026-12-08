# =============================================================================
# 06_gcomp.R -- attributable effects by g-computation
#
# For each risk factor we estimate how much the population's mean cognition
# score would change if nobody had the risk factor:
#
#   attributable mean difference = E[Y] - E[Y with the risk factor set to 0]
#
# in standard-deviation units of the composite, by g-computation:
#   1. fit a survey-weighted regression of cognition on the risk factor and
#      its confounders;
#   2. predict everyone's cognition as observed, and again with the risk
#      factor set to 0 ("unexposed") for everyone;
#   3. take the difference between the two weighted averages.
# For the binary outcome (score in the lowest 20%) the same steps give a population
# attributable fraction: (P(low) - P(low if unexposed)) / P(low).
#
# Standard errors: bootstrap replicate weights that respect the survey design
# (clusters within strata), `n_bootstrap` replicates per imputed data set.
# Imputations are combined with Rubin's rules.
#
# Confounders differ by risk factor (see the plan document):
#   ACEs         -> baseline confounders only. AHPVT is NOT included in the
#                   primary model because ACEs before Wave I can affect it;
#                   a sensitivity model adds it.
#   education    -> baseline + ACE count + AHPVT
#   Wave V ones  -> baseline + ACE count + AHPVT + education
#
# Creates: `results`, one row per analysis.
# =============================================================================

library(dplyr)
library(survey)

baseline <- c("age_w6", "male", "race_eth", "parent_college", "log_income")
baseline <- setdiff(baseline, all_missing)   # see 05_impute.R

# --- The list of analyses ----------------------------------------------------
analyses_main <- bind_rows(
  tibble(label = "ACEs 4+",            exposure = list("ace_4plus"), confounders = list(baseline)),
  tibble(label = "ACE count (per ACE)", exposure = list("ace_count"), confounders = list(baseline)),
  tibble(label = "ACEs 4+, adjusted for AHPVT",    exposure = list("ace_4plus"), confounders = list(c(baseline, "ahpvt"))),
  tibble(label = "ACE count, adjusted for AHPVT",  exposure = list("ace_count"), confounders = list(c(baseline, "ahpvt"))),
  tibble(label = "Less education",     exposure = list("less_educ"), confounders = list(c(baseline, "ace_count", "ahpvt"))),
  tibble(label = midlife_factors,      exposure = as.list(midlife_factors),
         confounders = list(c(baseline, "ace_count", "ahpvt", "less_educ"))),
  tibble(label = c("Social isolation, Wave VI", "Loneliness, Wave VI"),
         exposure = as.list(isolation_sensitivity),
         confounders = list(c(baseline, "ace_count", "ahpvt", "less_educ"))),
  tibble(label = "All midlife factors and education together",
         exposure = list(c("less_educ", midlife_factors)),
         confounders = list(c(baseline, "ace_count", "ahpvt")))
)

# --- One g-computation estimate for one set of weights -----------------------
# w           weights (the survey weight, or one bootstrap replicate of it)
# data        one imputed data set
# exposure    name(s) of the risk factor(s) to set to 0
# confounders names of the adjustment variables
# outcome     "cog_composite" (continuous) or "low_cog" (binary)
gcomp_estimate <- function(w, data, exposure, confounders, outcome) {
  # Rescale the weights to average 1. Estimates do not change, but the
  # logistic model fails to converge with Add Health weights in the thousands.
  w <- w / mean(w)
  model_formula <- reformulate(c(exposure, confounders), response = outcome)

  if (outcome == "low_cog") {
    fit <- glm(model_formula, data = data, weights = w, family = quasibinomial())
  } else {
    fit <- lm(model_formula, data = data, weights = w)
  }

  # Step 2: predictions as observed, and with the exposure(s) set to 0
  data_unexposed <- data
  data_unexposed[exposure] <- 0
  pred_observed  <- predict(fit, newdata = data,           type = "response")
  pred_unexposed <- predict(fit, newdata = data_unexposed, type = "response")

  # Step 3: weighted population averages and their difference
  mean_observed  <- weighted.mean(pred_observed,  w)
  mean_unexposed <- weighted.mean(pred_unexposed, w)

  attributable <- if (outcome == "low_cog") {
    (mean_observed - mean_unexposed) / mean_observed     # PAF
  } else {
    mean_observed - mean_unexposed                       # mean difference
  }

  # Also return the regression coefficient for a single exposure: the
  # adjusted difference between exposed and unexposed (or per ACE).
  # For the joint analysis there is no single coefficient; 0 is a placeholder
  # and that row is dropped from the results below.
  coefficient <- if (length(exposure) == 1) coef(fit)[[exposure]] else 0
  c(attributable = attributable, coefficient = coefficient)
}

# --- Rubin's rules -----------------------------------------------------------
# estimates, std_errors: one value per imputed data set
rubin <- function(estimates, std_errors) {
  m <- length(estimates)
  within  <- mean(std_errors^2)
  between <- var(estimates)
  total   <- within + (1 + 1 / m) * between
  c(estimate = mean(estimates), se = sqrt(total))
}

# --- Run everything ------------------------------------------------------------
run_analyses <- function(outcome, keep = function(d) d$has_all_four,
                         extra_confounders = NULL, analyses = analyses_main) {
  per_imputation <- list()

  for (i in seq_along(imputed)) {
    message("  ", outcome, ": imputation ", i, " of ", length(imputed))
    set.seed(seed + i)
    design <- svydesign(ids = ~cluster, strata = ~strata, weights = ~weight,
                        nest = TRUE, data = imputed[[i]])
    boot_design <- as.svrepdesign(design, type = "bootstrap",
                                  replicates = n_bootstrap)
    boot_design <- subset(boot_design, keep(boot_design$variables))

    for (a in seq_len(nrow(analyses))) {
      res <- withReplicates(
        boot_design,
        theta = function(w, data) {
          gcomp_estimate(w, data,
                         exposure    = analyses$exposure[[a]],
                         confounders = c(analyses$confounders[[a]], extra_confounders),
                         outcome     = outcome)
        }
      )
      per_imputation[[length(per_imputation) + 1]] <- tibble(
        analysis    = analyses$label[a],
        imputation  = i,
        statistic   = c("attributable", "coefficient"),
        estimate    = as.numeric(coef(res)),
        se          = as.numeric(SE(res))
      )
    }
  }

  joint_labels <- analyses$label[lengths(analyses$exposure) > 1]

  bind_rows(per_imputation) |>
    filter(!(analysis %in% joint_labels & statistic == "coefficient")) |>
    group_by(analysis, statistic) |>
    summarise(
      pooled_estimate = rubin(estimate, se)[["estimate"]],
      pooled_se       = rubin(estimate, se)[["se"]],
      .groups  = "drop"
    ) |>
    rename(estimate = pooled_estimate, se = pooled_se) |>
    mutate(lower_95 = estimate - 1.96 * se,
           upper_95 = estimate + 1.96 * se,
           outcome  = outcome)
}

message("Main analysis: attributable mean difference in the composite")
results_main <- run_analyses("cog_composite")

message("Secondary analysis: PAF for scoring in the lowest 20%")
results_low  <- run_analyses("low_cog")

message("Sensitivity: drop anyone with a TestMyBrain quality flag, adjust for sample")
results_qc   <- run_analyses("cog_composite",
                             keep = function(d) d$has_all_four & d$any_quality_flag %in% 0,
                             extra_confounders = "sample_w6") |>
  mutate(outcome = "cog_composite (no quality flags, adjusted for sample)")

message("Sensitivity: measured BP, BMI, LDL and diabetes, Wave V home exam subsample")
# The exam measures are not imputed, so this uses exam participants with all
# four measured. TODO in the SRW: swap in the Wave V biomarker weight if
# Add Health provides one for the home exam subsample.
analyses_exam <- tibble(
  label       = c("Hypertension (measured)", "Obesity (measured)",
                  "High LDL > 116 mg/dL (measured)", "Diabetes (measured)"),
  exposure    = as.list(exam_measures),
  confounders = list(c(baseline, "ace_count", "ahpvt", "less_educ"))
)
results_exam <- run_analyses("cog_composite",
                             keep = function(d) d$has_all_four & d$in_exam == 1 &
                               complete.cases(d[exam_measures]),
                             analyses = analyses_exam) |>
  mutate(outcome = "cog_composite (Wave V home exam subsample)")

results <- bind_rows(results_main, results_low, results_qc, results_exam)
