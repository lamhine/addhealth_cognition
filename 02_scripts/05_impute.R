# =============================================================================
# 05_impute.R -- multiple imputation of missing covariates and exposures
#
# Who is included: respondents with a positive Wave I-IV-V-VI longitudinal
# weight (they took part in all four waves) and non-missing cluster and strata. The outcome (TestMyBrain
# composite) is used to help impute other variables but is never imputed
# itself; people without it are dropped in 06_gcomp.R.
#
# Method: chained equations (mice), predictive mean matching for every
# variable, `n_imputations` data sets (config.R). The ACE count is summed
# AFTER imputing the ten components, as in Lam-Hine et al. (2023).
#
# Creates: `imputed`, a list of `n_imputations` complete data frames.
# =============================================================================

library(dplyr)
library(mice)

analysis_data <- risk |>
  left_join(aces, by = "AID") |>
  left_join(cognition |> select(AID, cog_composite, low_cog, has_all_four,
                                any_quality_flag, sample_w6,
                                z_vpa, z_dsm, z_gcpt, z_bds),
            by = "AID") |>
  filter(!is.na(weight), weight > 0,              # took part in Waves I, IV, V, VI
         !is.na(cluster), !is.na(strata)) |>      # design variables needed for SEs
  # Social identity categories are always in alphabetical order
  mutate(race_eth = factor(race_eth, levels = sort(unique(na.omit(race_eth)))))

message("Imputation sample: ", nrow(analysis_data), " respondents, of whom ",
        sum(analysis_data$has_all_four), " have the outcome.")

# A variable with no observed values cannot be imputed or adjusted for. This
# should never happen with the real data; it can happen with the synthetic
# data (e.g. household income, PA55). Drop it with a warning.
all_missing <- names(analysis_data)[colSums(!is.na(analysis_data)) == 0]
if (length(all_missing) > 0) {
  warning("No observed values, dropped from the analysis: ",
          paste(all_missing, collapse = ", "))
  analysis_data <- analysis_data |> select(-all_of(all_missing))
}

# Columns that are carried along but not imputed and not used as predictors
not_imputed <- c("AID", "weight", "cluster", "strata", "has_all_four",
                 "any_quality_flag", "sample_w6", "cog_composite", "low_cog",
                 "z_vpa", "z_dsm", "z_gcpt", "z_bds",   # single tests (description only)
                 "in_exam", exam_measures)   # home exam: subsample only

# Set up mice: start from its defaults, then switch off the columns above
setup <- mice(analysis_data, maxit = 0, printFlag = FALSE)
method <- setup$method
method[method != ""] <- "pmm"
method[not_imputed] <- ""
method["race_eth"] <- ifelse(any(is.na(analysis_data$race_eth)), "polyreg", "")
method["sex"]      <- ifelse(any(is.na(analysis_data$sex)), "logreg", "")

predictors <- setup$predictorMatrix
predictors[, setdiff(not_imputed, "cog_composite")] <- 0   # outcome IS a predictor
predictors[not_imputed, ] <- 0

mice_out <- mice(analysis_data, m = n_imputations, method = method,
                 predictorMatrix = predictors, seed = seed, printFlag = FALSE)

# Turn the mice object into a plain list of complete data frames and add the
# ACE count and the 4+ indicator to each one.
imputed <- lapply(seq_len(n_imputations), function(i) {
  complete(mice_out, i) |>
    mutate(
      ace_count = ace_emotional_abuse + ace_physical_abuse + ace_sexual_abuse +
                  ace_emotional_neglect + ace_physical_neglect +
                  ace_parent_divorce + ace_mother_violence +
                  ace_substance_abuse + ace_mental_illness + ace_incarceration,
      ace_4plus = as.numeric(ace_count >= 4)
    )
})

message("Finished ", n_imputations, " imputations.")
