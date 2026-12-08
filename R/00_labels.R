# =============================================================================
# 00_labels.R -- readable labels and life-course stages for tables and plots
#
# One row per risk factor (or analysis). `key` is the name used in the code;
# `label` and `stage` are what appear in the output files.
# =============================================================================

library(tibble)

stage_order <- c("Childhood",
                 "Early life",
                 "Midlife (Wave V, ages 33-43)",
                 "Midlife, measured (Wave V home exam)",
                 "Sensitivity: Wave VI (ages 39-51)",
                 "All factors together")

variable_labels <- tribble(
  ~key,                 ~label,                                         ~stage,
  "ace_4plus",          "4 or more ACEs",                               "Childhood",
  "ace_count",          "ACE count (continuous)",                        "Childhood",
  "ace_4plus_ahpvt",    "4 or more ACEs, adjusted for AHPVT",           "Childhood",
  "ace_count_ahpvt",    "ACE count, adjusted for AHPVT",                "Childhood",
  "less_educ",          "High school diploma, GED or less",             "Early life",
  "hypertension",       "Hypertension (self-reported diagnosis)",       "Midlife (Wave V, ages 33-43)",
  "obesity",            "Obesity (BMI 30 or more, self-reported)",      "Midlife (Wave V, ages 33-43)",
  "high_ldl",           "High cholesterol (self-reported diagnosis)",   "Midlife (Wave V, ages 33-43)",
  "diabetes",           "Diabetes (self-reported diagnosis)",           "Midlife (Wave V, ages 33-43)",
  "smoking",            "Current smoking",                              "Midlife (Wave V, ages 33-43)",
  "heavy_alcohol",      "More than 12 drinks a week",                   "Midlife (Wave V, ages 33-43)",
  "depression",         "Elevated depressive symptoms (CES-D-5)",       "Midlife (Wave V, ages 33-43)",
  "inactive",           "Physical inactivity",                          "Midlife (Wave V, ages 33-43)",
  "isolated",           "Social isolation",                             "Midlife (Wave V, ages 33-43)",
  "head_injury",        "Head injury",                                  "Midlife (Wave V, ages 33-43)",
  "hypertension_exam",  "Hypertension (measured)",                      "Midlife, measured (Wave V home exam)",
  "obesity_exam",       "Obesity (measured BMI)",                       "Midlife, measured (Wave V home exam)",
  "high_ldl_exam",      "LDL above 116 mg/dL (measured)",               "Midlife, measured (Wave V home exam)",
  "diabetes_exam",      "Diabetes (measured)",                          "Midlife, measured (Wave V home exam)",
  "isolated_w6",        "Social isolation, Wave VI",                    "Sensitivity: Wave VI (ages 39-51)",
  "lonely_w6",          "Often feels isolated (loneliness), Wave VI",   "Sensitivity: Wave VI (ages 39-51)",
  "all_factors",        "Education and all midlife factors together",   "All factors together"
)

# Add readable `label` and `stage` columns to a results table that has `key`
add_labels <- function(d) {
  d |>
    left_join(variable_labels, by = "key") |>
    mutate(stage = factor(stage, levels = stage_order))
}
