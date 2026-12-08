# =============================================================================
# 00_labels.R -- readable labels and life-course stages for tables and plots
#
# One row per risk factor (or analysis). `key` is the name used in the code;
# `label` and `stage` are what appear in the output files.
# Every label has the same form:  Risk factor (how it is measured)
# Every stage (panel) has the same form:  What (Add Health wave, ages)
# =============================================================================

library(tibble)

stage_order <- c(
  "All risk factors together (ACEs, education, midlife risk factors)",
  "Adverse childhood experiences (Waves I, III and IV)",
  "Education (Wave V, ages 33-43)",
  "Midlife risk factors (Wave V, ages 33-43)",
  "Midlife risk factors, measured (Wave V home exam, ages 33-43)",
  "Sensitivity: Wave VI measures (ages 39-51)"
)

variable_labels <- tribble(
  ~key,                ~label,                                                        ~stage,
  "all_factors",       "Pooled",                                                       stage_order[1],
  "ace_4plus",         "ACEs (4 or more of 10)",                                     stage_order[2],
  "ace_count",         "ACEs (count, 0-10)",                                         stage_order[2],
  "ace_4plus_ahpvt",   "ACEs (4 or more of 10), adjusted for adolescent vocabulary",  stage_order[2],
  "ace_count_ahpvt",   "ACEs (count, 0-10), adjusted for adolescent vocabulary",      stage_order[2],
  "less_educ",         "Less education (high school diploma, GED or less)",          stage_order[3],
  "hypertension",      "Hypertension (self-reported diagnosis)",                     stage_order[4],
  "obesity",           "Obesity (BMI 30 or more, self-reported height and weight)",  stage_order[4],
  "high_ldl",          "High cholesterol (self-reported diagnosis)",                 stage_order[4],
  "diabetes",          "Diabetes (self-reported diagnosis)",                         stage_order[4],
  "smoking",           "Smoking (any cigarettes in the past 30 days)",               stage_order[4],
  "heavy_alcohol",     "Excessive alcohol (more than 12 US drinks a week)",          stage_order[4],
  "depression",        "Depressive symptoms (CES-D-5 score 5 or more)",              stage_order[4],
  "inactive",          "Physical inactivity (fewer than 5 activity bouts a week)",   stage_order[4],
  "isolated",          "Social isolation (2 or more of 3 indicators)",               stage_order[4],
  "head_injury",       "Head injury (ever, with loss of consciousness)",             stage_order[4],
  "hypertension_exam", "Hypertension (measured BP, medication or diagnosis)",        stage_order[5],
  "obesity_exam",      "Obesity (measured BMI 30 or more)",                          stage_order[5],
  "high_ldl_exam",     "High LDL cholesterol (measured, above 116 mg/dL)",           stage_order[5],
  "diabetes_exam",     "Diabetes (HbA1c, glucose, medication or diagnosis)",         stage_order[5],
  "isolated_w6",       "Social isolation (2 or more of 3 indicators)",               stage_order[6],
  "lonely_w6",         "Loneliness (feels isolated often)",                          stage_order[6]
)

# Add readable `label` and `stage` columns to a results table that has `key`.
# `label_order` keeps the order of the table above.
add_labels <- function(d) {
  d |>
    left_join(variable_labels |> mutate(label_order = row_number()), by = "key") |>
    mutate(stage = factor(stage, levels = stage_order))
}
