# =============================================================================
# 04_build_risk_factors.R -- confounders and Lancet Commission risk factors
#
# Life stages used here (Add Health's own windows):
#   childhood          ACEs, parent education and income (Wave I, retrospective)
#   adolescence        Picture Vocabulary Test, AHPVT (Wave I, ages 12-19)
#   adulthood          education attained by Wave V
#   midlife            the Lancet "midlife" factors and social isolation
#                      (Wave V, ages 33-43, 5-7 years before the outcome)
#   outcome            TestMyBrain composite (Wave VI, ages 39-51)
#
# All risk factors are coded 1 = exposed (the "bad" level), 0 = not exposed.
# Creates: `risk`, one row per AID.
# =============================================================================

library(dplyr)

risk <- raw |>
  transmute(
    AID,

    # --- Survey design ------------------------------------------------------
    weight  = .data[[weight_var]],
    cluster = .data[[cluster_var]],
    strata  = .data[[strata_var]],

    # --- Demographics -------------------------------------------------------
    # Sex (Wave IV); categories in alphabetical order, Female first
    sex    = factor(case_when(BIO_SEX4 == 2 ~ "Female", BIO_SEX4 == 1 ~ "Male"),
                    levels = c("Female", "Male")),
    age_w6 = wave6_year - clean(H6OD1Y),   # approximate; see config.R

    # Race and ethnicity from Wave I self-report (groups are kept in
    # alphabetical order everywhere; Hispanic is the first level). Respondents could mark more
    # than one race; two or more = Multiracial. AIAN and "other" are combined
    # because of small cells.
    hispanic = case_when(H1GI4 == 1 ~ 1, H1GI4 == 0 ~ 0),
    n_races  = (H1GI6A == 1) + (H1GI6B == 1) + (H1GI6C == 1) +
               (H1GI6D == 1) + (H1GI6E == 1),
    race_eth = case_when(
      hispanic == 1                 ~ "Hispanic",
      n_races >= 2                  ~ "Non-Hispanic Multiracial",
      H1GI6A == 1                   ~ "Non-Hispanic White",
      H1GI6B == 1                   ~ "Non-Hispanic Black",
      H1GI6D == 1                   ~ "Non-Hispanic Asian",
      H1GI6C == 1 | H1GI6E == 1     ~ "Non-Hispanic AIAN or other race"
    ),

    # --- Childhood socioeconomic position (Wave I) -------------------------
    # Parent has a college degree or more: parent questionnaire (PA12), or the
    # adolescent's report of the resident mother (H1RM1) if PA12 is missing.
    parent_college = case_when(
      PA12  %in% 8:9          ~ 1,
      PA12  %in% c(1:7, 10)   ~ 0,
      H1RM1 %in% 8:9          ~ 1,
      H1RM1 %in% c(1:7, 10)   ~ 0
    ),
    # Household income in $1000s, log-transformed
    log_income = log1p(clean(PA55, missing = c(9996, 9998))),

    # --- Adolescent cognition (Wave I) -------------------------------------
    ahpvt = ifelse(AH_PVT >= 13 & AH_PVT <= 146, AH_PVT, NA),

    # --- Early-life Lancet factor: less education (Wave V) -----------------
    # High school diploma, GED or less (H5OD11 codes 1-4)
    less_educ = case_when(H5OD11 %in% 1:4 ~ 1, H5OD11 %in% 5:16 ~ 0),

    # --- Midlife Lancet factors (Wave V survey, ages 33-43) -----------------
    # Self-report, so the whole Wave V sample is used. Measured versions from
    # the Wave V home exam are a sensitivity analysis (further below).

    # Hypertension: ever told by a doctor you have high blood pressure (H5ID6C)
    hypertension = case_when(H5ID6C == 1 ~ 1, H5ID6C == 0 ~ 0),

    # Obesity: BMI 30 or more from self-reported height and weight
    height_in = clean(H5ID2F, c(96, 98)) * 12 + clean(H5ID2I, c(96, 98)),
    weight_lb = ifelse(H5ID3 >= 85 & H5ID3 <= 740, H5ID3, NA),
    obesity   = as.numeric(703 * weight_lb / height_in^2 >= 30),

    # High cholesterol: ever told by a doctor you have high cholesterol,
    # lipids or triglycerides (H5ID6B). Note it includes triglycerides.
    high_ldl = case_when(H5ID6B == 1 ~ 1, H5ID6B == 0 ~ 0),

    # Diabetes: ever told by a doctor you have diabetes (H5ID6D)
    diabetes = case_when(H5ID6D == 1 ~ 1, H5ID6D == 0 ~ 0),

    # Current smoking: smoked cigarettes on 1 or more of the past 30 days (H5TO2)
    smoking = case_when(H5TO2 >= 1 & H5TO2 <= 30 ~ 1, H5TO2 == 0 ~ 0),

    # Excessive alcohol: more than 12 US drinks a week. The Commission's
    # cutoff is >21 UK units a week, which it equates to >12 US drinks
    # (168 g of ethanol; Lancet 2024 p 589).
    # Drinking days per week from the past-12-month categories in H5TO12:
    drink_days_per_week = case_when(
      H5TO12 %in% c(0, 97) ~ 0,     # none, or never drank (H5TO11 = 0)
      H5TO12 == 1 ~ 1.5 / 52,       # 1-2 days in the past year
      H5TO12 == 2 ~ 7.5 / 52,       # once a month or less (3-12 days)
      H5TO12 == 3 ~ 2.5 * 12 / 52,  # 2-3 days a month
      H5TO12 == 4 ~ 1.5,            # 1-2 days a week
      H5TO12 == 5 ~ 4,              # 3-5 days a week
      H5TO12 == 6 ~ 6.5             # every day or almost every day
    ),
    # Usual drinks per drinking day (H5TO14); 997 = skipped, no drinking
    drinks_per_day = case_when(H5TO14 >= 0 & H5TO14 <= 90 ~ H5TO14,
                               H5TO14 == 997 ~ 0),
    heavy_alcohol  = as.numeric(drink_days_per_week * drinks_per_day > 12),

    # Depression: Wave V has 5 CES-D items (H5SS0A-E), each scored 0-3
    # (codes 1-4 minus 1); "happy" (H5SS0C) is reversed. Score range 0-15.
    # Cutoff 5 or more, as used for this Wave V scale by Graham & Fenelon
    # (2023, J Health Soc Behav, doi 10.1177/00221465221143768). Add Health's own documentation
    # (Dennis et al. 2026 user guide) reports the score only as continuous.
    cesd5 = (clean(H5SS0A) - 1) + (clean(H5SS0B) - 1) + (4 - clean(H5SS0C)) +
            (clean(H5SS0D) - 1) + (clean(H5SS0E) - 1),
    depression = as.numeric(cesd5 >= 5),

    # Physical inactivity: fewer than 5 bouts of activity in the past 7 days,
    # summed over H5ID24-H5ID29 (each item 0 to 7+; same items as Wave IV).
    activity_bouts = clean(H5ID24) + clean(H5ID25) + clean(H5ID26) +
                     clean(H5ID27) + clean(H5ID28) + clean(H5ID29),
    inactive = as.numeric(activity_bouts < 5),

    # Social isolation, Wave V (primary; ages 33-43, before the Wave VI
    # cognitive tests). Adapted from the Steptoe social isolation index:
    # one point for each of
    #   - gets together socially less than once a month (H5SS1 = 1-4)
    #   - hardly ever gets together with neighbors      (H5SS2 = 1)
    #   - 2 or fewer close friends                      (H5SS6 = 1-2)
    # and "isolated" = 2 or more points.
    isolated = isolation_score(
      low_gatherings = case_when(H5SS1 %in% 1:4 ~ 1, H5SS1 %in% 5:7 ~ 0),
      low_neighbors  = case_when(H5SS2 == 1 ~ 1, H5SS2 %in% 2:5 ~ 0),
      few_friends    = case_when(H5SS6 %in% 1:2 ~ 1, H5SS6 %in% 3:5 ~ 0)
    ),

    # Same index from the same questions at Wave VI (sensitivity analysis).
    # Measured at the same interview as cognition, so reverse causation is
    # possible.
    isolated_w6 = isolation_score(
      low_gatherings = case_when(H6CC1 %in% 1:4 ~ 1, H6CC1 %in% 5:7 ~ 0),
      low_neighbors  = case_when(H6CC2 == 1 ~ 1, H6CC2 %in% 2:5 ~ 0),
      few_friends    = case_when(H6CC9 %in% 1:2 ~ 1, H6CC9 %in% 3:5 ~ 0)
    ),

    # Loneliness (feeling isolated), Wave VI: "often" (H6CC12C = 3).
    # The Commission treats loneliness as related to but distinct from
    # social isolation, so this is a separate sensitivity analysis.
    lonely_w6 = case_when(H6CC12C == 3 ~ 1, H6CC12C %in% 1:2 ~ 0),

    # --- Reported descriptively only --------------------------------------
    head_injury     = case_when(H5DA3A == 1 ~ 1, H5DA3A == 0 ~ 0),

    # --- Measured in the Wave V home exam (sensitivity analysis) ----------
    # About 5,400 respondents. Not imputed; analysed in the exam subsample only.
    in_exam            = as.numeric(!is.na(H5HTENJC)),
    hypertension_exam  = case_when(H5HTENJC == 1 ~ 1, H5HTENJC == 0 ~ 0),  # measured BP, meds, diagnosis
    obesity_exam       = case_when(H5BMI >= 30 & H5BMI < 9000 ~ 1, H5BMI < 30 ~ 0),
    high_ldl_exam      = case_when(H5LDL > 116 ~ 1, H5LDL <= 116 ~ 0),   # Lancet: > 3 mmol/L
    diabetes_exam      = case_when(H5DIABJC == 1 ~ 1, H5DIABJC == 0 ~ 0)  # HbA1c, glucose, meds, diagnosis
  ) |>
  select(-hispanic, -n_races, -drink_days_per_week, -drinks_per_day,
         -cesd5, -activity_bouts, -height_in, -weight_lb)

# Lists used by the later scripts
midlife_factors <- c("hypertension", "obesity", "high_ldl", "diabetes",
                     "smoking", "heavy_alcohol", "depression", "inactive",
                     "isolated")
descriptive_only <- c("head_injury")
isolation_sensitivity <- c("isolated_w6", "lonely_w6")
exam_measures <- c("hypertension_exam", "obesity_exam", "high_ldl_exam", "diabetes_exam")

message("Risk factors built. Percent missing:")
print(round(100 * colMeans(is.na(risk[c("less_educ", midlife_factors)])), 1))
