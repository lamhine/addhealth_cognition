# =============================================================================
# 04_build_risk_factors.R -- confounders and Lancet Commission risk factors
#
# Life stages used here (Add Health's own windows):
#   childhood          ACEs, parent education and income (Wave I, retrospective)
#   adolescence        Picture Vocabulary Test, AHPVT (Wave I, ages 12-19)
#   early adulthood    education and the "midlife" Lancet factors (Wave IV, ages 24-32)
#   midlife            social isolation (Wave V, ages 33-43; Wave VI as sensitivity)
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
    male   = as.numeric(BIO_SEX4 == 1),
    age_w6 = wave6_year - clean(H6OD1Y),   # approximate; see config.R

    # Race and ethnicity from Wave I self-report. Respondents could mark more
    # than one race; two or more = Multiracial. AIAN and "other" are combined
    # because of small cells.
    hispanic = case_when(H1GI4 == 1 ~ 1, H1GI4 == 0 ~ 0),
    n_races  = (H1GI6A == 1) + (H1GI6B == 1) + (H1GI6C == 1) +
               (H1GI6D == 1) + (H1GI6E == 1),
    race_eth = case_when(
      hispanic == 1                 ~ "Hispanic",
      n_races >= 2                  ~ "NH Multiracial",
      H1GI6A == 1                   ~ "NH White",
      H1GI6B == 1                   ~ "NH Black",
      H1GI6D == 1                   ~ "NH Asian",
      H1GI6C == 1 | H1GI6E == 1     ~ "NH AIAN or other"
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

    # --- Early-life Lancet factor: less education (Wave IV) ----------------
    # High school or less (H4ED2 codes 1-3)
    less_educ = case_when(H4ED2 %in% 1:3 ~ 1, H4ED2 %in% 4:13 ~ 0),

    # --- "Midlife" Lancet factors (Wave IV, ages 24-32) --------------------
    # Hypertension: measured stage 1 or 2 (H4BPCLS 3-4) OR ever told by a doctor
    hypertension = any_yes(
      case_when(H4BPCLS %in% 3:4 ~ 1, H4BPCLS %in% 1:2 ~ 0),
      clean(H4ID5C, missing = c(6, 8))
    ),

    # Obesity: measured BMI 30 or more (H4BMICLS 4-6)
    obesity = case_when(H4BMICLS %in% 4:6 ~ 1, H4BMICLS %in% 1:3 ~ 0),

    # High LDL: top three deciles. Wave IV lipids are released as deciles only,
    # so this is a relative cutpoint, not the clinical 130 mg/dL.
    high_ldl = case_when(LDL %in% 8:10 ~ 1, LDL %in% 1:7 ~ 0),

    # Diabetes: HbA1c 6.5% or more (C_HBA1C = 3) OR ever told by a doctor
    diabetes = any_yes(
      case_when(C_HBA1C == 3 ~ 1, C_HBA1C %in% 1:2 ~ 0),
      clean(H4ID5D, missing = c(6, 8))
    ),

    # Current smoking: smoked on 1 or more of the past 30 days (H4TO5).
    # Never smoked a whole cigarette (H4TO1 = 0) or legitimate skip (97)
    # counts as not exposed.
    smoking = case_when(
      H4TO5 >= 1 & H4TO5 <= 30   ~ 1,
      H4TO5 == 0 | H4TO5 == 97   ~ 0,
      H4TO1 == 0                 ~ 0
    ),

    # Excessive alcohol: more than 12 US drinks a week. The Commission's
    # cutoff is >21 UK units a week, which it equates to >12 US drinks
    # (168 g of ethanol; Lancet 2024 summary and p 589).
    # Drinking days per week from the frequency categories in H4TO35:
    drink_days_per_week = case_when(
      H4TO35 %in% c(0, 97) ~ 0,
      H4TO35 == 1 ~ 1.5 / 52,       # 1-2 days in the past year
      H4TO35 == 2 ~ 7.5 / 52,       # once a month or less (3-12 days)
      H4TO35 == 3 ~ 2.5 * 12 / 52,  # 2-3 days a month
      H4TO35 == 4 ~ 1.5,            # 1-2 days a week
      H4TO35 == 5 ~ 4,              # 3-5 days a week
      H4TO35 == 6 ~ 6.5             # every day or almost every day
    ),
    drinks_per_day = case_when(H4TO36 >= 1 & H4TO36 <= 18 ~ H4TO36,
                               H4TO36 == 97 ~ 0),
    heavy_alcohol  = as.numeric(drink_days_per_week * drinks_per_day > 12),

    # Depression: CES-D 10 score of 10 or more. Items H4MH18-H4MH27 scored 0-3;
    # positively worded items (20, 24, 25) are reversed.
    cesd = clean(H4MH18, c(6, 8)) + clean(H4MH19, c(6, 8)) +
           (3 - clean(H4MH20, c(6, 8))) + clean(H4MH21, c(6, 8)) +
           clean(H4MH22, c(6, 8)) + clean(H4MH23, c(6, 8)) +
           (3 - clean(H4MH24, c(6, 8))) + (3 - clean(H4MH25, c(6, 8))) +
           clean(H4MH26, c(6, 8)) + clean(H4MH27, c(6, 8)),
    depression = as.numeric(cesd >= 10),

    # Physical inactivity: fewer than 5 bouts of activity in the past 7 days,
    # summed over H4DA2-H4DA8 (each item 0 to 7+).
    activity_bouts = clean(H4DA2, c(96, 98)) + clean(H4DA3, c(96, 98)) +
                     clean(H4DA4, c(96, 98)) + clean(H4DA5, c(96, 98)) +
                     clean(H4DA6, c(96, 98)) + clean(H4DA7, c(96, 98)) +
                     clean(H4DA8, c(96, 98)),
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

    # --- Reported descriptively only (rare at these ages) ------------------
    hearing_trouble = case_when(H4ID17 %in% 4:6 ~ 1, H4ID17 %in% 1:3 ~ 0),
    vision_loss     = any_yes(
      case_when(H4ID15 %in% 4:5 ~ 1, H4ID15 %in% c(1:3, 7) ~ 0),
      case_when(H4ID13 %in% 3:4 ~ 1, H4ID13 == 2 ~ 0)
    ),
    head_injury     = case_when(H5DA3A == 1 ~ 1, H5DA3A == 0 ~ 0)
  ) |>
  select(-hispanic, -n_races, -drink_days_per_week, -drinks_per_day,
         -cesd, -activity_bouts)

# Lists used by the later scripts
midlife_factors <- c("hypertension", "obesity", "high_ldl", "diabetes",
                     "smoking", "heavy_alcohol", "depression", "inactive",
                     "isolated")
descriptive_only <- c("hearing_trouble", "vision_loss", "head_injury")
isolation_sensitivity <- c("isolated_w6", "lonely_w6")

message("Risk factors built. Percent missing:")
print(round(100 * colMeans(is.na(risk[c("less_educ", midlife_factors)])), 1))
