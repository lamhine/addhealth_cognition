# =============================================================================
# 02_build_aces.R -- adverse childhood experiences (ACEs)
#
# Ten binary components following Lam-Hine et al. (2023), SSM - Population
# Health 24:101524, Appendix B. 1 = exposed, 0 = not exposed, NA = missing.
# Missing components are multiply imputed in 05_impute.R, and the 0-10 count
# is summed AFTER imputation, as in the 2023 paper.
#
# One change from the published appendix: household mental illness is coded
# 1 when a parent is NOT happy or a family member attempted suicide (the
# appendix printed the reverse; confirmed with T. Lam-Hine, 2026-12-07).
#
# Creates: `aces`, one row per AID.
# =============================================================================

library(dplyr)

aces <- raw |>
  transmute(
    AID,

    # 1. Emotional abuse (Wave IV): a parent or adult caregiver said things that
    #    hurt your feelings before age 18. Codes 1-5 = 1 to 10+ times, 6 = never.
    ace_emotional_abuse = case_when(
      H4MA1 %in% 1:5 ~ 1,
      H4MA1 == 6     ~ 0
    ),

    # 2. Physical abuse (Wave III): slapped, hit or kicked before 6th grade.
    ace_physical_abuse = case_when(
      H3MA3 %in% 1:5 ~ 1,
      H3MA3 == 6     ~ 0
    ),

    # 3. Sexual abuse (Wave III): touched sexually before 6th grade.
    ace_sexual_abuse = case_when(
      H3MA4 %in% 1:5 ~ 1,
      H3MA4 == 6     ~ 0
    ),

    # 4. Emotional neglect (Wave I): family pays attention to you "not at all",
    #    "very little" or "somewhat" (codes 1-3).
    ace_emotional_neglect = case_when(
      H1PR8 %in% 1:3 ~ 1,
      H1PR8 %in% 4:5 ~ 0
    ),

    # 5. Physical neglect (Wave III): left home alone when an adult should have
    #    been there, OR basic needs not taken care of, before 6th grade.
    ace_physical_neglect = any_yes(
      case_when(H3MA1 %in% 1:5 ~ 1, H3MA1 == 6 ~ 0),
      case_when(H3MA2 %in% 1:5 ~ 1, H3MA2 == 6 ~ 0)
    ),

    # 6. Parental separation or divorce (Wave I parent): any of the parent's
    #    previous relationships ended in separation (1) or divorce (2).
    #    Codes 7 (legitimate skip = no such relationship) count as 0.
    ace_parent_divorce = case_when(
      PA44 %in% 1:2 | PA49 %in% 1:2 | PA54 %in% 1:2 ~ 1,
      PA38 %in% 0:1                                 ~ 0
    ),

    # 7. Mother treated violently (Wave I parent): parent fights or argues with
    #    current partner "a lot" (1). No current partner (7) counts as 0.
    ace_mother_violence = case_when(
      PB20 == 1           ~ 1,
      PB20 %in% c(2:4, 7) ~ 0
    ),

    # 8. Household substance abuse (Wave I): biological father or mother has
    #    alcoholism (parent report), OR illegal drugs easily available at home.
    ace_substance_abuse = any_yes(
      clean(PC49E_2, missing = c(6, 8)),
      clean(PC49E_3, missing = c(6, 8)),
      clean(H1TO52,  missing = c(6, 8, 9))
    ),

    # 9. Household mental illness (Wave I): the parent is not happy (PA20 = 0),
    #    the parent says their partner is not happy (PB16 = 0), or a family
    #    member attempted suicide in the past year (H1SU6 = 1).
    #    PB16 legitimate skip (7, no partner) counts as "not exposed".
    ace_mental_illness = any_yes(
      case_when(PA20 == 0 ~ 1, PA20 == 1 ~ 0),
      case_when(PB16 == 0 ~ 1, PB16 %in% c(1, 7) ~ 0),
      clean(H1SU6, missing = c(6, 8, 9))
    ),

    # 10. Incarceration of a parent (Wave IV): biological mother, biological
    #     father, mother figure or father figure ever spent time in jail or
    #     prison. Legitimate skips (7, e.g. no mother figure) count as 0.
    #     NOTE: these items ask "ever", not "before age 18".
    ace_incarceration = any_yes(
      case_when(H4WP3  == 1 ~ 1, H4WP3  %in% c(0, 7) ~ 0),
      case_when(H4WP9  == 1 ~ 1, H4WP9  %in% c(0, 7) ~ 0),
      case_when(H4WP16 == 1 ~ 1, H4WP16 %in% c(0, 7) ~ 0),
      case_when(H4WP30 == 1 ~ 1, H4WP30 %in% c(0, 7) ~ 0)
    )
  )

ace_components <- grep("^ace_", names(aces), value = TRUE)

message("ACE components built. Percent missing per component:")
print(round(100 * colMeans(is.na(aces[ace_components])), 1))
