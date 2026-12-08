# =============================================================================
# 03_build_cognition.R -- Wave VI TestMyBrain composite (the outcome)
#
# Follows Stebbins et al. (2026), J Gerontol B 81(S2): gbag159:
#   * four tests: Verbal Paired Associates (VPA), Digit Symbol Matching (DSM),
#     Gradual-Onset Continuous Performance Test (GCPT), Backward Digit Span (BDS)
#   * DSM median reaction time is reverse-coded so higher = better
#   * each test is standardized to mean 0, SD 1
#   * composite = mean of the four standardized scores, only for people with
#     all four tests
# Scores used (primary scores in the Add Health TestMyBrain user guide):
#   C6VPA2 accuracy, C6DSM4 median reaction time, C6GCPT5 d-prime, C6BDS2 span.
#
# Creates: `cognition`, one row per AID.
# =============================================================================

library(dplyr)

tmb_missing <- c(-9985, -9996, -9997)   # technical difficulty, refused, skip

standardize <- function(x) (x - mean(x, na.rm = TRUE)) / sd(x, na.rm = TRUE)

cognition <- raw |>
  transmute(
    AID,
    sample_w6 = SAMPLE,                       # 1 = web, 2 = in person
    vpa  = clean(C6VPA2,  tmb_missing),
    dsm  = clean(C6DSM4,  tmb_missing) * -1,  # reverse: faster = better
    gcpt = clean(C6GCPT5, tmb_missing),
    bds  = clean(C6BDS2,  tmb_missing),
    # quality flags (used only in a sensitivity analysis)
    any_quality_flag = any_yes(
      clean(C6VPAQ4,  tmb_missing), clean(C6DSMQ6, tmb_missing),
      clean(C6GCPTQ9, tmb_missing), clean(C6BDSQ4, tmb_missing)
    )
  ) |>
  mutate(
    has_all_four = !is.na(vpa) & !is.na(dsm) & !is.na(gcpt) & !is.na(bds),
    # standardize among people with all four tests
    across(c(vpa, dsm, gcpt, bds),
           ~ ifelse(has_all_four, standardize(ifelse(has_all_four, .x, NA)), NA),
           .names = "z_{.col}"),
    cog_composite = (z_vpa + z_dsm + z_gcpt + z_bds) / 4
  )

# Indicator for scoring in the lowest 20% of the composite (secondary, PAF-style analysis)
cutoff <- quantile(cognition$cog_composite, low_cog_cutoff, na.rm = TRUE)
cognition$low_cog <- as.numeric(cognition$cog_composite <= cutoff)

message("Composite available for ", sum(cognition$has_all_four),
        " respondents (all four TestMyBrain tests).")
