# Add Health: dementia risk factors and midlife cognition

Population-attributable effects of the Lancet Commission (2024) dementia risk
factors, with adverse childhood experiences (ACEs) as the primary exposure, on
the Wave VI TestMyBrain cognition composite (ages 39-51).

The code is developed on a **synthetic** Add Health file (made by the separate
`addhealth` repository) and run unchanged on the restricted-use data in the UNC
Secure Research Workspace (SRW). Only `config.R` changes between the two.

## How to run

1. Edit `config.R`: `data_mode`, file paths, and (for testing) small
   `n_imputations` and `n_bootstrap`.
2. In R, from this folder: `source("run_all.R")`.
3. Results are written to `output/` as CSV and PNG.

With 20 imputations and 200 bootstrap replicates, `06_gcomp.R` takes roughly
half an hour. With 2 and 10 the whole pipeline runs in under a minute.

## Scripts

| Script | What it does |
| --- | --- |
| `config.R` | Paths, survey design variables, number of imputations and bootstrap replicates, small-cell threshold |
| `R/00_labels.R` | Readable labels and life-course stage for every risk factor (edit here to change wording in tables and plots) |
| `R/00_helpers.R` | Three small helpers: clean missing codes, "any of these items is yes", suppress small counts |
| `R/01_load_data.R` | Reads the synthetic file, or reads and merges the SRW files on `AID`; keeps the variables used |
| `R/02_build_aces.R` | Ten ACE components (Lam-Hine et al. 2023, Appendix B, with the mental-illness item corrected) |
| `R/03_build_cognition.R` | TestMyBrain composite following Stebbins et al. 2026 |
| `R/04_build_risk_factors.R` | Confounders and the Lancet risk factors (Wave V survey; home-exam measures for a sensitivity analysis) |
| `R/05_impute.R` | Multiple imputation (mice, predictive mean matching); ACE count summed after imputation |
| `R/06_gcomp.R` | G-computation of attributable effects, survey bootstrap SEs, Rubin's rules |
| `R/07_tables.R` | Prevalence by race and ethnicity (small cells suppressed), attributable estimates overall and by race and ethnicity, two figures grouped by life-course stage; mean cognition (composite and each test) and % in the lowest 20% by race and ethnicity |

## What the estimates mean

* **Attributable mean difference** (`statistic = attributable`, outcome
  `cog_composite`): E[Y] minus E[Y if nobody had the risk factor], in SD units
  of the composite. Negative means removing the factor would raise mean
  cognition. For `ACE count`, "nobody had the risk factor" means 0 ACEs.
* **Population attributable fraction** (`statistic = attributable`, outcome
  `low_cog`): share of people scoring in the lowest 20% of the composite that is attributable to the factor.
* **Coefficient**: the adjusted regression coefficient (mean difference for
  `cog_composite`; log-odds for `low_cog`). For the ACE count it is per ACE.

## Race and ethnicity

Every estimate is produced for all participants and separately within each
race and ethnicity group (Wave I self-report: Hispanic; non-Hispanic AIAN or
other race, Asian, Black, Multiracial, White). Social identity groups are
always listed in alphabetical order and no group is treated as the default;
in the models, race and ethnicity and sex are factors with the alphabetically
first level as the baseline. Within a group, race and
ethnicity is dropped from the confounders. An analysis is skipped in a group
where a binary risk factor has fewer than `min_cell` exposed or unexposed
people. The lowest-20% cutoff is set once, for all participants together.
Sensitivity analyses (quality flags, home exam) are for all participants only.
The pooled estimate sets ACEs, less education and every midlife factor to 0
at once, adjusting for baseline confounders and AHPVT.

A full run (20 imputations x 200 bootstraps, 7 groups) takes a few hours.

## Confounders by exposure

| Exposure | Adjusted for |
| --- | --- |
| ACEs (primary) | age, sex, race and ethnicity, parent college degree, household income |
| ACEs (sensitivity) | the above plus AHPVT |
| Less education | the above plus ACE count and AHPVT |
| Wave V factors | the above plus ACE count, AHPVT and less education |

AHPVT is left out of the primary ACE model because most ACEs happened before
the Wave I test and can affect it.

## Rules for the SRW

* Only aggregate CSV and PNG leave the SRW, through the vetted email request.
  No `.rds`, no model objects, no row-level output.
* `min_cell` (11) suppresses small counts in Table 1. Check every file by eye
  before requesting download.
* Packages used: dplyr, tidyr, haven, mice, survey, ggplot2. Check they are installed
  under `X:\` before the first run; request any that are missing.

## Known issues to check

* Age at Wave VI is approximated from birth year (`wave6_year` in `config.R`);
  replace with the constructed age file in the SRW.
* Midlife factors are Wave V self-reports (diagnoses, self-reported height and
  weight, smoking, alcohol, 5-item CES-D, activity bouts) so the whole Wave V
  sample is used. Measured BP, BMI, LDL and diabetes from the Wave V home exam
  (~5,400) are a complete-case sensitivity analysis in that subsample, using
  the longitudinal weight; swap in a home-exam weight if one exists.
* Depression uses the 5-item Wave V CES-D with a cutoff of 5 (0-15 scale),
  following Graham & Fenelon (2023, JHSB). No clinically validated cutoff
  exists for this item set.
* Social isolation uses a three-item index adapted from Steptoe's social
  isolation index (Wave V H5SS1, H5SS2, H5SS6; isolated = 2 or more). Wave VI
  isolation (H6CC1, H6CC2, H6CC9) and loneliness (H6CC12C = often) are
  sensitivity analyses.
* Synthetic-data estimates mean nothing; they only show the code runs.

## References

* Livingston G, et al. Lancet 2020; 396: 413-46, and Lancet 2024; 404: 572-628.
* Stebbins RC, et al. J Gerontol B 2026; 81(S2): gbag159.
* Lam-Hine T, et al. SSM - Population Health 2023; 24: 101524.
