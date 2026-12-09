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
3. Results are written to `results/<data_mode>/` (`results/synthetic/` or
   `results/real/`): six aggregate CSV files plus two PNG figures to check.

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
| `R/07_results.R` | Writes the six aggregate result CSV files (small cells suppressed): run information, sample characteristics, risk factor prevalence, cognition by group, attributable estimates, missing data |
| `R/08_figures.R` | Draws Figures 1 and 2 from those CSV files, so they can be checked in the SRW |
| `R/plot_functions.R` | The two figure functions, shared by `08_figures.R` and the manuscript |
| `04_manuscript/manuscript.qmd` | Manuscript in the usual template (title page, abstract, sections, acknowledgments, references, then Tables 1-2 and Figures 1-2), built only from the result CSV files |
| `04_manuscript/supplement.qmd` | Supplementary Tables S1-S7 |
| `04_manuscript/references.bib` | References (entries marked CHECK need completing) |
| `04_manuscript/table_functions.R` | Number formatting and table layout (Times New Roman, wide tables on landscape pages) |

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

## From the SRW to the manuscript

The manuscript never touches individual-level data. It reads only the six
CSV files in `results/<data_mode>/`.

1. In the SRW: `source("run_all.R")` with `data_mode <- "real"`. Check every
   file in `results/real/` (and the two PNGs) by eye.
2. Copy the six CSV files (`run_info.csv`, `sample_characteristics.csv`,
   `risk_factor_prevalence.csv`, `cognition_by_group.csv`,
   `attributable_estimates.csv`, `missing_data.csv`) into a
   `request for download yyyy-mm-dd` folder and request download as usual.
3. On your laptop: put the vetted files in `results/real/` (ignored by git,
   so they never reach GitHub).
4. Render: in a terminal, from this folder,
   `quarto render 04_manuscript/manuscript.qmd -P data_mode:real` and
   `quarto render 04_manuscript/supplement.qmd -P data_mode:real`
   (or without `-P ...` for the synthetic version, which is marked as fake).
   The outputs are `04_manuscript/manuscript.docx` and `supplement.docx`.

After any new SRW run, repeat steps 2-4: the tables and figures update
themselves. `run_info.csv` records the date, settings and sample size of the
run, and the manuscript prints them at the top.

Which numbers go where (no table repeats a figure):

| Main text | Contents | Exact numbers |
| --- | --- | --- |
| Table 1 | Sample characteristics by race and ethnicity | |
| Table 2 | Prevalence of each risk factor by race and ethnicity | |
| Figure 1 | Mean cognition (composite and 4 tests) by race and ethnicity | Table S1 |
| Figure 2 | Attributable mean difference by life-course stage and race and ethnicity | Table S2 |

Supplement: S3 PAF for scoring in the lowest 20%; S4 adjusted mean
differences (exposed vs unexposed); S5 sensitivity analyses; S6 prevalence of
the sensitivity measures; S7 missing data.

Needs on the laptop: Quarto, the reference doc and CSL in `~/GitHub/templates/`
(the `manuscript-templates` repository), and the R packages dplyr, tidyr, here,
ggplot2, gtable, stringr and flextable. Landscape pages for the wide tables
use Word section breaks, as in the other manuscripts.
