# Adverse Childhood Experiences, Lancet Commission Dementia Risk Factors, and Midlife Cognition in Add Health

## Overview

This repository estimates how much of midlife cognition in the National
Longitudinal Study of Adolescent to Adult Health (Add Health) is attributable
to the dementia risk factors of the Lancet Commission (2024), with adverse
childhood experiences (ACEs) as the primary exposure. The outcome is the
Wave VI TestMyBrain composite (2022-2025, ages 39-51). Estimates are
population attributable mean differences from survey-weighted g-computation,
for all participants and within each race and ethnicity group.

The code is developed on a **synthetic** Add Health file (made by the separate
`addhealth` repository) and runs unchanged on the restricted-use data in the
UNC Secure Research Workspace (SRW). Only `config.R` changes between the two.

## Repository Structure

```
addhealth_cognition/
├── config.R                 # Data mode (synthetic/real), file paths, analysis settings
├── run_all.R                # Runs 02_scripts/01-08 in order
├── CLAUDE.md                # Project rules (SRW, small cells, ordering, language)
├── _quarto.yml              # Renders the manuscript and supplement
├── 00_dag/                  # Causal diagram and the adjustment sets it implies (draft)
├── 02_scripts/              # Analysis pipeline (runs in the SRW)
├── 03_results/
│   ├── synthetic/           # Result CSVs from the synthetic data (committed)
│   └── real/                # Vetted result CSVs downloaded from the SRW (gitignored)
└── 04_manuscript/           # Quarto manuscript, supplement and references
```

No data folder: the pipeline never writes individual-level data to disk.

## Workflow

1. **Develop** on a laptop with `data_mode <- "synthetic"` in `config.R`, then
   `source("run_all.R")`. With 2 imputations and 10 bootstrap replicates the
   pipeline runs in about a minute.
2. **Run in the SRW**: copy the repository into
   `P:\AddHealth\Contract\180926003-Lam-Hine\addhealth_cognition`, set
   `data_mode <- "real"`, 20 imputations and 200 bootstrap replicates, and
   `source("run_all.R")`. A full run (7 groups) takes a few hours.
3. **Download**: check every file in `03_results/real/` by eye (including the
   two PNGs), copy the six CSVs into a `request for download yyyy-mm-dd`
   folder and request download by email as usual.
4. **Render**: put the vetted CSVs in `03_results/real/` on the laptop and,
   from the repository folder, run `quarto render -P data_mode:real` (or
   `quarto render` for the synthetic version, which is marked as fake). This
   writes `04_manuscript/manuscript.docx` and `supplement.docx`.

After any new SRW run, repeat steps 3-4: the tables and figures update
themselves. `run_info.csv` records the date, settings and sample size of the
run, and the title page prints them.

## Analysis Pipeline

Scripts are numbered and run in order by `run_all.R`, from the repository root:

| Script | Purpose |
| --- | --- |
| `01_load_data.R` | Read the synthetic file, or read and merge the SRW files on `AID`, keeping only the variables used |
| `02_build_aces.R` | Ten ACE components (Lam-Hine et al. 2023, Appendix B, with the mental-illness item corrected) |
| `03_build_cognition.R` | TestMyBrain composite following Stebbins et al. 2026 |
| `04_build_risk_factors.R` | Confounders and the Lancet risk factors (Wave V survey; Wave V home exam measures for a sensitivity analysis) |
| `05_impute.R` | Multiple imputation (mice, predictive mean matching); ACE count summed after imputation |
| `06_gcomp.R` | G-computation of attributable effects, survey bootstrap standard errors, Rubin's rules |
| `07_results.R` | Write the six aggregate result CSVs, small cells suppressed: run information, sample characteristics, risk factor prevalence, cognition by group, attributable estimates, missing data |
| `08_figures.R` | Draw Figures 1 and 2 from those CSVs so they can be checked in the SRW |
| `helpers.R` | Small helpers: clean missing codes, "any of these items is yes", suppress small counts, social isolation score |
| `labels.R` | Readable labels and life-course stage for every risk factor (edit here to change wording in tables and figures) |
| `plot_functions.R` | The two figure functions, shared by `08_figures.R` and the manuscript |

The manuscript files in `04_manuscript/`:

| File | Purpose |
| --- | --- |
| `manuscript.qmd` | Title page, abstract, text, acknowledgments, references, Tables 1-2 and Figures 1-2 |
| `supplement.qmd` | Supplementary Tables S1-S7 |
| `references.bib` | References (entries marked CHECK need completing) |
| `table_functions.R` | Number formatting and table layout |
| `docx_landscape_sections.R` | Post-render step that puts the wide tables and Figure 2 on landscape pages |

Both use `~/GitHub/templates/manuscript-reference.docx` and the AMA citation
style from the `manuscript-templates` repository. Laptop packages: dplyr,
tidyr, here, ggplot2, gtable, stringr and flextable.

Which numbers go where (no table repeats a figure):

| Main text | Contents | Exact numbers |
| --- | --- | --- |
| Table 1 | Participant characteristics by race and ethnicity | |
| Table 2 | Prevalence of each risk factor by race and ethnicity | |
| Figure 1 | Mean cognition (composite and 4 tests) by race and ethnicity | Table S1 |
| Figure 2 | Attributable mean difference by life-course stage and race and ethnicity | Table S2 |

Supplement: S3 PAF for scoring in the lowest 20%; S4 adjusted mean
differences (exposed vs unexposed); S5 sensitivity analyses; S6 prevalence of
the sensitivity measures; S7 missing data.

## Methods Notes

### What the estimates mean

* **Attributable mean difference** (`statistic = attributable`, outcome
  `cog_composite`): E[Y] minus E[Y if nobody had the risk factor], in SD units
  of the composite. Negative means removing the factor would raise mean
  cognition. For the ACE count, "nobody had the risk factor" means 0 ACEs.
* **Population attributable fraction** (`statistic = attributable`, outcome
  `low_cog`): share of participants scoring in the lowest 20% of the composite
  that is attributable to the factor.
* **Coefficient**: the adjusted regression coefficient (mean difference for
  `cog_composite`; log-odds for `low_cog`). For the ACE count it is per ACE.

### Race and ethnicity

Every estimate is produced for all participants and separately within each
race and ethnicity group (Wave I self-report: Hispanic; non-Hispanic AIAN or
other race, Asian, Black, Multiracial, White). Social identity groups are
always listed in alphabetical order and no group is treated as the default;
in the models, race and ethnicity and sex are factors with the alphabetically
first level as the baseline. Within a group, race and ethnicity is dropped
from the confounders. An analysis is skipped in a group where a binary risk
factor has fewer than `min_cell` exposed or unexposed participants. The
lowest-20% cutoff is set once, for all participants together. Sensitivity
analyses (quality flags, home exam) are for all participants only. The pooled
estimate sets ACEs, less education and every midlife factor to 0 at once,
adjusting for baseline confounders and AHPVT.

### Confounders by exposure

| Exposure | Adjusted for |
| --- | --- |
| ACEs (primary) | age, sex, race and ethnicity, parent college degree, household income |
| ACEs (sensitivity) | the above plus AHPVT |
| Less education | the above plus ACE count and AHPVT |
| Wave V factors | the above plus ACE count, AHPVT and less education |

AHPVT is left out of the primary ACE model because most ACEs happened before
the Wave I test and can affect it.

### Known issues to check

* Age at Wave VI is approximated from birth year (`wave6_year` in `config.R`);
  replace with the constructed age file in the SRW.
* Midlife factors are Wave V self-reports (diagnoses, self-reported height and
  weight, smoking, alcohol, 5-item CES-D, activity bouts), so the whole Wave V
  sample is used. Measured BP, BMI, LDL and diabetes from the Wave V home exam
  are a complete-case sensitivity analysis in that subsample, using the
  longitudinal weight; swap in a home-exam weight if one exists.
* Depression uses the 5-item Wave V CES-D with a cutoff of 5 (0-15 scale),
  following Graham & Fenelon (2023, JHSB). No clinically validated cutoff
  exists for this item set.
* Social isolation uses a three-item index adapted from Steptoe's social
  isolation index (Wave V H5SS1, H5SS2, H5SS6; isolated = 2 or more). Wave VI
  isolation (H6CC1, H6CC2, H6CC9) and loneliness (H6CC12C = often) are
  sensitivity analyses.
* Synthetic-data estimates mean nothing; they only show the code runs.

## SRW and Small-Cell Rules

* Only aggregate CSV and PNG files leave the SRW, through the vetted email
  request. No `.rds`, no model objects, no row-level output.
* No released count under 11 (`min_cell` in `config.R`); the linked
  percentages and estimates are suppressed with it. Check every file by eye
  before requesting download.
* SRW packages used: dplyr, tidyr, haven, mice, survey, ggplot2, gtable,
  stringr. No internet or package installs in the SRW.

See `CLAUDE.md` for the full project rules.

## References

* Livingston G, et al. Lancet 2024; 404: 572-628.
* Stebbins RC, et al. J Gerontol B 2026; 81(S2): gbag159.
* Lam-Hine T, et al. SSM - Population Health 2023; 24: 101524.
