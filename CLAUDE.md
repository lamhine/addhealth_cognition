# addhealth_cognition – project rules

## Add Health restricted-use data (UNC SRW)

- Never request, read or process individual-level Add Health data. Work only
  with code, codebooks, variable names, the synthetic file and vetted
  aggregate results.
- Everything in `02_scripts/` must run unchanged in the SRW: no internet, no
  `install.packages()`, only packages already installed there (R 4.4.1;
  dplyr, tidyr, haven, mice, survey, ggplot2, gtable, stringr). Only
  `config.R` changes between the laptop and the SRW.
- Results leave the SRW only through the vetted email request. Never write
  `.rds`, model objects or anything row-level to `03_results/`.
- `03_results/real/` is gitignored and never committed.

## Small cells

- No released count under 11, including 0 (`min_cell` in `config.R`).
  Suppress the linked percentages, means and estimates too.
- Show suppressed counts as `<11` and suppressed estimates as an en dash.

## Ordering and language

- Social identity groups (race and ethnicity, sex, gender) are always listed
  in alphabetical order, after "All participants". No group is the default or
  reference.
- Other categories: largest first. Exposures and risk factors: the exposed or
  present level first.
- Use people-first language ("participants scoring in the lowest 20%", never
  "low performers").
- Labels have the form "Risk factor (how it is measured)" and come from
  `02_scripts/labels.R`.

## Code style

- Plain, readable R for an epidemiologist: one numbered script per step,
  dplyr and survey, comments in epidemiology language, no clever abstractions.
- The synthetic data generator lives in the separate `addhealth` repository.

## Manuscript

- `04_manuscript/` follows the usual template: `manuscript.qmd`,
  `supplement.qmd`, `references.bib`, `~/GitHub/templates/manuscript-reference.docx`
  and the AMA CSL. Tables and figures are built only from the CSVs in
  `03_results/<data_mode>/`; no table repeats a figure's data.
- Active voice for everything we did ("We coded...", "We estimated...");
  passive voice only for work by others (e.g. the Add Health investigators).
- Methods give about one sentence per variable coding, detailed enough that
  readers do not need the supplement.
