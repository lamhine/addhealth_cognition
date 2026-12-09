# Causal diagram (DAG): DRAFT for review

`dag.R` holds the assumed DAG as a table of arrows, finds a minimal adjustment
set for the total effect of each exposure on the TestMyBrain composite (the
back-door criterion), and checks the sets used in `02_scripts/06_gcomp.R`
against it. `dag_dagitty.txt` holds the same DAG in dagitty syntax: paste it
into dagitty.net, or read it with `dagitty::dagitty()`, to check or edit it.
`figure_dag.png` draws it in two panels. The life-course panel leaves out
some arrows to stay readable; the full list is in `dag.R`.

Run from the repository root: `source("00_dag/dag.R")`. It uses only base R,
dplyr and ggplot2, and it is not part of the SRW pipeline.

![DAG](figure_dag.png)

## Assumptions to check

Each of these changes an adjustment set, so they are the arrows to review.

1. **ACEs → Wave I household income.** Income is measured at ages 12–19, after
   many ACEs. Parental divorce, incarceration, death or illness lower household
   income. Under this arrow income is a mediator and must not be adjusted for
   in the ACE model. If you think Wave I income mostly reflects stable family
   SES that came before the ACEs, reverse the arrow and income becomes a
   confounder.
2. **Parent education comes before everything.** It stands in for family SES
   before the child's birth. Other early-life family factors that cause both
   ACEs and cognition (parental cognitive ability, neighbourhood) are assumed
   to act through parent education, race and ethnicity, or not at all. This is
   the main threat of unmeasured confounding for the ACE estimate.
3. **Adult SES at Wave V** (household income H5EC2, net assets H5EC6;
   subjective social status H5EC9 is also available) causes the midlife
   factors and cognition. It is not adjusted for at present.
4. **Order among the midlife factors.** They are all measured at the same
   Wave V interview, so the direction of each arrow is an assumption:
   * Depressive symptoms → smoking, alcohol, inactivity, obesity.
   * Social isolation → smoking, alcohol, inactivity.
   * Depression and isolation cause each other. They are drawn with a shared
     unmeasured cause, so each is adjusted for the other. If isolation mostly
     results from depression, it becomes a mediator.
   * Inactivity → obesity, hypertension, diabetes, high cholesterol.
   * Alcohol → obesity, hypertension.
   * Smoking → hypertension, diabetes.
   * Obesity → hypertension, diabetes, high cholesterol.
5. **Exposure to structural racism, with race and ethnicity as its marker.**
   Race and ethnicity is not drawn as a cause. It stands in for exposure to
   structural racism (segregation, policing and incarceration, school and
   labour-market discrimination, biased testing), which shapes ACEs, family
   resources, education, adult SES, the midlife factors and measured
   cognition. No counterfactual on race and ethnicity is implied: the
   g-computation intervenes only on the risk factor and holds race and
   ethnicity at its observed value. Results are also reported within each
   group. Proposed change to the code: build the "All participants" estimate
   from the within-group models (predict within each group, then average over
   everyone with the survey weights), so race and ethnicity enters only as a
   stratifier and the overall estimate does not assume the same effect in
   every group.
6. **Birth year → ACEs, Wave I income, education, adult SES.** Even within the
   1974–83 birth cohorts there are cohort and period effects: secular trends
   in family disruption, incarceration and income, college access, and labour
   markets at entry. Birth year (age) is therefore a confounder for every
   exposure. No arrow into AHPVT, because the score is age-standardized.

## Adjustment sets the DAG implies (total effect of each exposure)

These are minimal sets. Adding variables that come earlier in time (e.g.
AHPVT, parent education for the midlife factors) keeps a set valid and can
improve precision, as long as the added variable is not a descendant of the
exposure.

| Exposure | Minimal adjustment set | Current set valid? | Missing from current code |
| --- | --- | --- | --- |
| ACEs | race and ethnicity, sex, birth year, parent education | **No**: includes Wave I income (a mediator) | (remove income) |
| Less education | race and ethnicity, sex, birth year, parent education, ACEs, Wave I income, AHPVT | Yes | |
| Depressive symptoms | baseline, ACEs, education, adult SES, isolation | No | adult SES, isolation |
| Social isolation | baseline, ACEs, education, adult SES, depression | No | adult SES, depression |
| Smoking | baseline, ACEs, education, adult SES, depression, isolation | No | adult SES, depression, isolation |
| Excessive alcohol | baseline, ACEs, education, adult SES, depression, isolation | No | adult SES, depression, isolation |
| Physical inactivity | baseline, ACEs, education, adult SES, depression, isolation | No | adult SES, depression, isolation |
| Obesity | baseline, ACEs, education, adult SES, depression, alcohol, inactivity | No | adult SES, depression, alcohol, inactivity |
| Hypertension | baseline, ACEs, education, adult SES, smoking, alcohol, inactivity, obesity | No | adult SES, smoking, alcohol, inactivity, obesity |
| Diabetes | baseline, ACEs, education, adult SES, smoking, inactivity, obesity | No | adult SES, smoking, inactivity, obesity |
| High cholesterol | baseline, ACEs, education, adult SES, inactivity, obesity | No | adult SES, inactivity, obesity |

"Baseline" here = race and ethnicity, sex and birth year (age).

## What this means for the code (after review)

* **ACEs:** drop Wave I income from the primary model; keep it as a
  sensitivity analysis.
* **Race and ethnicity:** build the "All participants" estimate from the
  within-group models instead of one model with a race and ethnicity main
  effect (see assumption 5).
* **Midlife factors:** add Wave V adult SES (new variables H5EC2 and H5EC6 in
  `01_load_data.R` and `04_build_risk_factors.R`, and in the synthetic data
  generator), and give each factor its own list of upstream midlife factors
  in `06_gcomp.R`.
* **Pooled estimate:** AHPVT (and adult SES) are affected by an exposure
  (ACEs, education) and also confound later exposures. A single outcome model
  cannot remove all exposures at once without bias. Use a sequential
  g-formula: model AHPVT, then education, then adult SES, then the midlife
  factors, then cognition, and simulate each under "no ACEs, no less
  education, no midlife factors".
* **Selection:** the analysis is restricted to people who completed all four
  TestMyBrain tests at Wave VI. Completion is likely affected by ACEs,
  education and cognition. Check for an Add Health TestMyBrain completion
  weight, or add inverse probability of completion weights.
