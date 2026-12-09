# =============================================================================
# run_all.R -- run the whole analysis from start to finish
#
# Open this repository's folder in R (or RStudio) and run:  source("run_all.R")
# Each script uses objects created by the scripts before it.
# =============================================================================

source("config.R")
source("02_scripts/helpers.R")
source("02_scripts/labels.R")
source("02_scripts/01_load_data.R")        # -> raw
source("02_scripts/02_build_aces.R")       # -> aces
source("02_scripts/03_build_cognition.R")  # -> cognition
source("02_scripts/04_build_risk_factors.R") # -> risk
source("02_scripts/05_impute.R")           # -> imputed
source("02_scripts/06_gcomp.R")            # -> results
source("02_scripts/07_results.R")          # -> 03_results/<data_mode>/*.csv
source("02_scripts/08_figures.R")          # -> 03_results/<data_mode>/*.png (to check)
