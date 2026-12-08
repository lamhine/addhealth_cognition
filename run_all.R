# =============================================================================
# run_all.R -- run the whole analysis from start to finish
#
# Open this repository's folder in R (or RStudio) and run:  source("run_all.R")
# Each script uses objects created by the scripts before it.
# =============================================================================

source("config.R")
source("R/00_helpers.R")
source("R/00_labels.R")
source("R/01_load_data.R")        # -> raw
source("R/02_build_aces.R")       # -> aces
source("R/03_build_cognition.R")  # -> cognition
source("R/04_build_risk_factors.R") # -> risk
source("R/05_impute.R")           # -> imputed
source("R/06_gcomp.R")            # -> results
source("R/07_results.R")          # -> results/<data_mode>/*.csv
source("R/08_figures.R")          # -> results/<data_mode>/*.png (to check)
