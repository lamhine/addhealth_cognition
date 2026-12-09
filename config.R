# =============================================================================
# config.R -- the ONLY file to edit when moving between computers
#
# On a laptop: data_mode = "synthetic" reads the fake Add Health file made by
#   the separate `addhealth` repository.
# In the UNC SRW: data_mode = "real" reads the restricted-use files on M:.
#   Nothing else in this repository should need to change.
# =============================================================================

data_mode <- "synthetic"   # "synthetic" or "real"

# --- Synthetic data (one wide file, one row per respondent) -----------------
synthetic_file <- "../addhealth/03_synthetic/synthetic_addhealth.rds"

# --- Real data (SRW): one file per data set, merged on AID -------------------
# Paths are relative to real_data_dir. Folder layout checked against the SRW
# file listing (2026-12-07): Waves I-V are SAS transport (.xpt), Wave VI is .sas7bdat.
real_data_dir <- "M:/AddHealth/Data/Standard"
real_files <- c(
  wave1      = "Survey/W1/allwave1.xpt",       # Wave I in-home + parent questionnaire + AHPVT
  wave3      = "Survey/W3/wave3.xpt",          # Wave III in-home (childhood maltreatment)
  wave4      = "Survey/W4/wave4.xpt",          # Wave IV in-home (ACE items)
  wave5      = "Survey/W5/wave5.xpt",          # Wave V survey (risk factors, isolation, head injury)
  w5_anthro  = "Biomarker/W5/banthro5.xpt",    # Wave V home exam: measured BMI
  w5_cardio  = "Biomarker/W5/bcardio5.xpt",    # Wave V home exam: hypertension
  w5_lipids  = "Biomarker/W5/blipids5.xpt",    # Wave V home exam: LDL (mg/dL)
  w5_glucose = "Biomarker/W5/bglua1c5.xpt",    # Wave V home exam: diabetes
  wave6      = "Survey/W6/wave6.sas7bdat",     # Wave VI survey (birth year, isolation, loneliness)
  tmb        = "AddCAPS/W6/accb1_6.sas7bdat",  # Wave VI Add CAPS TestMyBrain
  weights6   = "Weights/weights6.sas7bdat"     # Wave VI weights (longitudinal weight GSW1456)
)

# --- Survey design -----------------------------------------------------------
weight_var  <- "GSW1456"   # longitudinal weight, Waves I, IV, V and VI
cluster_var <- "PSUSCID"   # school (primary sampling unit)
strata_var  <- "REGION"    # region

# --- Analysis settings -------------------------------------------------------
n_imputations <- 2        # multiple imputations (use 2-3 when testing code)
n_bootstrap   <- 10       # bootstrap replicate weights per imputation (use 20 when testing)
seed          <- 20261207
low_cog_cutoff <- 0.20     # people scoring in the lowest 20% of the composite

# Approximate calendar year of the Wave VI interview, used to compute age from
# birth year. TODO in the SRW: replace with the constructed age file (agew6).
wave6_year <- 2023

# --- Output ------------------------------------------------------------------
# Only aggregate CSV and PNG files are written here. Never write .rds or model
# objects to this folder: they hold individual-level data and cannot leave the SRW.
out_dir  <- file.path("03_results", data_mode)   # 03_results/synthetic or 03_results/real
min_cell <- 11             # suppress any count below this in released tables
