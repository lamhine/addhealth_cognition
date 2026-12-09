# =============================================================================
# 01_load_data.R -- read the data and keep only the variables we use
#
# Creates: `raw`, one row per respondent (AID), Add Health variable names,
#          missing-value codes still in place (they are cleaned in 02-04).
# =============================================================================

library(dplyr)

vars_needed <- c(
  "AID",
  # survey design
  weight_var, cluster_var, strata_var,
  # demographics
  "BIO_SEX4", "H1GI4", "H1GI6A", "H1GI6B", "H1GI6C", "H1GI6D", "H1GI6E",
  "H6OD1Y",
  # childhood socioeconomic position (Wave I parent questionnaire)
  "PA12", "H1RM1", "PA55",
  # adolescent cognition
  "AH_PVT",
  # ACE components (Lam-Hine et al. 2023, Appendix B)
  "H4MA1", "H3MA1", "H3MA2", "H3MA3", "H3MA4", "H1PR8",
  "PA38", "PA44", "PA49", "PA54", "PB20",
  "PC49E_2", "PC49E_3", "H1TO52",
  "PA20", "PB16", "H1SU6",
  "H4WP3", "H4WP9", "H4WP16", "H4WP30",
  # Wave V risk factors (main survey): education, diagnoses, self-reported
  # height and weight, smoking, alcohol, CES-D, physical activity
  "H5OD11", "H5ID6B", "H5ID6C", "H5ID6D", "H5ID2F", "H5ID2I", "H5ID3",
  "H5TO2", "H5TO12", "H5TO14",
  paste0("H5SS0", c("A", "B", "C", "D", "E")), paste0("H5ID", 24:29),
  # Wave V home exam (measured; sensitivity analysis)
  "H5HTENJC", "H5BMI", "H5LDL", "H5DIABJC",
  # social isolation: Wave V (primary) and Wave VI (sensitivity), loneliness
  "H5SS1", "H5SS2", "H5SS6", "H6CC1", "H6CC2", "H6CC9", "H6CC12C",
  # Wave V head injury
  "H5DA3A",
  # Wave VI TestMyBrain primary scores and quality flags
  "C6VPA2", "C6DSM4", "C6GCPT5", "C6BDS2",
  "C6VPAQ4", "C6DSMQ6", "C6GCPTQ9", "C6BDSQ4", "SAMPLE"
)

if (data_mode == "synthetic") {

  raw <- readRDS(synthetic_file)

} else {

  # Read each restricted-use file and merge them on AID.
  read_one <- function(file) {
    path <- file.path(real_data_dir, file)
    # col_select reads only the columns we need (allwave1.xpt alone is ~470 MB).
    # Add Health files are mostly upper case, but some use lower case names.
    # matches() ignores upper/lower case by default.
    pattern <- paste0("^(", paste(vars_needed, collapse = "|"), ")$")
    d <- if (grepl("\\.xpt$", file)) {
      haven::read_xpt(path, col_select = tidyselect::matches(pattern))
    } else {
      haven::read_sas(path, col_select = tidyselect::matches(pattern))
    }
    names(d) <- toupper(names(d))
    d
  }
  raw <- read_one(real_files[1])
  for (f in real_files[-1]) {
    new <- read_one(f)
    new <- new[, c("AID", setdiff(names(new), names(raw)))]  # avoid duplicate columns
    raw <- left_join(raw, new, by = "AID")
  }
}

missing_vars <- setdiff(vars_needed, names(raw))
if (length(missing_vars) > 0) {
  stop("These variables were not found in the data: ",
       paste(missing_vars, collapse = ", "))
}

raw <- raw |>
  select(all_of(vars_needed)) |>
  mutate(across(everything(), ~ as.vector(.x)))   # drop haven labels

message("Loaded ", nrow(raw), " respondents and ", ncol(raw), " variables.")
