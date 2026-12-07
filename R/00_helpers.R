# =============================================================================
# 00_helpers.R -- three small functions used by the other scripts
# =============================================================================

# Turn Add Health missing-value codes into NA and return a plain number.
# Example: clean(H4MH18, missing = c(6, 8))
clean <- function(x, missing = c()) {
  x <- as.numeric(x)
  x[x %in% missing] <- NA
  x
}

# 1 if ANY of the items is 1, 0 if ALL items are observed and none is 1,
# NA otherwise (some items missing and none is 1).
# Used for ACE components built from several questions.
any_yes <- function(...) {
  items <- cbind(...)
  yes   <- rowSums(items == 1, na.rm = TRUE) > 0
  all_observed <- rowSums(is.na(items)) == 0
  ifelse(yes, 1, ifelse(all_observed, 0, NA))
}

# Replace counts below min_cell with NA before a table is written to disk.
suppress_small <- function(n, min_cell) {
  ifelse(n < min_cell, NA, n)
}

# Social isolation index: number of isolation indicators present, then
# "isolated" = 2 or more. Missing if any indicator is missing.
isolation_score <- function(low_gatherings, low_neighbors, few_friends) {
  points <- low_gatherings + low_neighbors + few_friends
  as.numeric(points >= 2)
}
