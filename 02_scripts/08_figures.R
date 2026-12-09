# =============================================================================
# 08_figures.R -- draw the two main figures from the result CSV files
#
# The manuscript draws the same figures with the same functions
# (02_scripts/plot_functions.R). They are drawn here too so they can be checked in the
# SRW before the CSV files are downloaded.
# =============================================================================

source("02_scripts/plot_functions.R")

cognition_csv    <- read.csv(file.path(out_dir, "cognition_by_group.csv"))
attributable_csv <- read.csv(file.path(out_dir, "attributable_estimates.csv"))

png(file.path(out_dir, "figure1_cognition_by_group.png"),
    width = 10, height = 9, units = "in", res = 300)
draw_cognition_figure(cognition_csv)
dev.off()

png(file.path(out_dir, "figure2_attributable_mean_difference.png"),
    width = 12, height = 8, units = "in", res = 300)
draw_attributable_figure(
  attributable_csv |>
    filter(outcome == "cog_composite", statistic == "attributable",
           measure_set == "main"),
  x_label = paste("Attributable mean difference in the TestMyBrain composite (SD units);",
                  "negative = removing the risk factor would raise mean cognition"))
dev.off()

message("Wrote figures to ", out_dir, "/")
