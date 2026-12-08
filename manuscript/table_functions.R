# =============================================================================
# table_functions.R -- small helpers that turn the result CSV files into
# publication tables (flextable). Used only by paper.qmd.
# =============================================================================

library(dplyr)
library(tidyr)
library(flextable)

# Numbers for display: fixed decimals, a true minus sign, a dash for
# suppressed or not estimated cells
fmt <- function(x, digits = 2) {
  out <- formatC(x, format = "f", digits = digits, big.mark = ",")
  out <- sub("^-", "−", out)
  ifelse(is.na(x), "–", out)
}
fmt_n <- function(n) ifelse(is.na(n), "<11", formatC(n, format = "d", big.mark = ","))
fmt_ci <- function(est, lo, hi, digits = 2) {
  ifelse(is.na(est), "–",
         paste0(fmt(est, digits), " (", fmt(lo, digits), ", ", fmt(hi, digits), ")"))
}

# Column headings: each group with its unweighted n
group_headers <- function(characteristics) {
  p <- characteristics |> filter(characteristic == "Participants")
  # break long names over lines so they fit narrow columns
  short <- sub("^All participants$", "All\nparticipants", p$group)
  short <- sub("^Non-Hispanic ", "Non-Hispanic\n", short)
  setNames(paste0(short, "\n(n = ", fmt_n(p$n), ")"), p$group)
}

# Long table (one row per row_label x group, a `cell` column) to a flextable
# with one column per group, rows grouped under `section` headings if given
# total_width: 6.5 inches for a portrait page, 9 for a landscape page
wide_flextable <- function(d, row_label, first_header, headers, section = NULL,
                           total_width = 6.5) {
  groups <- c("All participants", sort(setdiff(unique(d$group), "All participants")))
  wide <- d |>
    mutate(group = factor(group, levels = groups)) |>
    select(all_of(c(section, row_label)), group, cell) |>
    pivot_wider(names_from = group, values_from = cell)
  wide[[row_label]] <- as.character(wide[[row_label]])

  if (!is.null(section)) {
    wide[[section]] <- as.character(wide[[section]])
    ft <- as_flextable(as_grouped_data(wide, groups = section), hide_grouplabel = TRUE) |>
      bold(i = as.formula(paste0("~ !is.na(", section, ")")), bold = TRUE)
  } else {
    ft <- flextable(wide)
  }
  ft |>
    set_header_labels(values = c(setNames(first_header, row_label), as.list(headers))) |>
    fontsize(size = 8, part = "all") |>
    font(fontname = "Arial", part = "all") |>
    align(j = -1, align = "center", part = "all") |>
    valign(valign = "bottom", part = "header") |>
    bold(part = "header") |>
    padding(padding.left = 2, padding.right = 2, part = "all") |>
    width(j = 1, width = 0.22 * total_width) |>
    width(j = -1, width = 0.78 * total_width / (ncol(wide) - length(section) - 1))
}
