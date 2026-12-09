# =============================================================================
# table_functions.R -- number formatting and table layout for the manuscript
# and supplement. Tables follow the usual manuscript style: Times New Roman,
# padding 2, captions and notes as Word paragraphs (not inside the table).
# =============================================================================

library(dplyr)
library(tidyr)
library(flextable)

# Numbers for display: fixed decimals, a true minus sign, an en dash for
# suppressed or not estimated cells
fmt <- function(x, digits = 2) {
  out <- formatC(x, format = "f", digits = digits, big.mark = ",")
  out <- sub("^-", "−", out)
  ifelse(is.na(x), "–", out)
}
fmt_n  <- function(n) ifelse(is.na(n), "<11", formatC(n, format = "d", big.mark = ","))
fmt_ci <- function(est, lo, hi, digits = 2) {
  ifelse(is.na(est), "–",
         paste0(fmt(est, digits), " (", fmt(lo, digits), ", ", fmt(hi, digits), ")"))
}

# Column headings: each group with its unweighted n
group_headers <- function(characteristics) {
  p <- characteristics |> filter(characteristic == "Participants")
  short <- sub("^Non-Hispanic ", "Non-Hispanic\n", p$group)
  setNames(paste0(short, "\n(n = ", fmt_n(p$n), ")"), p$group)
}

# House style for every table
style_table <- function(ft, size = 10) {
  ft |>
    flextable::font(fontname = "Times New Roman", part = "all") |>
    fontsize(size = size, part = "all") |>
    padding(padding = 2, part = "all") |>
    bold(part = "header")
}

# Long table (one row per row_label x group, a `cell` column) to a flextable
# with one column per group, rows grouped under `section` headings if given.
# Wide tables go on landscape pages: 9 inches across.
wide_flextable <- function(d, row_label, first_header, headers, section = NULL,
                           total_width = 9) {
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
  n_groups <- ncol(wide) - length(section) - 1
  ft |>
    set_header_labels(values = c(setNames(first_header, row_label), as.list(headers))) |>
    align(j = -1, align = "center", part = "all") |>
    align(j = 1, align = "left", part = "all") |>
    valign(valign = "bottom", part = "header") |>
    style_table() |>
    width(j = 1, width = 0.24 * total_width) |>
    width(j = -1, width = 0.76 * total_width / n_groups)
}
