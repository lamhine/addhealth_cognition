# =============================================================================
# dag.R -- the assumed causal diagram (DAG) and the adjustment set it implies
#          for each exposure
#
# DRAFT for review (2026-12-09). Every arrow is an assumption; edit the
# `arrows` table below and re-run to see how the adjustment sets change.
#
# What this script does
#   1. Lists the variables (nodes), in time order, and the arrows between them.
#   2. For each exposure, finds every MINIMAL set of measured variables that
#      blocks all back-door paths to cognition (the total effect), using the
#      standard back-door criterion: no descendants of the exposure in the
#      set, and exposure and outcome d-separated once the exposure's own
#      arrows are removed.
#   3. Writes the DAG in dagitty syntax (00_dag/dag_dagitty.txt), so it can be
#      pasted into dagitty.net or read with dagitty::dagitty() to check.
#   4. Draws the figure (00_dag/figure_dag.png).
#
# Base R + dplyr + ggplot2 only. Not part of the SRW pipeline (run_all.R).
# =============================================================================

library(dplyr)
library(ggplot2)

# --- 1. Nodes --------------------------------------------------------------
# period:   column in the figure (time order)
# measured: FALSE = not measured, so it can never be adjusted for
nodes <- tibble::tribble(
  ~node,        ~label,                                        ~period,             ~measured,
  "race_eth",   "Exposure to structural racism\n(race and ethnicity as marker)", "Context", TRUE,
  "sex",        "Sex",                                         "Before birth",      TRUE,
  "birth_year", "Birth year (age)",                            "Before birth",      TRUE,
  "parent_ed",  "Parent education",                            "Before birth",      TRUE,
  "aces",       "ACEs",                                        "Childhood",         TRUE,
  "income_w1",  "Household income\n(Wave I)",                  "Childhood",         TRUE,
  "ahpvt",      "Adolescent vocabulary\n(AHPVT, Wave I)",      "Adolescence",       TRUE,
  "education",  "Less education\n(Wave V)",                    "Early adulthood",   TRUE,
  "adult_ses",  "Adult SES\n(Wave V income, assets)",          "Midlife (Wave V)",  TRUE,
  "depression", "Depressive symptoms",                         "Midlife (Wave V)",  TRUE,
  "isolation",  "Social isolation",                            "Midlife (Wave V)",  TRUE,
  "u_mood",     "Unmeasured common causes of\nmood and isolation", "Midlife (Wave V)", FALSE,
  "smoking",    "Smoking",                                     "Midlife (Wave V)",  TRUE,
  "alcohol",    "Excessive alcohol",                           "Midlife (Wave V)",  TRUE,
  "inactivity", "Physical inactivity",                         "Midlife (Wave V)",  TRUE,
  "obesity",    "Obesity",                                     "Midlife (Wave V)",  TRUE,
  "hypertension","Hypertension",                               "Midlife (Wave V)",  TRUE,
  "diabetes",   "Diabetes",                                    "Midlife (Wave V)",  TRUE,
  "high_ldl",   "High cholesterol",                            "Midlife (Wave V)",  TRUE,
  "cognition",  "TestMyBrain composite\n(Wave VI)",            "Outcome (Wave VI)", TRUE
)

midlife <- c("depression", "isolation", "smoking", "alcohol", "inactivity",
             "obesity", "hypertension", "diabetes", "high_ldl")

# --- 2. Arrows ---------------------------------------------------------------
arrow_rows <- function(from, to, why) tidyr::expand_grid(from = from, to = to) |> mutate(why = why)

arrows <- bind_rows(
  # Structural racism, sex and parent education shape everything after them
  # Race and ethnicity is not drawn as a cause. It stands in for exposure to
  # structural racism (segregation, policing and incarceration, labour-market
  # and school discrimination, biased testing), which shapes everything below.
  # No counterfactual on race is implied: in g-computation it is held at its
  # observed value, and results are also reported within each group.
  arrow_rows("race_eth",  c("parent_ed", "aces", "income_w1", "ahpvt", "education",
                            "adult_ses", midlife, "cognition"),
             "Structural racism shapes exposures, resources and measured cognition"),
  arrow_rows("sex",       c("aces", "ahpvt", "education", "adult_ses", midlife, "cognition"),
             "Sex/gender differences in exposure, opportunity and test performance"),
  arrow_rows("birth_year", c(midlife, "cognition"),
             "Age at Wave V and Wave VI"),
  # Cohort and period effects within the 1974-83 birth cohorts: secular trends
  # in family disruption, incarceration and income (ACEs, Wave I income),
  # college access, and labour markets at entry (education, adult SES).
  # No arrow into AHPVT: the score is age-standardized.
  arrow_rows("birth_year", c("aces", "income_w1", "education", "adult_ses"),
             "Cohort and period effects"),
  arrow_rows("parent_ed", c("aces", "income_w1", "ahpvt", "education", "adult_ses", "cognition"),
             "Family SES before the child's birth"),

  # ACEs come before Wave I income: divorce, incarceration, a parent's death
  # or illness lower household income. KEY ASSUMPTION: if Wave I income is
  # mostly stable family SES that preceded ACEs, reverse this arrow.
  arrow_rows("aces",      "income_w1", "ACEs reduce household income by Wave I"),
  arrow_rows("aces",      c("ahpvt", "education", "adult_ses", midlife, "cognition"),
             "Long-term effects of ACEs"),
  arrow_rows("income_w1", c("ahpvt", "education", "cognition"),
             "Adolescent household resources"),
  arrow_rows("ahpvt",     c("education", "adult_ses", "cognition"),
             "Adolescent cognition tracks into adulthood"),
  arrow_rows("education", c("adult_ses", midlife, "cognition"),
             "Education shapes adult SES, health behaviours and cognitive reserve"),
  arrow_rows("adult_ses", c(midlife, "cognition"),
             "Adult resources shape health behaviours, care and cognition"),

  # Among the midlife factors (all measured at the same Wave V interview, so
  # the direction of each arrow is an assumption):
  arrow_rows("u_mood",     c("depression", "isolation"),
             "Depression and isolation cause each other; drawn as a shared unmeasured cause"),
  arrow_rows("depression", c("smoking", "alcohol", "inactivity", "obesity"),
             "Depressive symptoms lead to smoking, drinking, inactivity and weight gain"),
  arrow_rows("isolation",  c("smoking", "alcohol", "inactivity"),
             "Isolation shapes health behaviours"),
  arrow_rows("inactivity", c("obesity", "hypertension", "diabetes", "high_ldl"),
             "Inactivity leads to cardiometabolic conditions"),
  arrow_rows("alcohol",    c("obesity", "hypertension"),
             "Heavy drinking raises weight and blood pressure"),
  arrow_rows("smoking",    c("hypertension", "diabetes"),
             "Smoking raises blood pressure and diabetes risk"),
  arrow_rows("obesity",    c("hypertension", "diabetes", "high_ldl"),
             "Obesity leads to cardiometabolic conditions"),

  # Every factor affects cognition directly
  arrow_rows(midlife, "cognition", "Lancet Commission risk factor for cognitive decline")
)

# --- 3. Graph helpers (d-separation by the moral ancestral graph) ------------
parents_of  <- function(v) unique(arrows$from[arrows$to %in% v])
children_of <- function(v) unique(arrows$to[arrows$from %in% v])

ancestors_of <- function(v) {          # includes v itself
  out <- v
  repeat {
    new <- setdiff(parents_of(out), out)
    if (length(new) == 0) return(out)
    out <- c(out, new)
  }
}
descendants_of <- function(v) {        # includes v itself
  out <- v
  repeat {
    new <- setdiff(children_of(out), out)
    if (length(new) == 0) return(out)
    out <- c(out, new)
  }
}

# Are x and y d-separated given z, in the graph `a` (a table of arrows)?
d_separated <- function(x, y, z, a) {
  keep <- local({
    out <- c(x, y, z)
    repeat {
      new <- setdiff(unique(a$from[a$to %in% out]), out)
      if (length(new) == 0) break
      out <- c(out, new)
    }
    out
  })
  a <- a[a$from %in% keep & a$to %in% keep, ]
  # moralize: link parents of a common child, drop directions
  edges <- a[, c("from", "to")]
  for (child in unique(a$to)) {
    p <- unique(a$from[a$to == child])
    if (length(p) > 1) {
      pairs <- t(combn(p, 2))
      edges <- rbind(edges, data.frame(from = pairs[, 1], to = pairs[, 2]))
    }
  }
  edges <- edges[!(edges$from %in% z) & !(edges$to %in% z), ]
  # is y reachable from x?
  reached <- x
  repeat {
    new <- setdiff(unique(c(edges$to[edges$from %in% reached],
                            edges$from[edges$to %in% reached])), reached)
    if (length(new) == 0) break
    reached <- c(reached, new)
  }
  !(y %in% reached)
}

# Back-door criterion for the total effect of x on y
valid_adjustment <- function(x, y, z) {
  if (any(z %in% descendants_of(x))) return(FALSE)
  d_separated(x, y, z, arrows[arrows$from != x, ])
}

# One minimal valid set of measured variables: start from every measured
# ancestor that is not a descendant of the exposure (a valid set when no
# unmeasured confounding remains), then drop variables one at a time while
# the set stays valid. Variables are tried in reverse time order, so the
# set keeps the earliest causes it can.
minimal_set <- function(x, y = "cognition") {
  z <- setdiff(intersect(nodes$node[nodes$measured], ancestors_of(c(x, y))),
               c(descendants_of(x), y))
  if (!valid_adjustment(x, y, z)) return(NA_character_)
  for (v in rev(z)) {
    if (valid_adjustment(x, y, setdiff(z, v))) z <- setdiff(z, v)
  }
  z
}

# --- 4. Adjustment sets for every exposure ---------------------------------
# The sets used in 02_scripts/06_gcomp.R now, for comparison
baseline <- c("birth_year", "sex", "race_eth", "parent_ed", "income_w1")
current_sets <- list(
  aces      = baseline,
  education = c(baseline, "aces", "ahpvt")
)
for (m in midlife) current_sets[[m]] <- c(baseline, "aces", "ahpvt", "education")

exposures <- c("aces", "education", midlife)
adjustment_sets <- bind_rows(lapply(exposures, function(x) {
  z <- minimal_set(x)
  tibble(exposure          = x,
         minimal_set       = paste(z, collapse = ", "),
         current_set_valid = valid_adjustment(x, "cognition", current_sets[[x]]),
         missing_from_current = paste(setdiff(z, current_sets[[x]]), collapse = ", "))
}))
print(adjustment_sets, n = Inf, width = Inf)
write.csv(adjustment_sets, "00_dag/adjustment_sets.csv", row.names = FALSE)

# --- 5. dagitty syntax -------------------------------------------------------
dagitty_text <- paste0(
  "dag {\n",
  paste0("  ", nodes$node,
         ifelse(nodes$node == "cognition", " [outcome]",
                ifelse(!nodes$measured, " [latent]", "")), collapse = "\n"),
  "\n", paste0("  ", arrows$from, " -> ", arrows$to, collapse = "\n"),
  "\n}\n")
writeLines(dagitty_text, "00_dag/dag_dagitty.txt")

# --- 6. Figure ---------------------------------------------------------------
# A full drawing of every arrow is unreadable, so the figure has two panels:
#   A. the life course, with the midlife factors as one box
#   B. the assumed arrows among the midlife factors
# The full set of arrows is the `arrows` table above (and dag_dagitty.txt).

shorten <- function(e, by = 0.42) {       # stop arrows short of the labels
  len <- sqrt((e$xend - e$x)^2 + (e$yend - e$y)^2)
  e |> mutate(x    = x    + (xend - x) * by / len,
              y    = y    + (yend - y) * by / len,
              xend = xend - (xend - x) * by / (len - by),
              yend = yend - (yend - y) * by / (len - by))
}

draw_panel <- function(pos, edges, title, dashed_nodes = character(0)) {
  e <- edges |>
    left_join(pos |> select(node, x, y), by = c("from" = "node")) |>
    left_join(pos |> select(node, xend = x, yend = y), by = c("to" = "node")) |>
    shorten()
  ggplot() +
    geom_curve(data = e, aes(x = x, y = y, xend = xend, yend = yend),
               curvature = 0.12, colour = "grey45", linewidth = 0.35,
               arrow = arrow(length = unit(1.8, "mm"), type = "closed")) +
    geom_label(data = pos, aes(x = x, y = y, label = label,
                               fill = node %in% dashed_nodes),
               size = 2.6, label.size = 0.3, lineheight = 0.9, show.legend = FALSE) +
    scale_fill_manual(values = c(`FALSE` = "white", `TRUE` = "grey85")) +
    scale_y_continuous(expand = expansion(add = 0.45)) +
    coord_cartesian(clip = "off") +
    labs(title = title, x = NULL, y = NULL) +
    theme_void(base_size = 9) +
    theme(plot.title = element_text(face = "bold"),
          plot.margin = margin(10, 30, 10, 30))
}

# Panel A: the life course
pos_a <- tibble::tribble(
  ~node,       ~label,                                                        ~x,  ~y,
  "context",   "Exposure to\nstructural racism\n(race and ethnicity\nas marker)", 0, 1.2,
  "baseline",  "Sex, birth year,\nparent education",                          0, -1.2,
  "aces",      "ACEs",                                                         1.6, 1.2,
  "income_w1", "Household income\n(Wave I)",                                   1.6, -1.2,
  "ahpvt",     "Adolescent\nvocabulary (AHPVT)",                               3.2, 0,
  "education", "Less education",                                               4.8, 1.2,
  "adult_ses", "Adult SES\n(Wave V)",                                          4.8, -1.2,
  "midlife",   "Midlife risk\nfactors (Wave V)\nsee panel B",                  6.4, 0,
  "cognition", "TestMyBrain\ncomposite\n(Wave VI)",                            8.0, 0
)
edges_a <- tibble::tribble(
  ~from,       ~to,
  "context",   "aces",      "context",  "income_w1", "context",  "ahpvt",
  "context",   "baseline",
  "baseline",  "aces",      "baseline", "income_w1", "baseline", "ahpvt",
  "aces",      "income_w1", "aces",     "ahpvt",     "aces",     "education",
  "aces",      "adult_ses", "aces",     "midlife",
  "income_w1", "ahpvt",     "income_w1", "education",
  "ahpvt",     "education", "ahpvt",    "adult_ses",
  "education", "adult_ses", "education", "midlife",
  "adult_ses", "midlife",   "midlife",  "cognition"
)
panel_a <- draw_panel(pos_a, edges_a,
  "A. Life course, simplified: every box also has arrows into every later box and into cognition.\nThe arrow from structural racism into the lower-left box is into parent education only.")

# Panel B: among the midlife factors (all measured at the Wave V interview)
pos_b <- tibble::tribble(
  ~node,         ~label,                               ~x,  ~y,
  "u_mood",      "Unmeasured common\ncauses",          0,   0,
  "depression",  "Depressive\nsymptoms",               1.4, 1,
  "isolation",   "Social isolation",                   1.4, -1,
  "smoking",     "Smoking",                            3.0, 1.6,
  "alcohol",     "Excessive alcohol",                  3.0, 0,
  "inactivity",  "Physical inactivity",                3.0, -1.6,
  "obesity",     "Obesity",                            4.6, 0,
  "hypertension","Hypertension",                       6.2, 1.4,
  "diabetes",    "Diabetes",                           6.2, 0,
  "high_ldl",    "High cholesterol",                   6.2, -1.4
)
edges_b <- arrows |>
  filter(from %in% pos_b$node, to %in% pos_b$node) |>
  select(from, to)
panel_b <- draw_panel(pos_b, edges_b,
  "B. Assumed arrows among the midlife factors. Every factor also has an arrow into cognition;\ndepression and isolation are linked through shared unmeasured causes (grey).",
  dashed_nodes = "u_mood")

png("00_dag/figure_dag.png", width = 10, height = 8, units = "in", res = 200)
grid::grid.newpage()
grid::pushViewport(grid::viewport(layout = grid::grid.layout(2, 1)))
print(panel_a, vp = grid::viewport(layout.pos.row = 1))
print(panel_b, vp = grid::viewport(layout.pos.row = 2))
dev.off()
