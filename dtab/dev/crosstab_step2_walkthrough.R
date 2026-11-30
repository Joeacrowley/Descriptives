# =============================================================================
# Walkthrough: step 2 of the crosstab reshape, as raw code rather than a
# function, printing each interim result.
#
# Step 2 turns calc_stats()'s output into a list of cells: one row per
# cell of the finished table, saying which table row it's in, which column,
# and what it shows.
# =============================================================================

suppressMessages(devtools::load_all(here::here("dtab"), quiet = TRUE))
suppressPackageStartupMessages(library(tidyverse))

data <- readRDS(here::here("data", "synthetic_bsa_clean.rds"))

# A made-up multicode: "Which benefits do you receive?"
set.seed(1)
data$ben_a <- factor(sample(c("Yes", "No"), nrow(data), TRUE, prob = c(0.3, 0.7)))
data$ben_b <- factor(sample(c("Yes", "No"), nrow(data), TRUE, prob = c(0.1, 0.9)))
data$ben_c <- factor(sample(c("Yes", "No"), nrow(data), TRUE, prob = c(0.5, 0.5)))
attr(data$ben_a, "label") <- "Benefits received: Universal Credit"
attr(data$ben_b, "label") <- "Benefits received: Housing Benefit"
attr(data$ben_c, "label") <- "Benefits received: Child Benefit"


# ---- the starting point: calc_stats() output ------------------------------------
# A percentage, a mean and a multicode, by sex and age, with 95% CIs and
# pairwise tests - so every kind of row turns up.

stats <- calc_stats(data,
                    outcomes   = c("MuchPov2", "leftrigh"),
                    predictors = list("RSex", "RAgeCat"),
                    statistics = c("perc", "mean"),
                    conf       = "ci",
                    pairwise   = TRUE,
                    multicode  = list(c("ben_a", "ben_b", "ben_c")))

stats %>%
  select(cross_break, p_cat1, outcome, multicode_group, o_cat, stat,
         estimate, estimate_low, estimate_upp, sig_diff, base)


# ---- from step 1: the column key ---------------------------------------------------
# "Total", or the predictor's variable name and level.

stats <- stats %>%
  mutate(column = if_else(cross_break == "Total", "Total",
                          paste0(cross_break, "__:__", p_cat1)))

stats %>% distinct(cross_break, p_cat1, column)


# ---- 2a. which table row each calc_stats() row belongs to -----------------------------
# A multicode's options share one variable: their multicode_group.
# Everything else: multicode_group is just the outcome.
stats%>% glimpse()
stats <- stats %>%
  mutate(variable = coalesce(multicode_group, outcome),
         o_cat    = as.character(o_cat))

stats %>% distinct(outcome, multicode_group, variable)


# ---- 2b. each kind of row on its own --------------------------------------------------

# Estimates: one cell per calc_stats() row, e.g. "29" (%), "2.6" (mean).
estimates <- stats %>%
  transmute(variable, o_cat, stat, row_kind = "estimate", column,
            value = format_statistic(estimate, stat))

estimates %>% print(n=100)

# 95% CIs: one cell per calc_stats() row that has one, from the numbers.
cis <- stats %>%
  filter(!is.na(estimate_low)) %>%
  transmute(variable, o_cat, stat, row_kind = "ci", column,
            value = paste(format_statistic(estimate_low, stat), "-",
                          format_statistic(estimate_upp, stat)))

cis

# Sig. diff letters: only the rows that were tested. Total never is, so
# Total gets no Sig. diff cells.
sig_diffs <- stats %>%
  filter(!is.na(sig_diff)) %>%
  transmute(variable, o_cat, stat, row_kind = "sig", column, value = sig_diff)

sig_diffs
sig_diffs %>% count(column)          # no Total

# Bases: one per variable and column, so distinct() first. Every category
# of MuchPov2 in the Male column has the same base - it becomes one cell.
stats %>%
  filter(variable == "MuchPov2", column == "RSex__:__Male") %>%
  select(variable, column, o_cat, base)

bases <- stats %>%
  distinct(variable, column, base) %>%
  transmute(variable, o_cat = NA_character_, stat = NA_character_,
            row_kind = "base", column,
            value = formatC(base, big.mark = ",", format = "d"))

bases


# ---- 2c. stacked into one list of cells ---------------------------------------------------

cells <- bind_rows(estimates, cis, sig_diffs, bases)

cells
cells %>% count(row_kind)

# One table row's cells, across every column: MuchPov2's "DK/REF" %.
cells %>% filter(variable == "MuchPov2", o_cat == "DK/REF", row_kind == "estimate")


# ---- 2d. check: one value per cell -----------------------------------------------------------

repeated <- cells %>%
  count(variable, o_cat, stat, row_kind, column) %>%
  filter(n > 1)

repeated                              # should have no rows

# What the check catches: say two rows landed in the same cell, e.g. a
# second, different base for MuchPov2 in the Male column.
broken <- bind_rows(cells,
                    tibble(variable = "MuchPov2", o_cat = NA, stat = NA,
                           row_kind = "base", column = "RSex__:__Male", value = "999"))

broken %>%
  count(variable, o_cat, stat, row_kind, column) %>%
  filter(n > 1)                       # one row: that cell has two values
