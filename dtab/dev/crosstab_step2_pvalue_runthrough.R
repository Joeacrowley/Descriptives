# Run-through of pivot_calc_stats_to_long() (step 2, with the p-value change), on a mixed
# call with a categorical, a numeric and a multicoded variable. The
# function's arguments are set first; every line after that is the function
# body exactly as it stands, run at the top level. The only added lines are
# the ones marked "# (look)", which print what a step made.
#
# The p-value change (the block starting "# p-value change") is a proposal:
# it is not in crosstab_long_to_wide.R yet. That file is sourced for
# calc_stats(), create_column_header_ids(), data and the packages.

invisible(capture.output(source(here::here("dtab", "dev", "crosstab_long_to_wide.R"))))
options(width = 200)

# data comes from crosstab_examples.R (via the draft): it has the ben_*
# multicode variables.
data$age_group <- case_when(
  data$RAgeCat %in% c("18-24", "25-34")          ~ "18-34",
  data$RAgeCat %in% c("35-44", "45-54", "55-59") ~ "35-59",
  data$RAgeCat %in% c("60-64", "65+")            ~ "60+")
data$age_group <- factor(data$age_group, levels = c("18-34", "35-59", "60+"))
attr(data$age_group, "label") <- "Age group"

# ---- the arguments ----------------------------------------------------------
# pivot_calc_stats_to_long() gets step 1's stats: calc_stats() output with the column key.
stats <- calc_stats(data,
                    outcomes   = c("MuchPov2", "leftrigh"),
                    predictors = list(c("RSex", "age_group"), "age_group"),
                    statistics = c("perc", "mean"),
                    pval       = TRUE,
                    multicode  = list(c("ben_a", "ben_b", "ben_c")))
stats  <- create_column_header_ids(stats)$stats
show_n <- FALSE

# ---- the body -----------------------------------------------------------------


# 2a. Each kind of row on its own.

# Estimates, e.g. "29" (%), "932" (count), "2.6" (mean).
estimates <- stats %>%
  transmute(multicode_group, o_cat, stat, row_kind = "estimate", column,
            value = format_statistic(estimate, stat))

estimates %>% print(n = 5)   # (look)

# 95% CIs, from the numbers rather than the estimate_ci text.
cis <- NULL
if ("estimate_low" %in% names(stats)) {
  cis <- stats %>%
    filter(!is.na(estimate_low)) %>%
    transmute(multicode_group, o_cat, stat, row_kind = "ci", column,
              value = paste(format_statistic(estimate_low, stat), "-",
                            format_statistic(estimate_upp, stat)))
}

# Sig. diff letters. Total has none, so its cells stay empty.
sig_diffs <- NULL
if ("sig_diff" %in% names(stats)) {
  sig_diffs <- stats %>%
    filter(!is.na(sig_diff)) %>%
    transmute(multicode_group, o_cat, stat, row_kind = "sig", column, value = sig_diff)
}

# Unweighted cell counts, if asked for, as part of the statistic they
# come from - e.g. under a weighted percentage, its unweighted count.
# Categorical variables only: for a numeric one it's just the base. Not
# under an unweighted count, which would show the same number twice.
ns <- NULL
if (show_n) {
  ns <- stats %>%
    filter(outcome_type != "numeric", stat != "count") %>%
    transmute(multicode_group, o_cat, stat, row_kind = "n", column,
              value = formatC(unweighted_n, big.mark = ",", format = "d"))
}

# p-value change: the p-values, if they were run, each in its set's
# p-value column (step 1). There's one test per variable and predictor
# set - per outer level in a nested set - repeated across the statistics.
# A multicode has a test for each option.
p_values <- NULL
if (any(!is.na(stats$p_value))) {

  # Which p-value column each row's test goes in: the same keys as step 1.
  # A nested set's has "Total" in predictor2 only if it isn't nested.
  tests <- stats %>% filter(cross_break != "Total")
  if ("predictor2" %in% names(tests)) {
    tests <- tests %>%
      mutate(column = if_else(predictor2 != "Total",
                              paste0("p_value__:__", cross_break, "__:__", p_cat1),
                              paste0("p_value__:__", cross_break)))
  } else {
    tests <- tests %>% mutate(column = paste0("p_value__:__", cross_break))
  }

  # Which row it goes on. Categorical and numeric: the variable's title
  # row. Multicode: each option's first row, the estimate of the first
  # statistic (the order step 3 puts them in).
  first_stats <- stats %>%
    distinct(multicode_group, stat) %>%
    arrange(match(stat, unique(stats$stat))) %>%
    distinct(multicode_group, .keep_all = TRUE) %>%
    rename(first_stat = stat)

  p_values <- tests %>%
    mutate(multicode = outcome_type == "multicoded",
           o_cat     = if_else(multicode, o_cat, NA_character_)) %>%
    distinct(multicode_group, multicode, o_cat, column, p_value) %>%
    left_join(first_stats, by = "multicode_group") %>%
    transmute(multicode_group, o_cat,
              stat     = if_else(multicode, first_stat, NA_character_),
              row_kind = if_else(multicode, "estimate", "title"),
              column,
              value    = format_pvalue(p_value))
}

tests %>% distinct(cross_break, p_cat1, p_cat2, column) %>% print()   # (look)
first_stats   # (look)
p_values %>% mutate(o_cat = str_trunc(o_cat, 20)) %>% print(n = Inf)   # (look)

# Bases: one per variable and column, whatever the category or statistic.
bases <- stats %>%
  distinct(multicode_group, column, base) %>%
  transmute(multicode_group, o_cat = NA_character_, stat = NA_character_,
            row_kind = "base", column,
            value = formatC(base, big.mark = ",", format = "d"))

bases %>% print(n = 5)   # (look)

# 2b. Stacked into one list of cells.
# p-value change: p_values added.
cells <- bind_rows(estimates, cis, sig_diffs, ns, p_values, bases)

cells %>% count(row_kind)   # (look)

# 2c. Check: one value per cell. More would mean two calc_stats() rows
#     landed in the same place, e.g. two different bases for one variable
#     and column.
repeated <- cells %>%
  count(multicode_group, o_cat, stat, row_kind, column) %>%
  filter(n > 1)
if (nrow(repeated) > 0) {
  print(repeated)
  stop("More than one value for the same cell (printed above).")
}

# The function ends with cells: the result.
