# Run-through of create_column_header_ids() (step 1, with the p-value change), on a
# mixed call. The function's argument is set first; every line after that
# is the function body exactly as it stands, run at the top level. The only
# added lines are the ones marked "# (look)", which print what a step made.
#
# The p-value change (the block starting "# p-value change") is a proposal:
# it is not in crosstab_long_to_wide.R yet. That file is sourced here only
# for calc_stats() and the packages.

invisible(capture.output(source(here::here("dtab", "dev", "crosstab_long_to_wide.R"))))
options(width = 200)

data <- readRDS(here::here("data", "synthetic_bsa_clean.rds"))
data$age_group <- case_when(
  data$RAgeCat %in% c("18-24", "25-34")          ~ "18-34",
  data$RAgeCat %in% c("35-44", "45-54", "55-59") ~ "35-59",
  data$RAgeCat %in% c("60-64", "65+")            ~ "60+")
data$age_group <- factor(data$age_group, levels = c("18-34", "35-59", "60+"))
attr(data$age_group, "label") <- "Age group"

# ---- the argument -----------------------------------------------------------
stats <- calc_stats(data,
                    outcomes   = "MuchPov2",
                    predictors = list(c("RSex", "age_group"), "age_group"),
                    statistics = "perc",
                    pval       = TRUE,
                    pairwise   = TRUE)

stats %>% distinct(cross_break, p_cat1, p_cat2, p_value) %>% print(n = Inf)   # (look)

# ---- the body -----------------------------------------------------------------

# 1a. The column key: "Total", or the predictor's variable name and level.
#     Variable names are unique, so two predictors' "Male" stay apart.
#     A nested table adds the inner level too, as each outer level has
#     several inner ones. "__:__" can't turn up in a level, so two
#     different columns can't end up with the same key. The key is only
#     ever matched, never shown or split.
if ("p_cat2" %in% names(stats)) {
  stats <- stats %>% mutate(column = paste0(cross_break, "__:__", p_cat1, "__:__", p_cat2))
} else {
  stats <- stats %>% mutate(column = paste0(cross_break, "__:__", p_cat1))
}
stats <- stats %>% mutate(column = if_else(cross_break == "Total", "Total", column))

stats %>% distinct(column) %>% print(n = Inf)   # (look)

# 1b. One row per column, with what its header needs. The *2 columns only
#     exist when a nested set was asked for.
columns <- stats %>%
  select(column, cross_break,
         any_of(c("predictor1", "p_lab1", "p_cat1", "p_order1",
                  "predictor2", "p_lab2", "p_cat2", "p_order2"))) %>%
  distinct()

columns %>% print(n = Inf)   # (look)

# A column has an inner level only if its set has a second predictor.
# Flat sets (and Total) have "Total" in predictor2.
if ("predictor2" %in% names(columns)) {
  columns <- columns %>% mutate(has_inner = predictor2 != "Total")
}

columns %>% print(n = Inf)   # (look)

# p-value change: a p-value column for each predictor set, if p-values
# were run - one more column at the end of the set, sorting last
# (p_order Inf). A nested set's test is within each outer level (age
# within Male, age within Female), so it gets one per outer level.
# The key starts "p_value__:__": no real column's can, as calc_stats()
# won't take a predictor called p_value.
if (any(!is.na(stats$p_value))) {

  # Flat sets: one p-value column per set. Without a nested set there's
  # no has_inner column, and every set is flat.
  flat_columns <- columns %>% filter(cross_break != "Total")
  if ("has_inner" %in% names(columns)) {
    flat_columns <- flat_columns %>% filter(!has_inner)
  }
  flat_p <- flat_columns %>%
    distinct(cross_break, predictor1, p_lab1,
             across(any_of(c("predictor2", "p_lab2", "p_cat2", "p_order2", "has_inner")))) %>%
    mutate(column = paste0("p_value__:__", cross_break), p_cat1 = "p-value", p_order1 = Inf)

  # Nested sets: one p-value column per outer level. Only if there's a
  # nested set, as only then are there *2 columns to keep.
  nested_p <- NULL
  if ("has_inner" %in% names(columns)) {
    nested_p <- columns %>%
      filter(has_inner) %>%
      distinct(cross_break, predictor1, p_lab1, p_cat1, p_order1, predictor2, p_lab2, has_inner) %>%
      mutate(column = paste0("p_value__:__", cross_break, "__:__", p_cat1),
             p_cat2 = "p-value", p_order2 = Inf)
  }

  columns <- bind_rows(columns, flat_p, nested_p)
}
flat_columns %>% select(column, cross_break, p_cat1, has_inner) %>% print()   # (look)
flat_p   %>% select(column, cross_break, p_cat1, p_order1, p_cat2, p_order2) %>% print()   # (look)
nested_p %>% select(column, cross_break, p_cat1, p_order1, p_cat2, p_order2) %>% print()   # (look)
columns  %>% select(column, p_cat1, p_order1, p_cat2, p_order2) %>% print(n = Inf)   # (look)

columns <- columns %>% mutate(is_p_value = str_starts(column, fixed("p_value__:__")))

columns %>% select(column, p_cat1, p_cat2, is_p_value) %>% print(n = Inf)   # (look)

# Each column's letter, if pairwise tests were run. Taken from the rows
# that have one: the Total column has none.
if ("sig_letter" %in% names(stats)) {
  column_letters <- stats %>%
    filter(!is.na(sig_letter)) %>%
    distinct(column, sig_letter)
  columns <- columns %>% left_join(column_letters, by = "column")
}

columns %>% select(column, p_cat1, p_cat2, is_p_value, sig_letter) %>% print(n = Inf)   # (look)

# 1c. Check: one row per column. More would mean a column has two labels,
#     levels, orders or letters, so its header can't be trusted.
repeated <- columns$column[duplicated(columns$column)]
if (length(repeated) > 0) {
  stop("These columns have more than one label, level or letter: ",
       paste(unique(repeated), collapse = ", "))
}

# 1d. Display order: Total first, then each predictor in the order given
#     to calc_stats(), its levels in their own order (outer, then inner).
columns <- columns %>%
  mutate(predictor_order = match(cross_break, unique(c("Total", cross_break)))) %>%
  arrange(predictor_order, across(any_of(c("p_order1", "p_order2")))) %>%
  select(-predictor_order)

columns %>% select(column, p_cat1, p_order1, p_cat2, p_order2, is_p_value, sig_letter) %>% print(n = Inf)   # (look)

# The function ends with list(stats = stats, columns = columns): those two objects.
