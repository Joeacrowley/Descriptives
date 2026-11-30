# =============================================================================
# Walkthrough: step 3 of the crosstab reshape, as raw code, printing each
# interim result.
#
# Step 3 takes step 2's list of cells and makes the table: spread the cells
# into columns, add a title row per variable, put the rows in order, and
# add the text down the left.
#
# A small example, so each stage fits on screen: one categorical and one
# numeric outcome, by sex only, with 95% CIs, pairwise tests and
# unweighted counts.
# =============================================================================

suppressMessages(devtools::load_all(here::here("dtab"), quiet = TRUE))
suppressPackageStartupMessages(library(tidyverse))
options(width = 200)

data <- readRDS(here::here("data", "synthetic_bsa_clean.rds"))

stats <- calc_stats(data,
                    outcomes   = c("MuchPov2", "leftrigh"),
                    predictors = "RSex",
                    statistics = c("perc", "mean"),
                    conf       = "ci",
                    pairwise   = TRUE)


# ---- steps 1 and 2, quickly (see their own walkthroughs) -------------------------

# Step 1: the column key, and the columns table in display order.
stats <- stats %>%
  mutate(column = if_else(cross_break == "Total", "Total",
                          paste0(cross_break, "__:__", p_cat1)))

columns <- stats %>%
  distinct(column, cross_break, p_lab1, p_cat1, p_order1) %>%
  arrange(cross_break != "Total", p_order1)

# Step 2: one row per cell.
cells <- bind_rows(
  stats %>% transmute(multicode_group, o_cat, stat, row_kind = "estimate", column,
                      value = format_statistic(estimate, stat)),
  stats %>% filter(!is.na(estimate_low)) %>%
    transmute(multicode_group, o_cat, stat, row_kind = "ci", column,
              value = paste(format_statistic(estimate_low, stat), "-",
                            format_statistic(estimate_upp, stat))),
  stats %>% filter(!is.na(sig_diff)) %>%
    transmute(multicode_group, o_cat, stat, row_kind = "sig", column, value = sig_diff),
  stats %>% filter(outcome_type != "numeric", stat != "count") %>%
    transmute(multicode_group, o_cat, stat, row_kind = "n", column,
              value = formatC(unweighted_n, big.mark = ",", format = "d")),
  stats %>% distinct(multicode_group, column, base) %>%
    transmute(multicode_group, o_cat = NA_character_, stat = NA_character_,
              row_kind = "base", column,
              value = formatC(base, big.mark = ",", format = "d"))
)

cells


# ---- 3a. spread: each cell into its column ----------------------------------------
# The first four columns say which table row a cell is in, so they stay as
# rows; column's values become the column names; value fills the cells.

table <- cells %>%
  pivot_wider(id_cols     = c(multicode_group, o_cat, stat, row_kind),
              names_from  = column,
              values_from = value)

table                                     # one row per table row, not in order yet


# ---- 3b. a title row for each variable ----------------------------------------------
# Titles have no cells, so the spread didn't make them.

titles <- stats %>%
  distinct(multicode_group, o_lab) %>%
  mutate(row_kind = "title")

titles

table <- bind_rows(table, titles)


# ---- 3c. put the rows in order ------------------------------------------------------
# By variable (the order the outcomes were given), then category (in the
# factor's level order - cat_order - with the title first and base last),
# then statistic, then estimate / 95% CI / Sig. diff / Unweighted n.

categories <- stats %>% distinct(multicode_group, o_cat, cat_order)
categories

table <- table %>%
  left_join(categories, by = c("multicode_group", "o_cat")) %>%
  mutate(
    key_category = case_when(row_kind == "title" ~ -Inf,
                             row_kind == "base"  ~ Inf,
                             TRUE                ~ cat_order),
    key_kind     = factor(row_kind, levels = c("title", "estimate", "ci", "sig", "n", "base"))) %>%
  arrange(match(multicode_group, unique(stats$multicode_group)),
          key_category,
          match(stat, unique(stats$stat)),
          key_kind)

table %>% select(multicode_group, o_cat, stat, row_kind, key_category, key_kind)


# ---- 3d. the text down the left -----------------------------------------------------
# Variable:   the title, each category's name on its first row, and "Base".
#             A numeric variable has no categories, so its rows show none.
# Statistics: what each row shows.

table <- table %>%
  left_join(stats %>% distinct(multicode_group, outcome_type), by = "multicode_group") %>%
  # Each category's first row, which shows its name. The rows are already in
  # order (3c), so that's its first estimate row.
  group_by(multicode_group, o_cat) %>%
  mutate(first_of_category = row_number() == 1) %>%
  ungroup() %>%
  mutate(
    Variable = case_when(
      row_kind == "title" ~ o_lab,
      row_kind == "base"  ~ "Base",
      row_kind == "estimate" & outcome_type != "numeric" & first_of_category ~ o_cat),
    Statistics = case_when(
      row_kind == "estimate" ~ tidy_statistic_description(tibble(stat = stat))$Statistics,
      row_kind == "ci"       ~ "95% CI",
      row_kind == "sig"      ~ "Sig. diff",
      row_kind == "n"        ~ "Unweighted n"))

table %>% select(row_kind, Variable, Statistics)


# ---- 3e. the finished table -----------------------------------------------------------
# The text columns, then the cells in step 1's column order.

table <- table %>% select(Variable, Statistics, all_of(columns$column))

print(as.data.frame(table), na.print = "", right = FALSE)
