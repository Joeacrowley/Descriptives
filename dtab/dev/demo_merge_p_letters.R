# =============================================================================
# Demo: merge_p_letters() - how one set of pairwise p-values becomes
# sig_diff / sig_untested / sig_method, one row per group.
#
# The body is copied exactly from R/pairwise.R and run at the top level,
# after giving each argument the value add_pairwise_sig() would give it.
# Lines marked "# (look)" are added, to print each step.
#
# The example set is MuchPov2 x RAgeCat. Most looks are filtered to the
# "DK/REF" answer, where the DK/Refused/Not answered age group (13 people,
# none answering DK/REF) can't be tested, so `tested` has both values.
# =============================================================================

suppressMessages(devtools::load_all(here::here("dtab"), quiet = TRUE))
suppressPackageStartupMessages(library(tidyverse))

data <- readRDS(here::here("data", "synthetic_bsa_clean.rds"))


# ---- 0. the arguments, as add_pairwise_sig() would pass them --------------------
# calc_stats_df: calc_stats() run without pairwise, minus the columns it adds
# after the pairwise step, then add_letters() - as at the start of
# add_pairwise_sig().
# one_pw_test_set: one element of pwtest_over_all_combinations()'s output.

calc_stats_df <- calc_stats(data,
                            outcomes   = c("MuchPov2", "leftrigh"),
                            predictors = list("RSex", "RAgeCat"),
                            statistics = c("perc", "mean")) %>%
  select(-any_of("o_base"), -starts_with("p_base"), -multicode_group, -row_order) %>%
  add_letters()

pw_results <- pwtest_over_all_combinations(
  data = data, outcome = c("MuchPov2", "leftrigh"), predictor = list("RSex", "RAgeCat"),
  statistics = c("perc", "mean"), all_outcome_levels = NULL, crit_lev = 0.05
)

one_pw_test_set <- pw_results[["MuchPov2 X RAgeCat"]]
crit_lev        <- unique(one_pw_test_set$crit_lev)   # 0.05
p_adjust_method <- "BH"                               # calc_stats()'s pw_adjust default

one_pw_test_set %>% filter(o_cat == "DK/REF") %>%   # (look)
  select(o_cat, comparison_group_1, comparison_group_2, g1_p_cat1, g2_p_cat1, p.value, method)


# ---- merge_p_letters()'s body --------------------------------------------------

groups <- c(one_pw_test_set$comparison_group_1, one_pw_test_set$comparison_group_2) %>% unique

groups   # (look) - every group that appears in a comparison

merge_prep1 <- one_pw_test_set %>%
  mutate(p_value = p.adjust(p.value, method = p_adjust_method))

merge_prep1 %>% filter(o_cat == "DK/REF") %>%   # (look) - p.value raw, p_value adjusted; NA stays NA
  select(o_cat, comparison_group_1, comparison_group_2, p.value, p_value, method)

merge_prep2 <- map(groups, function(x){
  merge_prep1 %>% filter(
    comparison_group_1 %in% x | comparison_group_2 %in% x
  ) %>%
    mutate(
      ref_group = x,
      comparison = if_else(comparison_group_1 == x, comparison_group_2, comparison_group_1),
      p_cat1           = if_else(comparison_group_1 == x, g1_p_cat1, g2_p_cat1),
      p_cat2           = if_else(comparison_group_1 == x, g1_p_cat2, g2_p_cat2),
      comparison_pcat1 = if_else(comparison_group_1 == x, g2_p_cat1, g1_p_cat1),
      comparison_pcat2 = if_else(comparison_group_1 == x, g2_p_cat2, g1_p_cat2),
      .after = predictor)
}) %>% bind_rows()

merge_prep2 %>% filter(o_cat == "DK/REF") %>%   # (look) - each comparison now appears twice, once from each side
  filter(ref_group %in% c("RAgeCat___55-59", "RAgeCat___DK/Refused/Not answered")) %>%
  select(ref_group, comparison, p_cat1, comparison_pcat1, p_value, method)

# Keep only the columns used from here on. This also keeps the full_join
# with letters_match below to the columns meant to match.
merge_prep2 <- merge_prep2 %>%
  select(outcome, nest, predictor, o_cat, any_of("stat"),
         p_cat1, p_cat2, comparison_pcat1, comparison_pcat2,
         p_value, method)

names(merge_prep2)   # (look)

not_nested <-merge_prep2 %>% pull(nest) %>% is.na() %>% all

not_nested   # (look)

if (not_nested) {

  merge_prep3 <- merge_prep2 %>%
    mutate(cross_break = predictor, .before = 1) %>%
    mutate(p_cat2 = "Total", comparison_pcat2 = "Total")
} else {

  merge_prep3 <- merge_prep2 %>%
    mutate(cross_break = paste0(nest, "_X_", predictor), .before = 1)
}

merge_prep3 %>% filter(o_cat == "DK/REF") %>%   # (look)
  select(cross_break, p_cat1, p_cat2, comparison_pcat1, comparison_pcat2, p_value) %>%
  head(10)

has_p_cat2 <- "p_cat2" %in% names(calc_stats_df)

letters_match <- calc_stats_df %>%
  filter(cross_break == merge_prep3$cross_break %>% unique) %>%
  mutate(p_cat2 = if (has_p_cat2) p_cat2 else "Total") %>%
  mutate(across(c(p_cat1, p_cat2), as.character)) %>%
  select(cross_break, outcome, o_cat, p_cat1, p_cat2, sig_letter, any_of("stat"))

letters_match   # (look) - the rows of calc_stats_df for this cross_break

comparison_letters <- letters_match %>%
  distinct(comparison_pcat1 = p_cat1, comparison_pcat2 = p_cat2, comparison_letter = sig_letter)

comparison_letters   # (look) - each group's letter, to look up the other side's

merge_prep4 <- full_join(merge_prep3, letters_match) %>%
  relocate(sig_letter, .after = cross_break) %>%
  left_join(comparison_letters, by = c("comparison_pcat1", "comparison_pcat2"))

merge_prep4 %>%   # (look) - rows with method NA came only from letters_match (no comparisons)
  filter(is.na(method)) %>%
  select(outcome, o_cat, sig_letter, p_cat1, comparison_letter, p_value, method) %>% print(n=10000)

merge_prep4 %>% filter(o_cat == "DK/REF") %>%   # (look)
  filter(p_cat1 %in% c("55-59", "DK/Refused/Not answered")) %>%
  select(o_cat, sig_letter, p_cat1, comparison_letter, p_value, method) %>% print(n=10000)

p_cats_in_cs_df <- calc_stats_df %>% select(contains("p_cat")) %>% names

# (look) - the first three lines of the pipe below, stopped before
# summarise(), to see `tested`, `significant` and `set_method` for each comparison.
merge_prep4 %>%
  filter(!is.na(method)) %>%
  mutate(tested      = !is.na(p_value),
         significant = tested & p_value < crit_lev,
         # The test this set uses, from the comparisons that ran. Not yet
         # grouped, so this looks across the whole set - including for a
         # group none of whose own comparisons could run.
         set_method  = paste0(unique(method[tested]), collapse = "; ")) %>%
  filter(o_cat == "DK/REF") %>%
  filter(p_cat1 %in% c("55-59", "DK/Refused/Not answered")) %>%
  select(sig_letter, p_cat1, comparison_letter, p_value, method, tested, significant, set_method)

# One row per group (its letter), summing up its comparisons:
#   sig_diff     - letters of groups it differs from significantly
#   sig_untested - letters of groups it couldn't be tested against (too few cases)
#   sig_method   - the test this set uses, even for a group none of whose
#                  own comparisons could run (sig_untested says which didn't)
#   sig_errors   - a list-column: for each comparison that couldn't run, the
#                  reason (safe_ttest()'s message, or "Test failed: ..."),
#                  named by the other group's letter. Empty if none.
# Rows with no comparisons at all (method is NA) are left out, as before.
result <- merge_prep4 %>%   # (added "result <-" so it can be looked at)
  filter(!is.na(method)) %>%
  mutate(tested      = !is.na(p_value),
         significant = tested & p_value < crit_lev,
         # The test this set uses, from the comparisons that ran. Not yet
         # grouped, so this looks across the whole set - including for a
         # group none of whose own comparisons could run.
         set_method  = paste0(unique(method[tested]), collapse = "; ")) %>%
  group_by(cross_break, sig_letter, outcome, o_cat, predictor, p_cat1, p_cat2, across(any_of("stat"))) %>%
  summarise(
    # Letters in column order. They arrive in the order the comparisons
    # were made, which for a nested set is inner level first (a, d, b).
    sig_diff     = paste0(sort_letters(comparison_letter[significant]), collapse = ", "),
    sig_untested = paste0(sort_letters(comparison_letter[!tested]),     collapse = ", "),
    sig_method   = first(set_method),
    # In letter order, like sig_untested.
    sig_errors   = list(set_names(method[!tested], comparison_letter[!tested])[
                          sort_letters(comparison_letter[!tested])]),
    .groups = "drop"
  ) %>%
  # Nothing to list: NA rather than "".
  mutate(across(c(sig_diff, sig_untested, sig_method), ~ na_if(.x, ""))) %>%
  select(cross_break, outcome, sig_letter, any_of(p_cats_in_cs_df), o_cat,
         sig_diff, sig_untested, sig_method, sig_errors, any_of("stat"))

result %>% filter(o_cat == "DK/REF") %>%   # (look) - the finished rows for DK/REF
  select(cross_break, outcome, sig_letter, p_cat1, o_cat, sig_diff, sig_untested, sig_method, sig_errors)

result %>% filter(o_cat == "DK/REF", sig_letter %in% c("e", "h")) %>%   # (look) - inside sig_errors for e and h
  pull(sig_errors) %>%
  set_names(c("e", "h"))


# ---- example: a comparison where the t-test itself errors ------------------------
# Not a size problem (safe_ttest()'s checks pass), but the test can't run:
# groups A and B both answer 5 every time, so A vs B has no variation and
# t.test() stops with "data are essentially constant". C varies.
# 15 people per group, so every group passes the size checks.

set.seed(2)
example_data <- tibble(
  grp = factor(rep(c("A", "B", "C"), each = 15)),
  y   = c(rep(5, 15), rep(5, 15), round(rnorm(15, mean = 6, sd = 1), 1))
)

# The pairwise tests: A vs B keeps its row, with no p-value and the error
# in `method`. A vs C and B vs C still run.
pw_test_means(outcome = "y", predictor = "grp", data = example_data) %>%   # (look)
  select(comparison_group_1, comparison_group_2, p.value, method)

# Through calc_stats(): A and B are each tested against C only. Their failed
# comparison with each other is in sig_untested, and its reason in
# sig_errors, named by the other group's letter.
example_stats <- calc_stats(example_data, outcomes = "y", predictors = "grp",
                            statistics = "mean", pairwise = TRUE)

example_stats %>%   # (look)
  filter(cross_break != "Total") %>%
  select(p_cat1, sig_letter, estimate, sig_diff, sig_untested, sig_method, sig_errors)

example_stats %>%   # (look) - inside sig_errors for A, B and C
  filter(cross_break != "Total") %>%
  pull(sig_errors) %>%
  set_names(c("A", "B", "C"))
