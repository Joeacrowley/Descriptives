# =============================================================================
# Demo: how calc_stats(pairwise = TRUE) runs the pairwise tests and adds
# them to its results.

# calc_stats() works out its estimates (merged_tables), then hands them to
# add_pairwise_sig(). 

# Below, add_pairwise_sig()'s body is copied exactly from
# R/pairwise.R and run at the top level, after giving each argument the value
# calc_stats() would give it. 

# Lines marked "# (look)" are added, to print
# each step.

# The steps:
#   1. add_letters()                  - give every predictor level a letter
#   2. pwtest_over_all_combinations() - run the tests, one set per
#                                       outcome x predictor
#   3. merge_p_letters()              - turn each set of p-values into
#                                       letters, one row per group
#   4. join onto merged_tables        - sig_diff / sig_untested / sig_method,
#                                      with "-" where nothing significant
#                                      was found
# =============================================================================

suppressMessages(devtools::load_all(here::here("dtab"), quiet = TRUE))
suppressPackageStartupMessages(library(tidyverse))

data <- readRDS(here::here("data", "synthetic_bsa_clean.rds"))


# ---- 0. the arguments, as calc_stats() would pass them ---------------------------
# A categorical outcome (MuchPov2, tested on perc) and a numeric one
# (leftrigh, tested on mean), by sex and age.
#
# merged_tables: calc_stats() run without pairwise. The columns it adds
# after the pairwise step (bases, multicode_group, row_order) are taken off,
# so this is what add_pairwise_sig() receives.

merged_tables <- calc_stats(data,
                            outcomes   = c("MuchPov2", "leftrigh"),
                            predictors = list("RSex", "RAgeCat"),
                            statistics = c("perc", "mean")) %>%
  select(-any_of("o_base"), -starts_with("p_base"), -multicode_group, -row_order)

merged_tables %>% glimpse()

outcomes          <- c("MuchPov2", "leftrigh")
predictors        <- list("RSex", "RAgeCat")
statistics        <- c("perc", "mean")
pw_outcome_levels <- NULL
pw_crit_lev       <- 0.05
pw_adjust         <- "BH"

merged_tables %>% select(cross_break, p_cat1, outcome, o_cat, stat, estimate)   # (look)


# ---- add_pairwise_sig()'s body ---------------------------------------------------

# ---- step 1: letters ----
# Each predictor level gets a letter (a, b, c...), in level order. Total
# rows get none.

merged_tables <- add_letters(merged_tables)

merged_tables %>% distinct(cross_break, p_cat1, sig_letter)   # (look)

if (is.null(predictors)) return(merged_tables %>% mutate(sig_diff = NA_character_, sig_untested = NA_character_, sig_method = NA_character_))

eligible_predictors <- predictors %>% discard(~ length(.x) > 2)
if (length(eligible_predictors) == 0) return(merged_tables %>% mutate(sig_diff = NA_character_, sig_untested = NA_character_, sig_method = NA_character_))

eligible_predictors   # (look) - only predictors nested more than 2 deep are dropped
merged_tables %>% select(cross_break, p_cat1, outcome, o_cat, stat, estimate, sig_letter)

# ---- step 2: run the tests ----
# One list element per outcome x predictor. Each holds every pair of
# predictor levels, for each outcome category (or "mean"), with its
# p-value. A pair too small to test (safe_ttest()) keeps its row, with an
# NA p-value and the reason in `method`. A set whose test errors in any
# other way is dropped, with a "Pairwise test skipped" warning.

pw_results <- pwtest_over_all_combinations(
  data = data, outcome = outcomes, predictor = eligible_predictors,
  statistics = statistics, all_outcome_levels = pw_outcome_levels, crit_lev = pw_crit_lev
)

if (length(pw_results) == 0) return(merged_tables %>% mutate(sig_diff = NA_character_, sig_untested = NA_character_, sig_method = NA_character_))

names(pw_results)   # (look)
pw_results[["MuchPov2 X RAgeCat"]] %>%   # (look) - the "DK/REF" answer, by age
  filter(o_cat == "DK/REF") %>%
  select(o_cat, comparison_group_1, comparison_group_2, p.value, method) %>% 
  print(n=100)

# ---- step 3: p-values to letters ----
# For each set: adjust the p-values (pw_adjust), then for each group list
# the letters of the groups it differs from (sig_diff), the ones it couldn't
# be tested against (sig_untested), andf the test used (sig_method).

ready_to_merge <- map(pw_results, ~ merge_p_letters(.x,
                                                    merged_tables,
                                                    p_adjust_method = pw_adjust,
                                                    crit_lev = unique(.x$crit_lev)
                                                    )) %>%
  bind_rows()

ready_to_merge %>%   # (look)
  select(cross_break, outcome, o_cat, p_cat1, sig_letter, sig_diff, sig_untested, sig_method) %>% 
  print(n=10000)

# ---- step 4: onto the results ----

# Only one statistic per outcome is pairwise tested (see
# pwtest_over_all_combinations()). Note which, so rows of any other
# statistic (e.g. count alongside perc) aren't marked "-".
tested_stats <- ready_to_merge %>% distinct(outcome, stat) %>% mutate(stat_tested = TRUE)

tested_stats   # (look)

# left_join: the results only attach to rows calc_stats() already has. A
# predictor level nobody answered this outcome in still gets test results
# (all "not tested"), but no rows of its own.

# Stop part way and look...
merged_tables %>%   # (added "result <-" so it can be looked at)
  left_join(ready_to_merge) %>%
  left_join(tested_stats, by = c("outcome", "stat")) %>% 
  select(cross_break, outcome, o_cat, p_cat1, sig_letter, sig_diff, sig_untested) %>% print(n=1000)

result <- merged_tables %>%   # (added "result <-" so it can be looked at)
  left_join(ready_to_merge) %>%
  left_join(tested_stats, by = c("outcome", "stat")) %>%
  mutate(sig_diff = case_when(
    # Couldn't be tested against any other group (too few cases).
    # !is.na(sig_untested) & is.na(sig_method) ~ "n/t",
    cross_break != "Total" & is.na(sig_diff) & stat_tested %in% TRUE ~ "-",
    TRUE ~ sig_diff
  )) %>%
  select(-stat_tested)




# ---- the finished columns --------------------------------------------------------

result %>%   # (look) - leftrigh: a mean, every pair tested
  filter(outcome == "leftrigh") %>%
  select(cross_break, p_cat1, sig_letter, estimate, base, sig_diff, sig_untested, sig_method)

result %>%   # (look) - MuchPov2's "DK/REF" answer, by age
  filter(outcome == "MuchPov2", o_cat == "DK/REF", stat == "perc") %>%
  select(cross_break, p_cat1, sig_letter, estimate, base, sig_diff, sig_untested, sig_method)

# DK/Refused/Not answered (h) has too few people giving DK/REF to test
# against anyone, so no significant difference is found and it shows "-".
# The other age groups show letters or "-". Which comparisons couldn't run
# is only in sig_untested; sig_method is the set's test for every group.


# ---- check: the same as calc_stats(pairwise = TRUE) -------------------------------

from_calc_stats <- calc_stats(data,
                              outcomes   = outcomes,
                              predictors = predictors,
                              statistics = statistics,
                              pairwise   = TRUE)

all.equal(result %>% select(sig_letter, sig_diff, sig_untested, sig_method),
          from_calc_stats %>% select(sig_letter, sig_diff, sig_untested, sig_method))
